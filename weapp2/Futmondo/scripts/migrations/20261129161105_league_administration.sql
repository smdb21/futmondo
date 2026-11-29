BEGIN;

ALTER TABLE public.pick_leagues
 ADD COLUMN nominee text,
 ADD COLUMN role_revision bigint NOT NULL DEFAULT 0,
 ADD COLUMN game_policy text NOT NULL DEFAULT 'owner' CHECK (game_policy IN ('owner','fixed','rotate')),
 ADD COLUMN fixed_manager text,
 ADD COLUMN rotation_season text,
 ADD COLUMN rotation_start integer CHECK (rotation_start > 0),
 ADD COLUMN policy_revision bigint NOT NULL DEFAULT 0,
 ADD FOREIGN KEY (league,nominee) REFERENCES public.pick_members(league,account),
 ADD FOREIGN KEY (league,fixed_manager) REFERENCES public.pick_members(league,account);
ALTER TABLE public.pick_rounds
 ADD COLUMN manager text,
 ADD COLUMN policy_revision bigint,
 ADD FOREIGN KEY (league,manager) REFERENCES public.pick_members(league,account);

WITH eligible AS (
 SELECT DISTINCT ON (m.league) m.league,m.account
 FROM pick_members m JOIN worker_accounts a ON a.account_id=m.account AND a.verified_leagues ? m.league
 ORDER BY m.league,m.admin DESC,m.joined_at,m.account
)
UPDATE pick_members m SET admin=EXISTS (SELECT FROM eligible e WHERE (e.league,e.account)=(m.league,m.account))
 WHERE m.admin IS DISTINCT FROM EXISTS (SELECT FROM eligible e WHERE (e.league,e.account)=(m.league,m.account));
CREATE UNIQUE INDEX pick_one_league_admin ON pick_members(league) WHERE admin;

CREATE INDEX pick_league_context_recent ON public.league_context_observations(championship_id,observed_at DESC);
CREATE INDEX pick_setup_snapshot_scope ON public.worker_snapshots((context->>'championship_id'),handler,observed_at DESC)
 WHERE handler IN ('get_finished_rounds','get_real_clubs','get_championship_players');

-- Only current verified LigaRadar visitors can hold or accept a new role.
CREATE VIEW public.pick_active_members WITH (security_invoker=true) AS
 SELECT m.* FROM pick_members m JOIN worker_accounts a
 ON a.account_id=m.account AND a.verified_leagues ? m.league;
REVOKE ALL ON public.pick_active_members FROM PUBLIC,anon,authenticated;
GRANT SELECT ON public.pick_active_members TO service_role;

CREATE FUNCTION public.pick_league_context(p_league text)
RETURNS jsonb LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT jsonb_build_object('championship_id',p_league,'season',season,'competition_id',competition_id,'scoring_version',scoring_version)
 FROM (SELECT season,competition_id,scoring_version,observed_at FROM league_context_observations
    WHERE championship_id=p_league AND complete
   UNION ALL SELECT v->>'season',v->>'competition_id',v->>'scoring_version',NULL::timestamptz
    FROM worker_accounts CROSS JOIN LATERAL (SELECT verified_leagues->p_league AS v) m
    WHERE verified_leagues ? p_league) candidates
 WHERE coalesce(season,'unknown') NOT IN ('','unknown') AND coalesce(competition_id,'unknown') NOT IN ('','unknown')
   AND coalesce(scoring_version,'unknown') NOT IN ('','unknown') ORDER BY observed_at DESC NULLS LAST LIMIT 1
$$;

CREATE FUNCTION public.pick_manager(p_league text,p_season text,p_number integer,p_first integer DEFAULT NULL)
RETURNS text LANGUAGE plpgsql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE settings pick_leagues; previous pick_rounds; members text[]; anchor integer; slot integer;
BEGIN
 SELECT * INTO settings FROM pick_leagues WHERE league=p_league;
 IF settings.game_policy='fixed' THEN
   RETURN (SELECT account FROM pick_active_members WHERE league=p_league AND (account=settings.fixed_manager OR admin)
     ORDER BY (account=settings.fixed_manager) DESC LIMIT 1);
 ELSIF settings.game_policy='owner' THEN
   RETURN (SELECT account FROM pick_active_members WHERE league=p_league AND admin);
 END IF;
 SELECT array_agg(account ORDER BY joined_at,account) INTO members FROM pick_active_members WHERE league=p_league;
 IF p_number IS NULL OR members IS NULL THEN RETURN NULL; END IF;
 anchor:=CASE WHEN settings.rotation_season=p_season THEN coalesce(settings.rotation_start,p_first,1) ELSE coalesce(p_first,1) END;
 slot:=0;
 SELECT * INTO previous FROM pick_rounds WHERE league=p_league AND season=p_season
   AND number<p_number AND manager IS NOT NULL AND policy_revision=settings.policy_revision ORDER BY number DESC,round_id LIMIT 1;
 IF FOUND THEN
   -- Even a departed manager retains a place in first-visit order.
   SELECT count(*) INTO slot FROM pick_active_members m JOIN pick_members old ON old.league=m.league
    AND old.account=previous.manager WHERE m.league=p_league AND (m.joined_at,m.account)<=(old.joined_at,old.account);
   anchor:=previous.number+1;
 END IF;
 RETURN members[1+mod(mod(slot+p_number-anchor,cardinality(members))+cardinality(members),cardinality(members))];
END $$;

CREATE FUNCTION public.pick_admin(p_actor text,p_league text,p_super boolean,p_action text,p_data jsonb)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE cfg pick_leagues; holder text; target text:=p_data->>'account'; manage boolean; directory jsonb;
BEGIN
 IF p_action='directory' AND p_super THEN
   SELECT jsonb_agg(jsonb_build_object('id',id,'label',coalesce(name,id)) ORDER BY coalesce(name,id),id) INTO directory
   FROM (SELECT league AS id FROM pick_leagues UNION SELECT jsonb_object_keys(verified_leagues) FROM worker_accounts) l
   LEFT JOIN LATERAL (SELECT nullif(payload->>'championship_name','') AS name FROM league_context_observations
    WHERE championship_id=l.id AND payload->>'championship_name'<>'' ORDER BY observed_at DESC LIMIT 1) n ON true;
   RETURN jsonb_build_object('leagues',directory);
 END IF;
 IF NOT coalesce(p_super,false) AND NOT EXISTS (SELECT FROM pick_active_members WHERE league=p_league AND account=p_actor) THEN
   RETURN jsonb_build_object('error','League membership is awaiting verification.');
 END IF;
 IF p_action='read' THEN SELECT * INTO cfg FROM pick_leagues WHERE league=p_league;
 ELSE SELECT * INTO cfg FROM pick_leagues WHERE league=p_league FOR UPDATE; END IF;
 SELECT account INTO holder FROM pick_active_members WHERE league=p_league AND admin;
 manage:=coalesce(p_super,false) OR coalesce(holder=p_actor,false);
 IF p_action='read' THEN
   RETURN jsonb_build_object('owner',holder,'nominee',cfg.nominee,'revision',cfg.role_revision,'manage',manage,
    'members',(SELECT jsonb_agg(jsonb_build_object('account',account,'label',label) ORDER BY label,account)
     FROM pick_active_members WHERE league=p_league AND (manage OR account IN (holder,cfg.nominee))),
    'context',CASE WHEN p_super THEN pick_league_context(p_league) END);
 END IF;
 IF cfg.league IS NULL OR cfg.role_revision IS DISTINCT FROM (p_data->>'revision')::bigint THEN
   RETURN jsonb_build_object('error','League settings changed. Reload before saving.');
 END IF;
 IF p_action='nominate' AND manage THEN
   IF target IS NOT DISTINCT FROM holder OR NOT EXISTS (SELECT FROM pick_active_members WHERE league=p_league AND account=target) THEN
     RETURN jsonb_build_object('error','Choose a verified league member.');
   END IF;
   UPDATE pick_leagues SET nominee=target,role_revision=role_revision+1 WHERE league=p_league;
 ELSIF cfg.nominee IS NOT NULL AND ((p_action='withdraw' AND manage) OR
    (p_action IN ('accept','decline') AND cfg.nominee=p_actor AND EXISTS
     (SELECT FROM pick_active_members WHERE league=p_league AND account=p_actor))) THEN
   IF p_action='accept' THEN
     PERFORM 1 FROM worker_accounts WHERE account_id=p_actor AND verified_leagues ? p_league FOR SHARE;
     IF NOT FOUND THEN RETURN jsonb_build_object('error','Choose a verified league member.'); END IF;
     UPDATE pick_members SET admin=false WHERE league=p_league AND admin;
     UPDATE pick_members SET admin=true WHERE league=p_league AND account=p_actor;
   END IF;
   UPDATE pick_leagues SET nominee=NULL,role_revision=role_revision+1 WHERE league=p_league;
 ELSE RETURN jsonb_build_object('error','You no longer have permission for this action.'); END IF;
 RETURN jsonb_build_object('ok',true);
END $$;

DROP FUNCTION public.pick_change(text,text,text,text,jsonb),public.pick_read(text,text,text,text,boolean);
CREATE OR REPLACE FUNCTION public.pick_change(p_actor text,p_league text,p_season text,p_action text,p_data jsonb,p_super boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE
 membership jsonb; is_admin boolean; defaults integer; position_rule boolean; target text:=p_data->>'round_id';
 cfg pick_leagues; assigned text; saved pick_rounds; club_ids text[]; blocked_ids text[]; selection text[]; eligible jsonb;
 mode text; requested integer; effective integer; cutoff timestamptz; version integer; actor_label text;
BEGIN
 SELECT verified_leagues->p_league INTO membership FROM worker_accounts WHERE account_id=p_actor FOR SHARE;
 IF membership IS NULL AND p_super AND p_action IN ('policy','default','draft','publish') THEN
   membership:=pick_league_context(p_league);
 END IF;
 IF membership IS NULL THEN RETURN jsonb_build_object('error','League membership is awaiting verification.'); END IF;
 IF p_action='visit' OR (p_super AND p_action IN ('policy','default','draft','publish')) THEN
   INSERT INTO pick_leagues(league) VALUES(p_league) ON CONFLICT DO NOTHING;
 END IF;
 SELECT default_count,distinct_positions INTO STRICT defaults,position_rule FROM pick_leagues WHERE league=p_league FOR UPDATE;
 IF p_action='visit' THEN
   actor_label:=coalesce(nullif(trim(p_data->>'label'),''),p_actor);
   INSERT INTO pick_members(league,account,label) VALUES(p_league,p_actor,actor_label)
    ON CONFLICT (league,account) DO UPDATE SET label=excluded.label WHERE pick_members.label<>excluded.label;
   IF NOT EXISTS (SELECT FROM pick_members m JOIN worker_accounts a ON a.account_id=m.account
      WHERE m.league=p_league AND m.admin AND a.verified_leagues ? p_league) THEN
     UPDATE pick_members SET admin=false WHERE league=p_league AND admin;
     UPDATE pick_members SET admin=true WHERE league=p_league AND account=(
       SELECT account FROM pick_active_members WHERE league=p_league ORDER BY joined_at,account LIMIT 1);
     UPDATE pick_leagues SET nominee=NULL,role_revision=role_revision+1 WHERE league=p_league;
   END IF;
   RETURN jsonb_build_object('ok',true);
 END IF;
 SELECT * INTO cfg FROM pick_leagues WHERE league=p_league;
 SELECT admin INTO is_admin FROM pick_active_members WHERE league=p_league AND account=p_actor;
 IF NOT coalesce(is_admin,false) AND NOT coalesce(p_super,false) AND p_action NOT IN ('draft','publish','entry') THEN
   RETURN jsonb_build_object('error','You no longer have permission for this action.');
 END IF;
 IF p_action='role' OR (p_action='entry' AND is_admin IS NULL) THEN
   RETURN jsonb_build_object('error','You no longer have permission for this action.');
 ELSIF p_action='policy' THEN
   IF cfg.policy_revision IS DISTINCT FROM (p_data->>'revision')::bigint THEN
     RETURN jsonb_build_object('error','League settings changed. Reload before saving.');
   END IF;
   IF coalesce(p_data->>'mode','') NOT IN ('owner','fixed','rotate') OR (p_data->>'mode'='fixed' AND NOT EXISTS
     (SELECT FROM pick_active_members WHERE league=p_league AND account=p_data->>'account')) THEN
     RETURN jsonb_build_object('error','Choose a verified league member.');
   END IF;
   IF p_data->>'mode'='rotate' AND ((p_data->>'first')::integer<1 OR
      coalesce(p_season,'unknown') IN ('','unknown') OR membership->>'season' IS DISTINCT FROM p_season) THEN
     RETURN jsonb_build_object('error','A verified future first kickoff is required.');
   END IF;
   UPDATE pick_leagues SET game_policy=p_data->>'mode',
    fixed_manager=CASE WHEN p_data->>'mode'='fixed' THEN p_data->>'account' END,
    rotation_start=CASE WHEN p_data->>'mode'='rotate' THEN (p_data->>'first')::integer END,
    rotation_season=p_season,policy_revision=policy_revision+1 WHERE league=p_league;
 ELSIF p_action='default' THEN
   IF defaults IS DISTINCT FROM (p_data->>'previous')::integer THEN RETURN jsonb_build_object('error','League settings changed. Reload before saving.'); END IF;
   IF p_data ? 'distinct_positions' AND position_rule IS DISTINCT FROM (p_data->>'previous_positions')::boolean THEN
     RETURN jsonb_build_object('error','League settings changed. Reload before saving.'); END IF;
   position_rule:=coalesce((p_data->>'distinct_positions')::boolean,position_rule);
   IF position_rule AND (p_data->>'count')::integer IS DISTINCT FROM 4 THEN
     RETURN jsonb_build_object('error','Different positions require exactly four players.'); END IF;
   UPDATE pick_leagues SET default_count=(p_data->>'count')::integer,distinct_positions=position_rule WHERE league=p_league;
 ELSE
   IF coalesce(p_season,'unknown') IN ('','unknown') OR (coalesce(membership->>'season','unknown') NOT IN ('','unknown',p_season)) THEN
     RETURN jsonb_build_object('error','Season identity has changed or is unavailable.'); END IF;
   SELECT * INTO saved FROM pick_rounds WHERE league=p_league AND season=p_season AND round_id=target;
   IF p_action='entry' THEN
     IF saved.required IS NULL OR saved.deadline<=clock_timestamp() THEN RETURN jsonb_build_object('error','Entries are closed.'); END IF;
     selection:=ARRAY(SELECT jsonb_array_elements_text(p_data->'players'));
     IF cardinality(selection)<>saved.required OR (SELECT count(DISTINCT x) FROM unnest(selection) x)<>saved.required
        OR NOT saved.pool ?& selection THEN RETURN jsonb_build_object('error','Select the required number of distinct eligible players.'); END IF;
     IF saved.distinct_positions AND (SELECT count(DISTINCT (saved.pool->id->>'position'))
        FROM unnest(selection) id WHERE saved.pool->id->>'position' IN ('GK','DEF','MID','FWD'))<>saved.required THEN
       RETURN jsonb_build_object('error','Choose a different primary position for each player.'); END IF;
     SELECT revision INTO version FROM pick_entries WHERE league=p_league AND season=p_season AND round_id=target AND account=p_actor;
     IF coalesce(version,0) IS DISTINCT FROM (p_data->>'revision')::integer THEN
       RETURN jsonb_build_object('error','Your entry changed in another session. Reload before replacing it.'); END IF;
     INSERT INTO pick_entries(league,season,round_id,account,players) VALUES(p_league,p_season,target,p_actor,selection)
       ON CONFLICT (league,season,round_id,account) DO UPDATE SET players=excluded.players,
       revision=pick_entries.revision+1,saved_at=clock_timestamp();
   ELSIF p_action IN ('draft','publish') THEN
     assigned:=CASE WHEN saved.manager IS NOT NULL THEN saved.manager ELSE pick_manager(p_league,p_season,(p_data->>'number')::integer,(p_data->>'first')::integer) END;
     IF assigned IS NULL THEN RETURN jsonb_build_object('error','Choose a verified league member.'); END IF;
     IF NOT coalesce(is_admin,false) AND NOT coalesce(p_super,false) AND
        (is_admin IS NULL OR assigned IS DISTINCT FROM p_actor) THEN
       RETURN jsonb_build_object('error','You no longer have permission for this action.');
     END IF;
     IF saved.required IS NOT NULL OR coalesce(saved.revision,0) IS DISTINCT FROM (p_data->>'revision')::integer THEN
       RETURN jsonb_build_object('error','Round rules changed. Reload before saving.'); END IF;
     cutoff:=(p_data->>'deadline')::timestamptz;
     IF cutoff IS NULL OR cutoff<=clock_timestamp() THEN RETURN jsonb_build_object('error','A verified future first kickoff is required.'); END IF;
     IF EXISTS (SELECT FROM unnest(ARRAY['competition_id','scoring_version']) k
       WHERE coalesce(p_data->>k,'unknown') IN ('','unknown') OR coalesce(membership->>k,'unknown') NOT IN ('','unknown',p_data->>k)) THEN
       RETURN jsonb_build_object('error','Competition or scoring context has changed.'); END IF;
     club_ids:=ARRAY(SELECT jsonb_array_elements_text(p_data->'clubs'));
     blocked_ids:=ARRAY(SELECT jsonb_array_elements_text(p_data->'exclusions'));
     requested:=(p_data->>'override')::integer;
     mode:=p_data->>'position_mode';
     IF mode IS NULL THEN
       -- An older client can still create a round from the league default.
       -- Require a current client to edit a draft with explicit round rules.
       IF saved.position_mode IS NOT NULL OR position_rule IS DISTINCT FROM coalesce((p_data->>'expected_positions')::boolean,false) THEN
         RETURN jsonb_build_object('error','Round rules changed. Reload before saving.'); END IF;
       mode:=CASE WHEN position_rule THEN 'distinct' ELSE 'any' END;
     END IF;
     IF mode NOT IN ('any','distinct','GK','DEF','MID','FWD') THEN
       RETURN jsonb_build_object('error','Choose a valid round position rule.'); END IF;
     position_rule:=mode='distinct';
     IF position_rule AND ((requested IS NOT NULL AND requested<>4) OR (p_data->>'expected')::integer IS DISTINCT FROM 4) THEN
       RETURN jsonb_build_object('error','Different positions require exactly four players.'); END IF;
     eligible:='{}';
     IF p_action='publish' THEN
       effective:=CASE WHEN position_rule THEN 4 ELSE coalesce(requested,defaults) END;
       IF effective IS DISTINCT FROM (p_data->>'expected')::integer THEN RETURN jsonb_build_object('error','The required count changed. Review the preview.'); END IF;
       eligible:=p_data->'pool';
       IF cardinality(club_ids)=0 OR jsonb_typeof(eligible) IS DISTINCT FROM 'object'
         OR (SELECT count(*) FROM jsonb_object_keys(eligible))<effective OR eligible ?| blocked_ids
         OR EXISTS (SELECT FROM jsonb_each(eligible) e WHERE (e.value->>'club') IS NULL OR NOT (e.value->>'club'=ANY(club_ids)))
         OR p_data->>'source_at' IS NULL THEN RETURN jsonb_build_object('error','The eligible pool is incomplete or too small.'); END IF;
       IF mode IN ('GK','DEF','MID','FWD') AND EXISTS (
         SELECT FROM jsonb_each(eligible) e WHERE e.value->>'position' IS DISTINCT FROM mode) THEN
         RETURN jsonb_build_object('error','The pool must contain only the chosen primary position.'); END IF;
       IF position_rule THEN
         IF EXISTS (SELECT FROM jsonb_each(eligible) e WHERE coalesce(e.value->>'position','') NOT IN ('GK','DEF','MID','FWD')) THEN
           RETURN jsonb_build_object('error','Every eligible player needs a verified primary position.'); END IF;
         IF (SELECT count(DISTINCT (e.value->>'position')) FROM jsonb_each(eligible) e)<effective THEN
           RETURN jsonb_build_object('error','The pool needs all four primary positions.'); END IF;
       END IF;
     END IF;
     IF cfg.game_policy='rotate' AND (cfg.rotation_start IS NULL OR cfg.rotation_season IS DISTINCT FROM p_season) THEN
       UPDATE pick_leagues SET rotation_season=p_season,rotation_start=coalesce((p_data->>'first')::integer,(p_data->>'number')::integer)
        WHERE league=p_league;
     END IF;
     INSERT INTO pick_rounds(league,season,round_id,competition,scoring,number,deadline,clubs,exclusions,count_override,required,pool,source_at,distinct_positions,position_mode,manager,policy_revision)
     VALUES(p_league,p_season,target,p_data->>'competition_id',p_data->>'scoring_version',(p_data->>'number')::integer,cutoff,
       club_ids,blocked_ids,requested,effective,eligible,(p_data->>'source_at')::timestamptz,p_action='publish' AND position_rule,mode,assigned,coalesce(saved.policy_revision,cfg.policy_revision))
     ON CONFLICT (league,season,round_id) DO UPDATE SET manager=EXCLUDED.manager,policy_revision=EXCLUDED.policy_revision,clubs=EXCLUDED.clubs,exclusions=EXCLUDED.exclusions,
       count_override=EXCLUDED.count_override,required=EXCLUDED.required,pool=EXCLUDED.pool,deadline=EXCLUDED.deadline,
       competition=EXCLUDED.competition,scoring=EXCLUDED.scoring,number=EXCLUDED.number,
       source_at=EXCLUDED.source_at,distinct_positions=EXCLUDED.distinct_positions,position_mode=EXCLUDED.position_mode,revision=pick_rounds.revision+1;
   ELSE RAISE EXCEPTION 'Unknown pick action'; END IF;
 END IF;
 RETURN jsonb_build_object('ok',true);
END $$;

CREATE OR REPLACE FUNCTION public.pick_read(p_actor text,p_league text,p_season text,p_round text DEFAULT NULL,p_home boolean DEFAULT false,p_super boolean DEFAULT false,p_calendar jsonb DEFAULT '[]')
RETURNS jsonb LANGUAGE plpgsql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE first_available integer; viewer pick_members; backup boolean; upcoming jsonb; assignments jsonb; result jsonb; current_round pick_rounds; cutoff timestamptz:=statement_timestamp();
BEGIN
 SELECT m.* INTO viewer FROM pick_members m JOIN worker_accounts a ON a.account_id=m.account
 WHERE m.league=p_league AND m.account=p_actor AND a.verified_leagues ? p_league;
 IF NOT FOUND AND NOT coalesce(p_super,false) THEN RETURN jsonb_build_object('error','League membership is awaiting verification.'); END IF;
 backup:=coalesce(viewer.admin,false) OR coalesce(p_super,false);
 SELECT * INTO current_round FROM pick_rounds r WHERE r.league=p_league AND r.season=p_season
 AND (p_round IS NULL OR r.round_id=p_round) AND (r.required IS NOT NULL OR ((backup OR r.manager=p_actor) AND NOT p_home AND p_round IS NOT NULL))
 ORDER BY (r.deadline>cutoff) DESC, CASE WHEN r.deadline>cutoff THEN r.deadline END ASC,r.deadline DESC LIMIT 1;
 SELECT jsonb_build_object('round_id',current_round.round_id,'number',current_round.number,'required',current_round.required,
   'distinct_positions',current_round.distinct_positions,'deadline',current_round.deadline,'locked',current_round.deadline<=cutoff,'admin',backup,
   'own',(SELECT jsonb_build_object('players',players,'revision',revision) FROM pick_entries
   WHERE league=p_league AND season=p_season AND round_id=current_round.round_id AND account=p_actor)) INTO result;
 IF p_home THEN RETURN result; END IF;
 -- Calendar inputs are verified fixture dates supplied by the R server. A
 -- published deadline wins for its round, including after schedule changes.
 SELECT min(c.number) INTO first_available FROM jsonb_to_recordset(p_calendar) c(id text,number integer,kickoff timestamptz)
 WHERE c.kickoff>cutoff AND NOT EXISTS (SELECT FROM pick_rounds r WHERE (r.league,r.season,r.round_id)=(p_league,p_season,c.id));
 WITH candidates AS (
   SELECT r.round_id,r.number,r.deadline,r.manager,r.required,true AS stored
    FROM pick_rounds r WHERE r.league=p_league AND r.season=p_season AND r.required IS NOT NULL AND r.deadline>cutoff
   UNION ALL
   SELECT c.id,c.number,c.kickoff,r.manager,NULL,r.round_id IS NOT NULL FROM
    jsonb_to_recordset(p_calendar) c(id text,number integer,kickoff timestamptz)
    LEFT JOIN pick_rounds r ON (r.league,r.season,r.round_id)=(p_league,p_season,c.id)
    WHERE c.kickoff>cutoff AND r.required IS NULL
 ), next_round AS (SELECT * FROM candidates ORDER BY deadline,number,round_id LIMIT 1)
 SELECT jsonb_build_object('id',n.round_id,'number',n.number,'kickoff',n.deadline,'required',n.required,
   'manager',CASE WHEN n.stored THEN n.manager ELSE pick_manager(p_league,p_season,n.number,first_available) END,
   'saved',EXISTS (SELECT FROM pick_entries WHERE (league,season,round_id,account)=(p_league,p_season,n.round_id,p_actor)),
   'entries',(SELECT count(*) FROM pick_entries WHERE (league,season,round_id)=(p_league,p_season,n.round_id)))
 INTO upcoming FROM next_round n;
 SELECT jsonb_agg(c.id) INTO assignments FROM jsonb_to_recordset(p_calendar) c(id text,number integer)
 LEFT JOIN pick_rounds r ON (r.league,r.season,r.round_id)=(p_league,p_season,c.id)
 WHERE r.required IS NULL AND (backup OR coalesce(r.manager,pick_manager(p_league,p_season,c.number,first_available))=p_actor);
 result:=result || jsonb_build_object('upcoming',upcoming,'assigned_rounds',assignments);

 RETURN result || coalesce((SELECT jsonb_build_object('default_count',default_count,'default_positions',distinct_positions,'game_policy',game_policy,'fixed_manager',fixed_manager,'policy_revision',policy_revision)
   FROM pick_leagues WHERE league=p_league),jsonb_build_object('default_count',1,'default_positions',false,
    'game_policy','owner','policy_revision',0)) || jsonb_build_object(
   'pool',current_round.pool,
   'rounds',(SELECT jsonb_agg((to_jsonb(r)-'pool') || jsonb_build_object('locked',r.deadline<=cutoff) ORDER BY number) FROM pick_rounds r
     WHERE league=p_league AND season=p_season AND (backup OR manager=p_actor OR required IS NOT NULL)),
   'members',(SELECT jsonb_agg(jsonb_build_object('account',m.account,'label',m.label,'admin',m.admin,'joined',m.joined_at,
     'active',coalesce(a.verified_leagues ? p_league,false)) ORDER BY m.label,m.account)
     FROM pick_members m LEFT JOIN worker_accounts a ON a.account_id=m.account WHERE m.league=p_league),
   'entries',(SELECT jsonb_agg(jsonb_build_object('round',e.round_id,'account',e.account,'players',e.players))
     FROM pick_entries e JOIN pick_rounds r USING(league,season,round_id)
     WHERE e.league=p_league AND e.season=p_season AND r.deadline<=cutoff),
   'scores',(WITH wanted AS MATERIALIZED (
     SELECT DISTINCT r.round_id,r.number,r.competition,r.scoring,p.id
     FROM pick_entries e JOIN pick_rounds r USING(league,season,round_id) CROSS JOIN LATERAL unnest(e.players) p(id)
     WHERE e.league=p_league AND e.season=p_season AND r.deadline<=cutoff)
     SELECT jsonb_agg(jsonb_build_object('round',w.round_id,'id',w.id,'points',s.points,'status',s.score_status)) FROM wanted w
     LEFT JOIN LATERAL (SELECT x.points,x.score_status FROM player_round_points_latest x
       WHERE x.championship_id=p_league AND x.season=p_season AND x.competition_id=w.competition
       AND x.scoring_version=w.scoring AND x.player_id=w.id AND x.round=w.number
       AND (x.round_id=w.round_id OR (nullif(x.round_id,'') IS NULL AND NOT EXISTS (
         SELECT FROM match_history_entities other WHERE other.championship_id=p_league AND other.season=p_season
         AND other.competition_id=w.competition AND other.scoring_version=w.scoring AND other.player_id=w.id
         AND other.round=w.number AND other.source_round_key LIKE 'id:%' AND other.source_round_key<>'id:'||w.round_id)))
       ORDER BY x.observed_at DESC,(x.round_id=w.round_id) DESC NULLS LAST,x.source_round_key LIMIT 1) s ON true)
 );
END $$;
-- Read only the three shared factual resources used by remote game setup.
CREATE FUNCTION public.pick_setup_snapshot(p_league text,p_season text,p_competition text,p_scoring text,p_handler text)
RETURNS jsonb LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT coalesce((SELECT jsonb_build_object('key',s.resource_key,'manifest',to_jsonb(s),
    'chunks',(SELECT jsonb_agg(c.data ORDER BY c.part) FROM worker_chunks c WHERE
      (c.account_id,c.resource_key,c.version)=(s.account_id,s.resource_key,s.version)))
  FROM worker_snapshots s WHERE s.handler=p_handler AND p_handler IN
    ('get_finished_rounds','get_real_clubs','get_championship_players')
    AND s.context->>'championship_id'=p_league AND s.context->>'season'=p_season
    AND s.context->>'competition_id'=p_competition AND s.context->>'scoring_version'=p_scoring
    AND s.handler IN ('get_finished_rounds','get_real_clubs','get_championship_players')
    AND s.status IN ('ok','empty') ORDER BY s.valid_until>statement_timestamp() DESC,s.observed_at DESC LIMIT 1),'{}'::jsonb)
$$;
REVOKE ALL ON FUNCTION public.pick_admin(text,text,boolean,text,jsonb), public.pick_manager(text,text,integer,integer), public.pick_league_context(text),
 public.pick_change(text,text,text,text,jsonb,boolean), public.pick_read(text,text,text,text,boolean,boolean,jsonb),
 public.pick_setup_snapshot(text,text,text,text,text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.pick_admin(text,text,boolean,text,jsonb), public.pick_manager(text,text,integer,integer), public.pick_league_context(text),
 public.pick_change(text,text,text,text,jsonb,boolean), public.pick_read(text,text,text,text,boolean,boolean,jsonb),
 public.pick_setup_snapshot(text,text,text,text,text) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;
