BEGIN;
ALTER TABLE public.pick_leagues ADD COLUMN distinct_positions boolean NOT NULL DEFAULT false;
ALTER TABLE public.pick_rounds ADD COLUMN distinct_positions boolean NOT NULL DEFAULT false;

CREATE OR REPLACE FUNCTION public.pick_change(p_actor text,p_league text,p_season text,p_action text,p_data jsonb)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE
 membership jsonb; is_admin boolean; defaults integer; position_rule boolean; target text:=p_data->>'round_id';
 saved pick_rounds; club_ids text[]; blocked_ids text[]; selection text[]; eligible jsonb;
 requested integer; effective integer; cutoff timestamptz; version integer; actor_label text;
BEGIN
 SELECT verified_leagues->p_league INTO membership FROM worker_accounts WHERE account_id=p_actor FOR SHARE;
 IF membership IS NULL THEN RETURN jsonb_build_object('error','League membership is awaiting verification.'); END IF;
 IF p_action='visit' THEN
   INSERT INTO pick_leagues(league) VALUES(p_league) ON CONFLICT DO NOTHING;
 END IF;
 SELECT default_count,distinct_positions INTO STRICT defaults,position_rule FROM pick_leagues WHERE league=p_league FOR UPDATE;
 IF p_action='visit' THEN
   actor_label:=coalesce(nullif(trim(p_data->>'label'),''),p_actor);
   INSERT INTO pick_members(league,account,label) VALUES(p_league,p_actor,actor_label)
    ON CONFLICT (league,account) DO UPDATE SET label=excluded.label WHERE pick_members.label<>excluded.label;
   IF NOT EXISTS (SELECT FROM pick_members m JOIN worker_accounts a ON a.account_id=m.account
      WHERE m.league=p_league AND m.admin AND a.verified_leagues ? p_league) THEN
     UPDATE pick_members SET admin=(account=p_actor) WHERE league=p_league AND (admin OR account=p_actor);
   END IF;
   RETURN jsonb_build_object('ok',true);
 END IF;
 SELECT admin INTO is_admin FROM pick_members WHERE league=p_league AND account=p_actor;
 IF is_admin IS NULL OR (p_action<>'entry' AND NOT is_admin) THEN
   RETURN jsonb_build_object('error','You no longer have permission for this action.'); END IF;
 IF p_action='role' THEN
   IF NOT EXISTS (SELECT FROM worker_accounts WHERE account_id=p_data->>'account' AND verified_leagues ? p_league) THEN
     RETURN jsonb_build_object('error','Choose a verified league member.'); END IF;
   IF NOT (p_data->>'admin')::boolean AND NOT EXISTS (
     SELECT FROM pick_members m JOIN worker_accounts a ON a.account_id=m.account
     WHERE m.league=p_league AND m.admin AND m.account<>p_data->>'account' AND a.verified_leagues ? p_league) THEN
     RETURN jsonb_build_object('error','Appoint another admin first.'); END IF;
   UPDATE pick_members SET admin=(p_data->>'admin')::boolean WHERE league=p_league AND account=p_data->>'account';
   IF NOT FOUND THEN RETURN jsonb_build_object('error','Member has not visited this league.'); END IF;
 ELSIF p_action='default' THEN
   IF defaults IS DISTINCT FROM (p_data->>'previous')::integer THEN RETURN jsonb_build_object('error','League settings changed. Reload before saving.'); END IF;
   IF p_data ? 'distinct_positions' AND position_rule IS DISTINCT FROM (p_data->>'previous_positions')::boolean THEN
     RETURN jsonb_build_object('error','League settings changed. Reload before saving.'); END IF;
   position_rule:=coalesce((p_data->>'distinct_positions')::boolean,position_rule);
   IF position_rule AND (p_data->>'count')::integer>4 THEN
     RETURN jsonb_build_object('error','Choose at most four players when different positions are required.'); END IF;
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
     eligible:='{}';
     IF p_action='publish' THEN
       effective:=coalesce(requested,defaults);
       IF effective IS DISTINCT FROM (p_data->>'expected')::integer THEN RETURN jsonb_build_object('error','The required count changed. Review the preview.'); END IF;
       IF position_rule IS DISTINCT FROM coalesce((p_data->>'expected_positions')::boolean,false) THEN
         RETURN jsonb_build_object('error','League settings changed. Reload before saving.'); END IF;
       eligible:=p_data->'pool';
       IF cardinality(club_ids)=0 OR jsonb_typeof(eligible) IS DISTINCT FROM 'object'
         OR (SELECT count(*) FROM jsonb_object_keys(eligible))<effective OR eligible ?| blocked_ids
         OR EXISTS (SELECT FROM jsonb_each(eligible) e WHERE (e.value->>'club') IS NULL OR NOT (e.value->>'club'=ANY(club_ids)))
         OR p_data->>'source_at' IS NULL THEN RETURN jsonb_build_object('error','The eligible pool is incomplete or too small.'); END IF;
       IF position_rule THEN
         IF EXISTS (SELECT FROM jsonb_each(eligible) e WHERE coalesce(e.value->>'position','') NOT IN ('GK','DEF','MID','FWD')) THEN
           RETURN jsonb_build_object('error','Every eligible player needs a verified primary position.'); END IF;
         IF (SELECT count(DISTINCT (e.value->>'position')) FROM jsonb_each(eligible) e)<effective THEN
           RETURN jsonb_build_object('error','The pool needs more different positions or a lower pick count.'); END IF;
       END IF;
     END IF;
     INSERT INTO pick_rounds(league,season,round_id,competition,scoring,number,deadline,clubs,exclusions,count_override,required,pool,source_at,distinct_positions)
     VALUES(p_league,p_season,target,p_data->>'competition_id',p_data->>'scoring_version',(p_data->>'number')::integer,cutoff,
       club_ids,blocked_ids,requested,effective,eligible,(p_data->>'source_at')::timestamptz,p_action='publish' AND position_rule)
     ON CONFLICT (league,season,round_id) DO UPDATE SET clubs=EXCLUDED.clubs,exclusions=EXCLUDED.exclusions,
       count_override=EXCLUDED.count_override,required=EXCLUDED.required,pool=EXCLUDED.pool,deadline=EXCLUDED.deadline,
       competition=EXCLUDED.competition,scoring=EXCLUDED.scoring,number=EXCLUDED.number,
       source_at=EXCLUDED.source_at,distinct_positions=EXCLUDED.distinct_positions,revision=pick_rounds.revision+1;
   ELSE RAISE EXCEPTION 'Unknown pick action'; END IF;
 END IF;
 RETURN jsonb_build_object('ok',true);
END $$;

CREATE OR REPLACE FUNCTION public.pick_read(p_actor text,p_league text,p_season text,p_round text DEFAULT NULL,p_home boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE viewer pick_members; result jsonb; current_round pick_rounds; cutoff timestamptz:=statement_timestamp();
BEGIN
 SELECT m.* INTO viewer FROM pick_members m JOIN worker_accounts a ON a.account_id=m.account
 WHERE m.league=p_league AND m.account=p_actor AND a.verified_leagues ? p_league;
 IF NOT FOUND THEN RETURN jsonb_build_object('error','League membership is awaiting verification.'); END IF;
 SELECT * INTO current_round FROM pick_rounds r WHERE r.league=p_league AND r.season=p_season
 AND (p_round IS NULL OR r.round_id=p_round) AND (r.required IS NOT NULL OR (viewer.admin AND NOT p_home AND p_round IS NOT NULL))
 ORDER BY (r.deadline>cutoff) DESC, CASE WHEN r.deadline>cutoff THEN r.deadline END ASC,r.deadline DESC LIMIT 1;
 SELECT jsonb_build_object('round_id',current_round.round_id,'number',current_round.number,'required',current_round.required,
   'distinct_positions',current_round.distinct_positions,'deadline',current_round.deadline,'locked',current_round.deadline<=cutoff,'admin',viewer.admin,
   'own',(SELECT jsonb_build_object('players',players,'revision',revision) FROM pick_entries
   WHERE league=p_league AND season=p_season AND round_id=current_round.round_id AND account=p_actor)) INTO result;
 IF p_home THEN RETURN result; END IF;
 RETURN result || (SELECT jsonb_build_object('default_count',default_count,'default_positions',distinct_positions)
   FROM pick_leagues WHERE league=p_league) || jsonb_build_object(
   'pool',current_round.pool,
   'rounds',(SELECT jsonb_agg((to_jsonb(r)-'pool') || jsonb_build_object('locked',r.deadline<=cutoff) ORDER BY number) FROM pick_rounds r
     WHERE league=p_league AND season=p_season AND (viewer.admin OR required IS NOT NULL)),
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
NOTIFY pgrst,'reload schema';
COMMIT;
