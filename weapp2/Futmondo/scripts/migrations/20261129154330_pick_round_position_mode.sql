BEGIN;
-- NULL identifies rounds created before per-round modes. Published legacy
-- entries continue to use their original count and distinct_positions flag.
ALTER TABLE public.pick_rounds ADD COLUMN position_mode text
  CHECK (position_mode IN ('any','distinct','GK','DEF','MID','FWD')),
  ADD CONSTRAINT pick_round_distinct_four CHECK (position_mode <> 'distinct' OR required IS NULL OR required=4);

CREATE OR REPLACE FUNCTION public.pick_change(p_actor text,p_league text,p_season text,p_action text,p_data jsonb)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE
 membership jsonb; is_admin boolean; defaults integer; position_rule boolean; target text:=p_data->>'round_id';
 saved pick_rounds; club_ids text[]; blocked_ids text[]; selection text[]; eligible jsonb;
 mode text; requested integer; effective integer; cutoff timestamptz; version integer; actor_label text;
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
     INSERT INTO pick_rounds(league,season,round_id,competition,scoring,number,deadline,clubs,exclusions,count_override,required,pool,source_at,distinct_positions,position_mode)
     VALUES(p_league,p_season,target,p_data->>'competition_id',p_data->>'scoring_version',(p_data->>'number')::integer,cutoff,
       club_ids,blocked_ids,requested,effective,eligible,(p_data->>'source_at')::timestamptz,p_action='publish' AND position_rule,mode)
     ON CONFLICT (league,season,round_id) DO UPDATE SET clubs=EXCLUDED.clubs,exclusions=EXCLUDED.exclusions,
       count_override=EXCLUDED.count_override,required=EXCLUDED.required,pool=EXCLUDED.pool,deadline=EXCLUDED.deadline,
       competition=EXCLUDED.competition,scoring=EXCLUDED.scoring,number=EXCLUDED.number,
       source_at=EXCLUDED.source_at,distinct_positions=EXCLUDED.distinct_positions,position_mode=EXCLUDED.position_mode,revision=pick_rounds.revision+1;
   ELSE RAISE EXCEPTION 'Unknown pick action'; END IF;
 END IF;
 RETURN jsonb_build_object('ok',true);
END $$;

NOTIFY pgrst,'reload schema';
COMMIT;
