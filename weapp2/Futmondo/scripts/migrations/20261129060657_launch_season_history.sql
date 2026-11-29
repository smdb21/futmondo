SET LOCAL lock_timeout = '4s';

-- Keep the launch season's opaque source identifier until a second season is admitted.
CREATE OR REPLACE FUNCTION public.record_season(value text) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE SET search_path=pg_catalog AS $$
  SELECT CASE WHEN coalesce(btrim(value),'') IN ('','unknown') THEN '2025-2026' ELSE value END
$$;
REVOKE ALL ON FUNCTION public.record_season(text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.record_season(text) TO service_role;

CREATE OR REPLACE FUNCTION public.fill_record_season() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog AS $$
BEGIN
  NEW.season := public.record_season(NEW.season);
  RETURN NEW;
END $$;
REVOKE ALL ON FUNCTION public.fill_record_season() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.fill_record_season() TO service_role;

DO $guard$
DECLARE tbl text;
BEGIN
  FOREACH tbl IN ARRAY ARRAY['finance_history_entities','fixture_observations','league_context_observations',
    'league_rule_snapshots','lineup_match_details','market_transactions','match_history_entities','membership_entities',
    'player_daily_snapshots','player_round_history_checks','price_history_entities','round_dream_team',
    'team_lineup_snapshots','user_team_history'] LOOP
    IF tbl='fixture_observations' AND to_regclass('public.fixture_observations') IS NULL THEN CONTINUE; END IF;
    EXECUTE format('CREATE OR REPLACE TRIGGER fill_record_season BEFORE INSERT OR UPDATE OF season ON public.%I
      FOR EACH ROW WHEN (coalesce(btrim(NEW.season),'''') IN ('''',''unknown'')) EXECUTE FUNCTION public.fill_record_season()',tbl);
  END LOOP;
END $guard$;

-- A signed baseline must be serialized with the same identity inside and out.
ALTER TABLE public.complete_history_baselines DROP CONSTRAINT IF EXISTS complete_baseline_has_season;
ALTER TABLE public.complete_history_baselines ADD CONSTRAINT complete_baseline_has_season
  CHECK (season = public.record_season(season));

-- Normalize before the existing observation lock and conflict lookup. Preserve
-- the installed writer version, including its retention and access semantics.
DO $writers$
DECLARE writer regprocedure; def text; marker text;
BEGIN
  FOREACH writer IN ARRAY ARRAY['public.price_history_write(jsonb,text,boolean)'::regprocedure,
    'public.match_history_write(jsonb,text,boolean)'::regprocedure,
    'public.finance_history_write(jsonb,text,boolean)'::regprocedure,
    'public.membership_write(jsonb,boolean)'::regprocedure] LOOP
    def := pg_get_functiondef(writer);
    IF strpos(def,'r.season := public.record_season(r.season);') > 0 THEN CONTINUE; END IF;
    marker := substring(def from 'r:=jsonb_populate_record[(][^;]+[)];');
    IF marker IS NULL OR array_length(string_to_array(def,marker),1) <> 2 THEN
      RAISE EXCEPTION 'Unrecognized history writer %',writer;
    END IF;
    EXECUTE replace(def,marker,marker||chr(10)||' r.season := public.record_season(r.season);');
  END LOOP;
END $writers$;

-- First run scripts/repairs/repair_launch_season_baselines.R --apply for signed envelopes.
-- A season is the only field established by the owner's launch-history guarantee.
LOCK TABLE public.match_history_entities,public.match_history_states,public.match_history_times,
  public.finance_history_entities,public.finance_history_states,public.finance_history_times
  IN SHARE ROW EXCLUSIVE MODE;

DO $merge$
DECLARE family text; keys text; source_table text; states text; times text; conflict boolean;
BEGIN
  FOREACH family IN ARRAY ARRAY['match','finance'] LOOP
    source_table := family||'_history_entities';
    states := family||'_history_states';
    times := family||'_history_times';
    keys := CASE family WHEN 'match' THEN 'player_id,championship_id,competition_id,scoring_version,round,source_round_key'
      ELSE 'account_id,championship_id,competition_id,evidence_type,source_id' END;
    EXECUTE format('CREATE TEMP TABLE launch_season_pairs ON COMMIT DROP AS
      SELECT x.entity_id AS src,y.entity_id AS dst FROM public.%1$I x JOIN public.%1$I y USING (%2$s)
      WHERE x.season IS DISTINCT FROM public.record_season(x.season) AND y.season=public.record_season(x.season)',source_table,keys);
    EXECUTE format('SELECT EXISTS(SELECT FROM launch_season_pairs p
      JOIN public.%1$I a ON a.entity_id=p.src JOIN public.%1$I b ON b.entity_id=p.dst AND b.observed_at=a.observed_at
      JOIN public.%2$I s ON s.state_id=a.state_id JOIN public.%2$I t ON t.state_id=b.state_id
      WHERE (to_jsonb(s)-''entity_id''-''state_id'') IS DISTINCT FROM (to_jsonb(t)-''entity_id''-''state_id''))',times,states) INTO conflict;
    IF conflict THEN RAISE EXCEPTION 'Conflicting % evidence at identical source time',family; END IF;
    EXECUTE format('DELETE FROM public.%1$I a USING launch_season_pairs p,public.%1$I b
      WHERE a.entity_id=p.src AND b.entity_id=p.dst AND a.observed_at=b.observed_at',times);
    -- Both sides of the composite FK move in the same statement. Preserve the
    -- original state IDs, timestamps and revisions, including historical scores.
    EXECUTE format('WITH moved AS (UPDATE public.%1$I s SET entity_id=p.dst FROM launch_season_pairs p
      WHERE s.entity_id=p.src RETURNING s.state_id,s.entity_id)
      UPDATE public.%2$I t SET entity_id=m.entity_id FROM moved m WHERE t.state_id=m.state_id',states,times);
    EXECUTE format('DELETE FROM public.%I e USING launch_season_pairs p WHERE e.entity_id=p.src',source_table);
    DROP TABLE launch_season_pairs;
  END LOOP;
END $merge$;

-- A historical scope correction cannot publish a transfer to the clause worker.
ALTER TABLE public.market_transactions DISABLE TRIGGER clause_observed_transfer;
DO $facts$
DECLARE tbl text;
BEGIN
  FOREACH tbl IN ARRAY ARRAY['finance_history_entities','fixture_observations','league_context_observations',
    'league_rule_snapshots','lineup_match_details','market_transactions','match_history_entities','membership_entities',
    'player_daily_snapshots','player_round_history_checks','price_history_entities','round_dream_team','user_team_history'] LOOP
    IF tbl='fixture_observations' AND to_regclass('public.fixture_observations') IS NULL THEN CONTINUE; END IF;
    EXECUTE format('UPDATE public.%I SET season=public.record_season(season)
      WHERE season IS DISTINCT FROM public.record_season(season)',tbl);
  END LOOP;
END $facts$;
ALTER TABLE public.market_transactions ENABLE TRIGGER clause_observed_transfer;
UPDATE public.team_lineup_snapshots
SET season=public.record_season(season),payload=jsonb_set(payload,'{season}',to_jsonb(public.record_season(season)))
WHERE season IS DISTINCT FROM public.record_season(season)
  AND coalesce(nullif(btrim(payload->>'season'),''),'unknown')='unknown';
DO $verify$
BEGIN
  IF EXISTS(SELECT FROM public.team_lineup_snapshots WHERE season IS DISTINCT FROM public.record_season(season)) THEN
    RAISE EXCEPTION 'Conflicting season in saved lineup payload';
  END IF;
END $verify$;
