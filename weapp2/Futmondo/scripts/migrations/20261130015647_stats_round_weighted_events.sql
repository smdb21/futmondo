BEGIN;
-- Pre-upgrade projections lack the breakdown needed to weight disciplinary events.
-- Keep them retryable while old workers or match cards finish in-flight writes.
CREATE FUNCTION public.stat_require_weighted_events() RETURNS trigger
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 IF EXISTS (SELECT FROM stat_rounds r WHERE (r.league,r.season,r.round_id)=(NEW.league,NEW.season,NEW.round_id) AND r.category=2)
 AND EXISTS (SELECT FROM jsonb_each(NEW.players) p WHERE jsonb_array_length(p.value)<9) THEN
   SELECT jsonb_object_agg(p.key,CASE WHEN jsonb_array_length(p.value)<9 THEN jsonb_set(p.value,'{2}','null'::jsonb)
     ELSE p.value END) INTO NEW.players FROM jsonb_each(NEW.players) p;
   NEW.complete:=false;
 END IF;
 RETURN NEW;
END $$;
REVOKE ALL ON FUNCTION public.stat_require_weighted_events() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.stat_require_weighted_events() TO service_role;
CREATE TRIGGER stat_require_weighted_events BEFORE INSERT OR UPDATE ON public.stat_matches
 FOR EACH ROW EXECUTE FUNCTION public.stat_require_weighted_events();

UPDATE public.stat_matches m SET complete=false FROM public.stat_rounds r
 WHERE (m.league,m.season,m.round_id)=(r.league,r.season,r.round_id) AND r.category=2
 AND EXISTS (SELECT FROM jsonb_each(m.players) p WHERE jsonb_array_length(p.value)<9);
COMMIT;
