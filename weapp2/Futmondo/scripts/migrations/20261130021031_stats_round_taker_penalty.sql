BEGIN;
-- Rebuild the subtotal from event counts so a replay from either worker version
-- earns the same points. Older projections without a breakdown stay pending.
CREATE FUNCTION public.stat_apply_taker_weight() RETURNS trigger
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 IF EXISTS (SELECT FROM stat_rounds r WHERE (r.league,r.season,r.round_id)=(NEW.league,NEW.season,NEW.round_id)
            AND r.category=2) THEN
   SELECT jsonb_object_agg(player,CASE WHEN jsonb_array_length(events)>=9 AND (events->>4)::int>0 THEN
     jsonb_set(events,'{2}',coalesce(to_jsonb(2*(events->>4)::int + 4*(events->>5)::int +
       3*(events->>6)::int + 3*(events->>7)::int + (events->>8)::int),'null'::jsonb))
     ELSE events END) INTO NEW.players FROM jsonb_each(NEW.players) AS p(player,events);
 END IF;
 RETURN NEW;
END $$;
REVOKE ALL ON FUNCTION public.stat_apply_taker_weight() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.stat_apply_taker_weight() TO service_role;
CREATE TRIGGER stat_apply_taker_weight BEFORE INSERT OR UPDATE OF players ON public.stat_matches
 FOR EACH ROW WHEN (NEW.players @? '$.*[4] ? (@ > 0)') EXECUTE FUNCTION public.stat_apply_taker_weight();

UPDATE public.stat_matches m SET players=m.players FROM public.stat_rounds r
 WHERE (m.league,m.season,m.round_id)=(r.league,r.season,r.round_id)
 AND r.category=2 AND m.players @? '$.*[4] ? (@ > 0)';
COMMIT;
