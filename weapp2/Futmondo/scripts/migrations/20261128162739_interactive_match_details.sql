BEGIN;
CREATE TABLE public.lineup_match_details (
 account_id text NOT NULL, championship_id text NOT NULL, competition_id text NOT NULL,
 season text NOT NULL, scoring_version text NOT NULL, round_id text NOT NULL, match_id text NOT NULL,
 observed_at timestamptz NOT NULL, valid_until timestamptz NOT NULL,
 complete boolean NOT NULL, payload jsonb NOT NULL,
 PRIMARY KEY (account_id,championship_id,competition_id,season,scoring_version,round_id,match_id),
 CHECK (valid_until>=observed_at AND jsonb_typeof(payload)='object' AND octet_length(payload::text)<=1048576)
);
ALTER TABLE public.lineup_match_details ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.lineup_match_details FROM PUBLIC,anon,authenticated;
GRANT SELECT, INSERT, UPDATE ON public.lineup_match_details TO service_role;

CREATE FUNCTION public.keep_newer_match_detail() RETURNS trigger LANGUAGE plpgsql
SECURITY INVOKER SET search_path='' AS $$
BEGIN
 IF NEW.observed_at < OLD.observed_at THEN RETURN NULL; END IF;
 RETURN NEW;
END $$;
REVOKE ALL ON FUNCTION public.keep_newer_match_detail() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.keep_newer_match_detail() TO service_role;
CREATE TRIGGER keep_newer_match_detail BEFORE UPDATE ON public.lineup_match_details
 FOR EACH ROW EXECUTE FUNCTION public.keep_newer_match_detail();
NOTIFY pgrst,'reload schema';
COMMIT;
