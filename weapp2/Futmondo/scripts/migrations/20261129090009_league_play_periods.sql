-- One row per administrator-confirmed restart. Existing historical tables
-- keep their original identities and source timestamps.
CREATE TABLE public.league_play_periods (
  championship_id text NOT NULL REFERENCES public.championships(id),
  season text NOT NULL CHECK (btrim(season) NOT IN ('','unknown')),
  effective_at timestamptz NOT NULL CHECK (isfinite(effective_at) AND effective_at <= now()),
  first_round integer NOT NULL CHECK (first_round > 0),
  opening_cash bigint CHECK (opening_cash BETWEEN 0 AND 9007199254740991),
  registered_at timestamptz NOT NULL DEFAULT now(),
  PRIMARY KEY (championship_id,season,effective_at)
);
ALTER TABLE public.league_play_periods ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.league_play_periods FROM PUBLIC,anon,authenticated,service_role;
GRANT SELECT,INSERT ON public.league_play_periods TO service_role;

-- The existing daily reader groups by insert time. This period-specific
-- projection filters the original observation instant before picking a day.
CREATE FUNCTION public.league_period_team_history_daily(
  p_championship_id text,p_competition_id text,p_season text,p_from timestamptz)
RETURNS TABLE(user_team_id text,teamname text,day date,points integer,budget bigint,
  "position" integer,team_value bigint,recorded_at timestamptz)
LANGUAGE sql STABLE SECURITY INVOKER SET search_path='' AS $$
  SELECT DISTINCT ON (h.user_team_id,(coalesce(h.observed_at,h.recorded_at) AT TIME ZONE 'UTC')::date)
    h.user_team_id,t.name,(coalesce(h.observed_at,h.recorded_at) AT TIME ZONE 'UTC')::date,
    h.points,h.budget,h.position,h.team_value,coalesce(h.observed_at,h.recorded_at)
  FROM public.user_team_history h JOIN public.user_teams t
    ON t.id=h.user_team_id AND t.championship_id=h.championship_id
  WHERE h.championship_id=p_championship_id AND h.competition_id=p_competition_id AND h.season=p_season
    AND coalesce(h.observed_at,h.recorded_at)>=p_from
  ORDER BY h.user_team_id,(coalesce(h.observed_at,h.recorded_at) AT TIME ZONE 'UTC')::date,
    coalesce(h.observed_at,h.recorded_at) DESC,h.id DESC
$$;
REVOKE ALL ON FUNCTION public.league_period_team_history_daily(text,text,text,timestamptz) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.league_period_team_history_daily(text,text,text,timestamptz) TO service_role;
NOTIFY pgrst,'reload schema';
