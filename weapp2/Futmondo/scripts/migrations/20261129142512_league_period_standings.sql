-- A closing marker bounds a historical period. A backdated marker immediately
-- changes the lower bound without copying or changing the underlying observations.
ALTER TABLE public.user_team_history ADD COLUMN IF NOT EXISTS team_name text;
CREATE OR REPLACE FUNCTION public.league_period_results(
  p_championship_id text,p_competition_id text,p_season text,p_until timestamptz,p_account_id text)
RETURNS TABLE(team_id text,team_name text,points integer,"position" integer,squad_value bigint,
  standings_at timestamptz,complete_standings boolean,spent numeric,sales numeric,
  observed_cash numeric,cash_at timestamptz)
LANGUAGE sql STABLE SECURITY INVOKER SET search_path='' AS $$
 WITH bounds AS (
   SELECT coalesce((SELECT max(p.effective_at) FROM public.league_play_periods p
     WHERE p.championship_id=end_marker.championship_id AND p.season=end_marker.season
       AND p.effective_at<end_marker.effective_at),'-infinity'::timestamptz) AS lo,
     end_marker.effective_at AS hi
   FROM public.league_play_periods end_marker WHERE end_marker.championship_id=p_championship_id
     AND end_marker.season=p_season AND end_marker.effective_at=p_until
 ), history AS MATERIALIZED (
   SELECT h.user_team_id,h.team_name,h.points,h.position,h.team_value,h.active_teams_count,
     coalesce(h.observed_at,h.recorded_at) AS at,h.id
   FROM bounds b JOIN public.user_team_history h ON h.championship_id=p_championship_id
     AND h.competition_id=p_competition_id AND h.season=p_season
     AND coalesce(h.observed_at,h.recorded_at)>=b.lo AND coalesce(h.observed_at,h.recorded_at)<b.hi
 ), batches AS (
   SELECT at,count(DISTINCT user_team_id)=max(active_teams_count)
     AND min(active_teams_count)=max(active_teams_count) AS complete
   FROM history WHERE active_teams_count>0 GROUP BY at
 ), last_batch AS (
   SELECT * FROM batches ORDER BY complete DESC,at DESC LIMIT 1
 ), standing AS (
   SELECT DISTINCT ON(h.user_team_id) h.*, b.complete AND NOT EXISTS
     (SELECT 1 FROM batches newer WHERE newer.at>b.at) AS complete_standings
   FROM history h LEFT JOIN last_batch b ON true
   WHERE b.at IS NULL OR (h.at=b.at AND h.active_teams_count>0)
   ORDER BY h.user_team_id,h.at DESC,h.id DESC
 ), transfers AS (
   SELECT x.buyer_team_id,x.seller_team_id,x.price FROM public.market_transactions x,bounds b
   WHERE x.championship_id=p_championship_id AND x.competition_id=p_competition_id
     AND x.season=p_season AND x.transaction_date>=b.lo AND x.transaction_date<b.hi
 ), totals AS (
   SELECT side.team_id,sum(side.spent) AS spent,sum(side.sales) AS sales FROM transfers t
   CROSS JOIN LATERAL (VALUES(t.buyer_team_id,t.price,0::bigint),(t.seller_team_id,0::bigint,t.price))
     AS side(team_id,spent,sales)
   WHERE nullif(side.team_id,'') IS NOT NULL GROUP BY side.team_id
 ), cash AS (
   SELECT e.source_id AS team_id,(s.payload->>'budget')::numeric AS amount,t.observed_at
   FROM bounds b JOIN public.finance_history_entities e ON e.account_id=p_account_id
     AND e.championship_id=p_championship_id AND e.competition_id=p_competition_id
     AND e.season=p_season AND e.evidence_type='team'
   CROSS JOIN LATERAL (SELECT f.observed_at,f.state_id FROM public.finance_history_times f
     JOIN public.finance_history_states fs ON fs.state_id=f.state_id
     WHERE f.entity_id=e.entity_id AND f.observed_at>=b.lo AND f.observed_at<b.hi
       AND jsonb_typeof(fs.payload->'budget')='number' ORDER BY f.observed_at DESC LIMIT 1) t
   JOIN public.finance_history_states s ON s.state_id=t.state_id
 ), ids AS (
   SELECT user_team_id AS id FROM standing UNION SELECT totals.team_id FROM totals UNION SELECT cash.team_id FROM cash
 )
 SELECT ids.id,coalesce(nullif(h.team_name,''),u.name,ids.id),h.points,h.position,h.team_value,h.at,
   coalesce(h.complete_standings,false),coalesce(t.spent,0),coalesce(t.sales,0),c.amount,c.observed_at
 FROM ids LEFT JOIN public.user_teams u ON u.id=ids.id AND u.championship_id=p_championship_id
 LEFT JOIN standing h ON h.user_team_id=ids.id LEFT JOIN totals t ON t.team_id=ids.id
 LEFT JOIN cash c ON c.team_id=ids.id ORDER BY h.points DESC NULLS LAST,h.team_value DESC NULLS LAST,ids.id
$$;
REVOKE ALL ON FUNCTION public.league_period_results(text,text,text,timestamptz,text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.league_period_results(text,text,text,timestamptz,text) TO service_role;
NOTIFY pgrst,'reload schema';
