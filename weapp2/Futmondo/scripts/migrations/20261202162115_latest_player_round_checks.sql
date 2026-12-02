-- Seek the next scope and player in player_round_checks_league_context.
-- The first check in each player group carries its latest source timestamp.
CREATE OR REPLACE VIEW public.player_round_dataset
WITH (security_invoker = true) AS
SELECT 'point'::text AS row_kind,
 championship_id, player_id, season, scoring_version, round, points,
 score_status, observed_at, occurred_at, round_start_at,
 NULL::timestamptz AS checked_at, NULL::text AS result_status, NULL::integer AS point_count,
 competition_id, source_round_key, round_id, match_id, source_round_number
FROM public.player_round_points_latest
UNION ALL
SELECT 'check'::text AS row_kind,
 championship_id, player_id, season, scoring_version, NULL::integer AS round, NULL::numeric AS points,
 NULL::text AS score_status, NULL::timestamptz AS observed_at,
 NULL::timestamptz AS occurred_at, NULL::timestamptz AS round_start_at,
 checked_at, result_status, point_count,
 competition_id, NULL::text AS source_round_key, NULL::text AS round_id, NULL::text AS match_id, NULL::numeric AS source_round_number
FROM (
WITH RECURSIVE scopes AS (
  (SELECT championship_id, competition_id, season, scoring_version
   FROM public.player_round_history_checks
   ORDER BY championship_id, competition_id, season, scoring_version LIMIT 1)
  UNION ALL
  SELECT next_scope.* FROM scopes AS prior
  CROSS JOIN LATERAL (
    SELECT championship_id, competition_id, season, scoring_version
    FROM public.player_round_history_checks AS c
    WHERE (c.championship_id, c.competition_id, c.season, c.scoring_version) >
          (prior.championship_id, prior.competition_id, prior.season, prior.scoring_version)
    ORDER BY championship_id, competition_id, season, scoring_version LIMIT 1
  ) AS next_scope
)
SELECT s.championship_id, s.competition_id, s.season, s.scoring_version, latest.*
FROM scopes AS s
CROSS JOIN LATERAL (
  WITH RECURSIVE latest_check AS (
    (SELECT c.player_id, c.checked_at, c.result_status, c.point_count
     FROM public.player_round_history_checks AS c
     WHERE (c.championship_id, c.competition_id, c.season, c.scoring_version) =
           (s.championship_id, s.competition_id, s.season, s.scoring_version)
     ORDER BY c.player_id, c.checked_at DESC LIMIT 1)
    UNION ALL
    SELECT next_player.* FROM latest_check AS prior
    CROSS JOIN LATERAL (
      SELECT c.player_id, c.checked_at, c.result_status, c.point_count
      FROM public.player_round_history_checks AS c
      WHERE (c.championship_id, c.competition_id, c.season, c.scoring_version) =
            (s.championship_id, s.competition_id, s.season, s.scoring_version)
        AND c.player_id > prior.player_id
      ORDER BY c.player_id, c.checked_at DESC LIMIT 1
    ) AS next_player
  )
  SELECT * FROM latest_check
) AS latest
) checks;
