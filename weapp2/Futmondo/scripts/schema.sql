-- Futmondo factual application schema for NEW databases only
-- Existing installations use the forward migrations; do not rerun retired migrations.
BEGIN;

-- 1. Championships Table (Metadata for leagues)
CREATE TABLE IF NOT EXISTS championships (
    id TEXT PRIMARY KEY,
    name TEXT NOT NULL,
    mode TEXT,
    sport TEXT,
    created_at TIMESTAMPTZ DEFAULT NOW()
);

-- 2. Real Clubs Table (source club identities across football competitions)
CREATE TABLE IF NOT EXISTS real_clubs (
    id TEXT PRIMARY KEY,
    name TEXT NOT NULL,
    logo TEXT,
    created_at TIMESTAMPTZ DEFAULT NOW()
);

-- 3. Players Catalog Table (Player bio & static details)
CREATE TABLE IF NOT EXISTS players (
    id TEXT PRIMARY KEY,
    name TEXT NOT NULL,
    slug TEXT NOT NULL,
    role TEXT,
    role2 TEXT,
    photo TEXT,
    real_club_id TEXT REFERENCES real_clubs(id) ON DELETE SET NULL,
    status TEXT,
    rating INTEGER,
    created_at TIMESTAMPTZ DEFAULT NOW()
);

-- 4. User Teams Table (Championship members)
CREATE TABLE IF NOT EXISTS user_teams (
    id TEXT PRIMARY KEY,
    championship_id TEXT REFERENCES championships(id) ON DELETE CASCADE,
    name TEXT NOT NULL,
    budget BIGINT DEFAULT 0,
    points INTEGER DEFAULT 0,
    position INTEGER,
    team_value BIGINT DEFAULT 0,
    is_active BOOLEAN DEFAULT TRUE,
    created_at TIMESTAMPTZ DEFAULT NOW()
);

-- 5. User Team History (League Standings Progress tracking)
CREATE TABLE IF NOT EXISTS user_team_history (
    id BIGSERIAL PRIMARY KEY,
    user_team_id TEXT REFERENCES user_teams(id) ON DELETE CASCADE,
    championship_id TEXT NOT NULL REFERENCES championships(id),
    competition_id TEXT NOT NULL DEFAULT 'unknown',
    season TEXT NOT NULL DEFAULT 'unknown',
    points INTEGER NOT NULL,
    budget BIGINT,
    position INTEGER,
    team_value BIGINT DEFAULT 0,
    round_number INTEGER,
    active_teams_count INTEGER,
    observed_at TIMESTAMPTZ,
    recorded_at TIMESTAMPTZ DEFAULT NOW()
);

-- 6. Player History (Roster & Market snapshots for trends)
CREATE TABLE IF NOT EXISTS player_history (
    id BIGSERIAL PRIMARY KEY,
    player_id TEXT REFERENCES players(id) ON DELETE CASCADE,
    championship_id TEXT REFERENCES championships(id) ON DELETE CASCADE,
    competition_id TEXT NOT NULL DEFAULT 'unknown',
    season TEXT NOT NULL DEFAULT 'unknown',
    value BIGINT NOT NULL,
    change BIGINT DEFAULT 0,
    points INTEGER DEFAULT 0,
    avg_points NUMERIC,
    avg_last_five NUMERIC,
    matches INTEGER DEFAULT 0,
    observed_at TIMESTAMPTZ,
    recorded_at TIMESTAMPTZ DEFAULT NOW()
);

-- 7. Market Transactions (Offers, Clause log, and Pressroom transfer feed)
CREATE TABLE IF NOT EXISTS market_transactions (
    id BIGSERIAL PRIMARY KEY,
    player_id TEXT REFERENCES players(id) ON DELETE CASCADE,
    championship_id TEXT REFERENCES championships(id) ON DELETE CASCADE,
    competition_id TEXT NOT NULL DEFAULT 'unknown',
    season TEXT NOT NULL DEFAULT 'unknown',
    buyer_team_id TEXT REFERENCES user_teams(id) ON DELETE SET NULL,
    seller_team_id TEXT REFERENCES user_teams(id) ON DELETE SET NULL,
    price BIGINT NOT NULL,
    is_clause BOOLEAN DEFAULT NULL,
    source_event_id TEXT,
    provenance TEXT NOT NULL DEFAULT 'futmondo_pressroom',
    transaction_date TIMESTAMPTZ DEFAULT NOW()
);

-- 8. ROUND DREAM TEAM (Best 11 & MVP Accolades per Round)
CREATE TABLE IF NOT EXISTS round_dream_team (
    id BIGSERIAL PRIMARY KEY,
    championship_id TEXT REFERENCES championships(id) ON DELETE CASCADE,
    competition_id TEXT NOT NULL DEFAULT 'unknown',
    season TEXT NOT NULL DEFAULT 'unknown',
    scoring_version TEXT NOT NULL DEFAULT 'unknown',
    round_id TEXT NOT NULL,
    round_number NUMERIC NOT NULL,
    player_id TEXT REFERENCES players(id) ON DELETE CASCADE,
    player_name TEXT,
    player_role TEXT,
    points INTEGER NOT NULL DEFAULT 0,
    is_mvp BOOLEAN DEFAULT FALSE,
    is_finished BOOLEAN DEFAULT TRUE,
    updated_at TIMESTAMPTZ DEFAULT NOW(),
    CONSTRAINT round_dream_team_context_round_key UNIQUE(championship_id, competition_id, season, scoring_version, round_id, player_id)
);

-- ============================================================
-- High-Performance Indices
-- ============================================================

-- Fast historical analysis queries
CREATE INDEX IF NOT EXISTS idx_player_history_player ON player_history(player_id, recorded_at DESC);
CREATE INDEX IF NOT EXISTS idx_player_history_championship ON player_history(championship_id, recorded_at DESC);

-- Fast team standings tracking queries
CREATE INDEX IF NOT EXISTS idx_team_history_team ON user_team_history(user_team_id, recorded_at DESC);

-- Fast transaction log queries
CREATE INDEX IF NOT EXISTS idx_transactions_player ON market_transactions(player_id, transaction_date DESC);
CREATE INDEX IF NOT EXISTS idx_transactions_championship ON market_transactions(championship_id, transaction_date DESC);

-- Fast dream team lookups per round
CREATE INDEX IF NOT EXISTS idx_dream_team_round ON round_dream_team(championship_id, round_number);
CREATE INDEX IF NOT EXISTS idx_dream_team_player ON round_dream_team(player_id);

-- ============================================================
-- League-specific observed snapshots
-- ============================================================

-- 9. Player Daily Snapshots (Valuation, stats, and ownership snapshots)
CREATE TABLE IF NOT EXISTS player_daily_snapshots (
    id BIGSERIAL PRIMARY KEY,
    player_id TEXT REFERENCES players(id) ON DELETE CASCADE,
    championship_id TEXT REFERENCES championships(id) ON DELETE CASCADE,
    competition_id TEXT NOT NULL DEFAULT 'unknown',
    season TEXT NOT NULL DEFAULT 'unknown',
    value BIGINT NOT NULL,
    daily_change BIGINT DEFAULT 0,
    points INTEGER DEFAULT 0,
    role TEXT, role2 TEXT, primary_role TEXT, rating NUMERIC,
    status TEXT,
    owner_team_id TEXT REFERENCES user_teams(id) ON DELETE SET NULL,
    is_on_market BOOLEAN DEFAULT FALSE,
    clause_price BIGINT,
    snapshot_date DATE DEFAULT CURRENT_DATE,
    observed_at TIMESTAMPTZ,
    recorded_at TIMESTAMPTZ DEFAULT NOW(),
    CONSTRAINT player_daily_snapshots_context_date_key UNIQUE(player_id, championship_id, competition_id, season, snapshot_date)
);


CREATE TABLE IF NOT EXISTS auction_observations (
  auction_id TEXT NOT NULL, championship_id TEXT NOT NULL,
  player_id TEXT NOT NULL, winner_id TEXT, winning_amount NUMERIC,
  settled_at TIMESTAMPTZ, observed_at TIMESTAMPTZ NOT NULL,
  outcome TEXT NOT NULL CHECK (outcome IN ('sold','unsold','open','unknown')),
  visibility_complete BOOLEAN NOT NULL DEFAULT FALSE,
  eligible_manager_ids JSONB, reference_value NUMERIC, reference_at TIMESTAMPTZ,
  listing_id TEXT, expires_at TIMESTAMPTZ,
  PRIMARY KEY (championship_id, auction_id)
);
CREATE TABLE IF NOT EXISTS bid_observations (
  championship_id TEXT NOT NULL, auction_id TEXT NOT NULL, player_id TEXT NOT NULL,
  bidder_id TEXT NOT NULL, bidder_name TEXT, amount NUMERIC NOT NULL CHECK(amount>0),
  is_winner BOOLEAN NOT NULL, source_bid_id TEXT,
  settled_at TIMESTAMPTZ, observed_at TIMESTAMPTZ NOT NULL,
  PRIMARY KEY(championship_id, auction_id, bidder_id)
);
CREATE TABLE IF NOT EXISTS market_observations (
  championship_id TEXT NOT NULL, player_id TEXT NOT NULL, listing_id TEXT NOT NULL,
  observed_at TIMESTAMPTZ NOT NULL, expires_at TIMESTAMPTZ, value NUMERIC,
  asking_price NUMERIC, bidder_count INTEGER, payload JSONB,
  PRIMARY KEY(championship_id, listing_id, observed_at)
);
CREATE TABLE IF NOT EXISTS player_match_observations (
  player_id TEXT NOT NULL, championship_id TEXT NOT NULL, season TEXT NOT NULL,
  scoring_version TEXT NOT NULL, round NUMERIC NOT NULL, points NUMERIC,
  score_status TEXT NOT NULL, is_home BOOLEAN, minutes_raw NUMERIC, start_raw BOOLEAN,
  participation BOOLEAN, observed_at TIMESTAMPTZ NOT NULL,
  competition_id TEXT NOT NULL DEFAULT 'unknown',
  source_round_key TEXT NOT NULL DEFAULT '', round_id TEXT, match_id TEXT,
  PRIMARY KEY(player_id,championship_id,competition_id,season,scoring_version,round,source_round_key,observed_at)
);
CREATE TABLE IF NOT EXISTS league_rule_snapshots (
  championship_id TEXT NOT NULL, scoring_version TEXT NOT NULL,
  season TEXT NOT NULL, observed_at TIMESTAMPTZ NOT NULL, configuration JSONB NOT NULL,
  competition_id TEXT NOT NULL DEFAULT 'unknown',
  PRIMARY KEY(championship_id,competition_id,season,scoring_version,observed_at)
);

ALTER TABLE player_match_observations ADD COLUMN IF NOT EXISTS source_round_number NUMERIC;
ALTER TABLE player_match_observations ADD COLUMN IF NOT EXISTS occurred_at TIMESTAMPTZ;
ALTER TABLE player_match_observations ADD COLUMN IF NOT EXISTS round_start_at TIMESTAMPTZ;

CREATE OR REPLACE FUNCTION public.scope_user_team_history()
RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY INVOKER
SET search_path = public, pg_temp
AS $$
DECLARE owner_championship TEXT;
BEGIN
  SELECT championship_id INTO owner_championship
    FROM public.user_teams WHERE id=NEW.user_team_id;
  IF owner_championship IS NULL THEN
    RAISE EXCEPTION 'History requires a team with a known championship' USING ERRCODE='23514';
  END IF;
  IF NEW.championship_id IS NULL THEN
    NEW.championship_id := owner_championship;
  ELSIF NEW.championship_id IS DISTINCT FROM owner_championship THEN
    RAISE EXCEPTION 'History championship does not match team ownership' USING ERRCODE='23514';
  END IF;
  RETURN NEW;
END;
$$;
REVOKE ALL ON FUNCTION public.scope_user_team_history() FROM PUBLIC, anon, authenticated;
GRANT EXECUTE ON FUNCTION public.scope_user_team_history() TO service_role;
DROP TRIGGER IF EXISTS scope_user_team_history_before_write ON public.user_team_history;
CREATE TRIGGER scope_user_team_history_before_write
BEFORE INSERT OR UPDATE ON public.user_team_history
FOR EACH ROW EXECUTE FUNCTION public.scope_user_team_history();


CREATE OR REPLACE FUNCTION public.reconcile_legacy_market_transaction()
RETURNS TRIGGER
LANGUAGE plpgsql
SECURITY INVOKER
SET search_path = public, pg_temp
AS $$
DECLARE
  candidate_ids BIGINT[];
  existing_provenance TEXT;
  existing_clause BOOLEAN;
BEGIN
  -- Unidentified observations cannot reconcile historical events.
  IF NEW.source_event_id IS NULL OR NEW.source_event_id = '' OR NEW.championship_id IS NULL THEN
    RETURN NEW;
  END IF;

  -- Normal ON CONFLICT ingestion must keep its existing event identity. Keep
  -- provenance annotations from prior adoption/ambiguity on subsequent syncs.
  SELECT provenance, is_clause INTO existing_provenance, existing_clause
    FROM public.market_transactions
    WHERE championship_id = NEW.championship_id AND source_event_id = NEW.source_event_id;
  IF FOUND THEN
    -- A pressroom replay carries no new method evidence. Retain a known method.
    NEW.is_clause := COALESCE(NEW.is_clause, existing_clause);
    IF existing_provenance LIKE '%:legacy_%' THEN
      NEW.provenance := existing_provenance;
    END IF;
    RETURN NEW;
  END IF;

  SELECT array_agg(candidate.id) INTO candidate_ids
    FROM (
      SELECT id FROM public.market_transactions
      WHERE source_event_id IS NULL AND provenance = 'legacy'
        AND championship_id IS NOT DISTINCT FROM NEW.championship_id
        AND player_id IS NOT DISTINCT FROM NEW.player_id
        AND buyer_team_id IS NOT DISTINCT FROM NEW.buyer_team_id
        AND seller_team_id IS NOT DISTINCT FROM NEW.seller_team_id
        AND price IS NOT DISTINCT FROM NEW.price
        AND (NEW.is_clause IS NULL OR is_clause IS NULL OR is_clause = NEW.is_clause)
        AND transaction_date IS NOT DISTINCT FROM NEW.transaction_date
      FOR UPDATE
    ) AS candidate;

  IF cardinality(candidate_ids) = 1 THEN
    -- Preserve the historical row ID and all financial values. A concurrent
    -- collector may already have adopted the row; the NULL predicate prevents
    -- reassignment to a different source event after waiting for its row lock.
    UPDATE public.market_transactions
      SET source_event_id = NEW.source_event_id,
          is_clause = COALESCE(NEW.is_clause, is_clause),
          provenance = COALESCE(NEW.provenance, 'futmondo_pressroom') || ':legacy_adopted'
      WHERE id = candidate_ids[1] AND source_event_id IS NULL AND provenance = 'legacy';
    IF FOUND THEN
      RETURN NULL; -- Already persisted by UPDATE: suppress the duplicate INSERT.
    END IF;
    NEW.provenance := COALESCE(NEW.provenance, 'futmondo_pressroom') || ':legacy_changed';
  ELSIF cardinality(candidate_ids) > 1 THEN
    -- Multiple exact candidates remain untouched for review. The new event is
    -- retained independently with explicit provenance, not guessed or deleted.
    NEW.provenance := COALESCE(NEW.provenance, 'futmondo_pressroom') || ':legacy_ambiguous';
  END IF;
  RETURN NEW;
END;
$$;

REVOKE ALL ON FUNCTION public.reconcile_legacy_market_transaction() FROM PUBLIC, anon, authenticated;
GRANT EXECUTE ON FUNCTION public.reconcile_legacy_market_transaction() TO service_role;
DROP TRIGGER IF EXISTS reconcile_legacy_market_transaction_before_insert ON public.market_transactions;
CREATE TRIGGER reconcile_legacy_market_transaction_before_insert
BEFORE INSERT ON public.market_transactions
FOR EACH ROW EXECUTE FUNCTION public.reconcile_legacy_market_transaction();


CREATE TABLE IF NOT EXISTS observation_revisions (
  kind TEXT NOT NULL, championship_id TEXT NOT NULL, event_key TEXT NOT NULL,
  observed_at TIMESTAMPTZ NOT NULL, payload JSONB NOT NULL,
  PRIMARY KEY(kind,championship_id,event_key,observed_at)
);
ALTER TABLE auction_observations ADD COLUMN IF NOT EXISTS first_observed_at TIMESTAMPTZ;
ALTER TABLE auction_observations ADD COLUMN IF NOT EXISTS last_seen_at TIMESTAMPTZ;
ALTER TABLE bid_observations ADD COLUMN IF NOT EXISTS first_observed_at TIMESTAMPTZ;
ALTER TABLE bid_observations ADD COLUMN IF NOT EXISTS last_seen_at TIMESTAMPTZ;
-- Existing collection timestamps cannot reconstruct earlier knowledge.
ALTER TABLE auction_observations ADD COLUMN IF NOT EXISTS legacy_timing BOOLEAN NOT NULL DEFAULT TRUE;
ALTER TABLE bid_observations ADD COLUMN IF NOT EXISTS legacy_timing BOOLEAN NOT NULL DEFAULT TRUE;
ALTER TABLE auction_observations ALTER COLUMN legacy_timing SET DEFAULT FALSE;
ALTER TABLE bid_observations ALTER COLUMN legacy_timing SET DEFAULT FALSE;

CREATE OR REPLACE FUNCTION preserve_observation_revision() RETURNS TRIGGER
LANGUAGE plpgsql SET search_path=public AS $$
DECLARE event TEXT; previous JSONB; incoming JSONB;
BEGIN
  NEW.first_observed_at := COALESCE(NEW.first_observed_at,NEW.observed_at);
  NEW.last_seen_at := NEW.observed_at;
  IF TG_OP='UPDATE' THEN
    IF OLD.legacy_timing AND NEW.observed_at>OLD.observed_at THEN
      event := OLD.auction_id;
      IF TG_TABLE_NAME='bid_observations' THEN event := event || ':' || (to_jsonb(OLD)->>'bidder_id'); END IF;
      INSERT INTO observation_revisions VALUES(TG_TABLE_NAME,OLD.championship_id,event,OLD.observed_at,to_jsonb(OLD))
        ON CONFLICT DO NOTHING;
      -- A fresh API observation proves knowledge now, not at a guessed legacy date.
      NEW.first_observed_at := NEW.observed_at;
      NEW.legacy_timing := FALSE;
      RETURN NEW;
    END IF;
    NEW.first_observed_at := COALESCE(OLD.first_observed_at,OLD.observed_at);
    NEW.last_seen_at := GREATEST(COALESCE(OLD.last_seen_at,OLD.observed_at),NEW.observed_at);
    previous := to_jsonb(OLD) - ARRAY['observed_at','first_observed_at','last_seen_at','legacy_timing'];
    incoming := to_jsonb(NEW) - ARRAY['observed_at','first_observed_at','last_seen_at','legacy_timing'];
    IF incoming=previous THEN
      NEW.observed_at := OLD.observed_at;
      NEW.legacy_timing := OLD.legacy_timing;
    ELSE
      IF NEW.observed_at <= OLD.observed_at THEN RETURN OLD; END IF;
      event := OLD.auction_id;
      IF TG_TABLE_NAME='bid_observations' THEN event := event || ':' || (to_jsonb(OLD)->>'bidder_id'); END IF;
      INSERT INTO observation_revisions VALUES(TG_TABLE_NAME,OLD.championship_id,event,OLD.observed_at,to_jsonb(OLD))
        ON CONFLICT DO NOTHING;
    END IF;
  END IF;
  RETURN NEW;
END $$;
DROP TRIGGER IF EXISTS preserve_auction_revision ON auction_observations;
CREATE TRIGGER preserve_auction_revision BEFORE INSERT OR UPDATE ON auction_observations
  FOR EACH ROW EXECUTE FUNCTION preserve_observation_revision();
DROP TRIGGER IF EXISTS preserve_bid_revision ON bid_observations;
CREATE TRIGGER preserve_bid_revision BEFORE INSERT OR UPDATE ON bid_observations
  FOR EACH ROW EXECUTE FUNCTION preserve_observation_revision();

CREATE OR REPLACE VIEW auction_observation_history WITH (security_invoker=true) AS
  SELECT * FROM auction_observations UNION ALL
  SELECT (jsonb_populate_record(NULL::auction_observations,payload)).*
    FROM observation_revisions WHERE kind='auction_observations';
CREATE OR REPLACE VIEW bid_observation_history WITH (security_invoker=true) AS
  SELECT * FROM bid_observations UNION ALL
  SELECT (jsonb_populate_record(NULL::bid_observations,payload)).*
    FROM observation_revisions WHERE kind='bid_observations';
REVOKE ALL ON auction_observation_history,bid_observation_history FROM anon,authenticated;
GRANT SELECT ON auction_observation_history,bid_observation_history TO service_role;


CREATE UNIQUE INDEX IF NOT EXISTS transactions_source_event ON market_transactions(championship_id,source_event_id);
CREATE UNIQUE INDEX IF NOT EXISTS player_history_source_time ON player_history(player_id,championship_id,competition_id,season,observed_at);
CREATE UNIQUE INDEX IF NOT EXISTS user_team_history_source_time ON user_team_history(user_team_id,championship_id,competition_id,season,observed_at);

CREATE INDEX IF NOT EXISTS player_history_context_page ON public.player_history(championship_id,player_id,recorded_at,id);
CREATE INDEX IF NOT EXISTS team_history_context_page ON public.user_team_history(championship_id,recorded_at,id);
CREATE INDEX IF NOT EXISTS player_round_context_revision ON public.player_match_observations(championship_id,player_id,season,scoring_version,round,observed_at DESC);
CREATE INDEX IF NOT EXISTS market_transactions_buyer ON public.market_transactions(buyer_team_id);
CREATE INDEX IF NOT EXISTS market_transactions_seller ON public.market_transactions(seller_team_id);
CREATE INDEX IF NOT EXISTS players_club ON public.players(real_club_id);
CREATE INDEX IF NOT EXISTS user_teams_championship ON public.user_teams(championship_id);

DO $$
DECLARE tbl TEXT; seq TEXT;
BEGIN
  FOREACH tbl IN ARRAY ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history','market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations','market_observations','player_match_observations','league_rule_snapshots','observation_revisions'] LOOP
    IF to_regclass(format('public.%I',tbl)) IS NOT NULL THEN
      EXECUTE format('ALTER TABLE public.%I ENABLE ROW LEVEL SECURITY',tbl);
      EXECUTE format('REVOKE ALL ON TABLE public.%I FROM PUBLIC, anon, authenticated',tbl);
      EXECUTE format('GRANT SELECT, INSERT, UPDATE, DELETE ON TABLE public.%I TO service_role',tbl);
      IF EXISTS(SELECT 1 FROM information_schema.columns WHERE table_schema='public' AND table_name=tbl AND column_name='id') THEN
        seq := pg_get_serial_sequence(format('public.%I',tbl),'id');
        IF seq IS NOT NULL THEN
          EXECUTE format('REVOKE ALL ON SEQUENCE %s FROM PUBLIC, anon, authenticated',seq);
          EXECUTE format('GRANT USAGE, SELECT ON SEQUENCE %s TO service_role',seq);
        END IF;
      END IF;
    END IF;
  END LOOP;
END $$;

COMMIT;

-- Latest observed score per player/round, preserving all source revisions.
-- Uses player_round_context_revision; no duplicate covering index is needed.
CREATE OR REPLACE VIEW public.player_round_points_latest
WITH (security_invoker = true) AS
SELECT DISTINCT ON (championship_id, competition_id, player_id, season, scoring_version, round, source_round_key)
  championship_id, player_id, season, scoring_version, round, points,
  score_status, observed_at, occurred_at, round_start_at,
  competition_id, source_round_key, round_id, match_id, source_round_number
FROM public.player_match_observations
ORDER BY championship_id, competition_id, player_id, season, scoring_version, round, source_round_key, observed_at DESC;
REVOKE ALL ON public.player_round_points_latest FROM PUBLIC, anon, authenticated;
GRANT SELECT ON public.player_round_points_latest TO service_role;
COMMENT ON VIEW public.player_round_points_latest IS
  'Server-only current player/round observations. NULL points remain unknown; source revisions are retained.';
NOTIFY pgrst, 'reload schema';

-- Successful active-session acquisitions are recorded only after score writes.
-- Immutable check timestamps prevent older concurrent responses replacing newer checks.
CREATE TABLE IF NOT EXISTS public.player_round_history_checks (
 championship_id text NOT NULL,
 player_id text NOT NULL,
 season text NOT NULL,
 scoring_version text NOT NULL,
 checked_at timestamptz NOT NULL,
 result_status text NOT NULL CHECK (result_status IN ('scores','empty')),
 point_count integer NOT NULL CHECK (point_count BETWEEN 0 AND 500),
 competition_id text NOT NULL DEFAULT 'unknown',
 PRIMARY KEY (championship_id, competition_id, player_id, season, scoring_version, checked_at),
 CHECK ((result_status = 'empty' AND point_count = 0) OR (result_status = 'scores' AND point_count > 0))
);
ALTER TABLE public.player_round_history_checks ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.player_round_history_checks FROM PUBLIC, anon, authenticated;
GRANT SELECT, INSERT, UPDATE ON public.player_round_history_checks TO service_role;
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
REVOKE ALL ON public.player_round_dataset FROM PUBLIC, anon, authenticated;
GRANT SELECT ON public.player_round_dataset TO service_role;
COMMENT ON TABLE public.player_round_history_checks IS
 'Successful source checks, including empty histories; written after all scores are acknowledged.';
COMMENT ON VIEW public.player_round_dataset IS
 'Server-only league batch containing latest score revisions and successful source check metadata.';
NOTIFY pgrst, 'reload schema';

-- Immutable, account-scoped evidence; corrections preserve earlier observations.
CREATE TABLE IF NOT EXISTS public.league_cash_defaults (
 championship_id text PRIMARY KEY CHECK (length(btrim(championship_id)) > 0),
 amount numeric NOT NULL CHECK (amount >= 0 AND amount < 'Infinity'::numeric),
 source text NOT NULL CHECK (length(btrim(source)) > 0),
 observed_at timestamptz NOT NULL DEFAULT now() CHECK (isfinite(observed_at))
);
CREATE TABLE IF NOT EXISTS public.rival_finance_evidence (
 account_id text NOT NULL CHECK (length(btrim(account_id)) > 0),
 championship_id text NOT NULL CHECK (length(btrim(championship_id)) > 0),
 competition_id text NOT NULL DEFAULT 'unknown',
 season text NOT NULL CHECK (length(btrim(season)) > 0),
 evidence_type text NOT NULL CHECK (evidence_type IN ('awards','rules','movements','team','coverage','eligibility','notifications')),
 source_id text NOT NULL CHECK (length(btrim(source_id)) > 0),
 observed_at timestamptz NOT NULL CHECK (isfinite(observed_at)),
 payload jsonb NOT NULL CHECK (jsonb_typeof(payload) = 'object' AND octet_length(payload::text) <= 1048576),
 PRIMARY KEY (account_id, championship_id, competition_id, season, evidence_type, source_id, observed_at)
);
CREATE OR REPLACE VIEW public.rival_finance_evidence_latest WITH (security_invoker = true) AS
 SELECT DISTINCT ON (account_id, championship_id, competition_id, season, evidence_type, source_id)
 account_id, championship_id, season, evidence_type, source_id, observed_at, payload, competition_id
 FROM public.rival_finance_evidence
 ORDER BY account_id, championship_id, competition_id, season, evidence_type, source_id, observed_at DESC;
ALTER TABLE public.league_cash_defaults ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.rival_finance_evidence ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.league_cash_defaults, public.rival_finance_evidence, public.rival_finance_evidence_latest FROM PUBLIC, anon, authenticated, service_role;
GRANT SELECT, INSERT, UPDATE ON public.league_cash_defaults, public.rival_finance_evidence TO service_role;
GRANT SELECT ON public.rival_finance_evidence_latest TO service_role;
INSERT INTO public.league_cash_defaults(championship_id, amount, source)
 VALUES ('5b55f9d767214483120b87cf', 300000000, 'user_confirmed') ON CONFLICT (championship_id) DO NOTHING;
COMMENT ON TABLE public.rival_finance_evidence IS 'Server-only account/league/season-scoped observed accounting revisions. Award payloads replace the whole source selection; notifications are not payments.';
NOTIFY pgrst, 'reload schema';
-- Browser credentials are opaque. Only encrypted Futmondo tokens are retained.
CREATE TABLE IF NOT EXISTS public.remembered_logins (
 browser_hash text PRIMARY KEY CHECK (browser_hash ~ '^[a-f0-9]{64}$'),
 encrypted_payload text NOT NULL CHECK (length(encrypted_payload) BETWEEN 56 AND 16384),
 created_at timestamptz NOT NULL DEFAULT now() CHECK (isfinite(created_at)),
 expires_at timestamptz NOT NULL CHECK (isfinite(expires_at)),
 revoked_at timestamptz CHECK (revoked_at IS NULL OR isfinite(revoked_at)),
 CHECK (expires_at > created_at AND expires_at <= created_at + interval '7 days')
);
CREATE INDEX IF NOT EXISTS remembered_logins_expiry_idx ON public.remembered_logins (expires_at);
ALTER TABLE public.remembered_logins ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.remembered_logins FROM PUBLIC, anon, authenticated, service_role;
GRANT SELECT, INSERT, UPDATE, DELETE ON public.remembered_logins TO service_role;
COMMENT ON TABLE public.remembered_logins IS 'Server-only seven-day remembered login credentials: SHA-256 browser secret hash and authenticated encrypted login envelope. No passwords or plaintext tokens. No public RLS policies.';
NOTIFY pgrst, 'reload schema';

-- Atomic, server-only baselines for complete source history reads.
-- A missing row is a cache miss; this table never replaces factual ledgers.
BEGIN;
CREATE TABLE IF NOT EXISTS public.complete_history_baselines (
 account_id text NOT NULL CHECK (length(account_id) BETWEEN 1 AND 256),
 championship_id text NOT NULL CHECK (length(championship_id) BETWEEN 1 AND 256),
 competition_id text NOT NULL DEFAULT 'unknown',
 season text NOT NULL CHECK (length(season) BETWEEN 1 AND 256),
 scoring_version text NOT NULL CHECK (length(scoring_version) BETWEEN 1 AND 256),
 resource text NOT NULL,
 encoding text NOT NULL CHECK (encoding = 'json-gzip-base64-v1'),
 payload text NOT NULL CHECK (octet_length(payload) BETWEEN 1 AND 921600),
 payload_sha256 text NOT NULL CHECK (payload_sha256 ~ '^[0-9a-f]{64}$'),
 json_bytes integer NOT NULL CHECK (json_bytes BETWEEN 1 AND 16777216),
 snapshot_hash text NOT NULL CHECK (snapshot_hash ~ '^[0-9a-f]{64}$'),
 observed_at timestamptz NOT NULL,
 recorded_at timestamptz NOT NULL DEFAULT now(),
 PRIMARY KEY (account_id,championship_id,competition_id,season,scoring_version,resource),
 CHECK (resource = 'pressroom_' || championship_id OR
        resource = 'pressroom_locker_payments_' || championship_id)
);
ALTER TABLE public.complete_history_baselines ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.complete_history_baselines FROM PUBLIC, anon, authenticated;
GRANT SELECT, INSERT, UPDATE, DELETE ON public.complete_history_baselines TO service_role;

-- Concurrent sessions must not replace newer complete history with older data.
CREATE OR REPLACE FUNCTION public.keep_newest_complete_history_baseline()
RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
BEGIN
 IF NEW.observed_at < OLD.observed_at THEN RETURN OLD; END IF;
 NEW.recorded_at := clock_timestamp();
 RETURN NEW;
END;
$$;
REVOKE ALL ON FUNCTION public.keep_newest_complete_history_baseline() FROM PUBLIC, anon, authenticated;
GRANT EXECUTE ON FUNCTION public.keep_newest_complete_history_baseline() TO service_role;
DROP TRIGGER IF EXISTS keep_newest_complete_history_baseline ON public.complete_history_baselines;
CREATE TRIGGER keep_newest_complete_history_baseline
BEFORE UPDATE ON public.complete_history_baselines
FOR EACH ROW EXECUTE FUNCTION public.keep_newest_complete_history_baseline();
COMMENT ON TABLE public.complete_history_baselines IS
 'Bounded normalized source snapshots and completion metadata, atomically replaced after active-session reads. No authentication material.';
NOTIFY pgrst, 'reload schema';
COMMIT;
BEGIN;
CREATE TABLE IF NOT EXISTS public.user_page_preferences (
 user_id text PRIMARY KEY CHECK (length(user_id) BETWEEN 1 AND 256 AND user_id ~ '^[A-Za-z0-9_-]+$'),
 page text NOT NULL CHECK (page IN ('notifications','today','yourteam','lineup','players_in_championship','rivals','plots','classification','round_mvps','admin')),
 visited_at timestamptz NOT NULL,
 recorded_at timestamptz NOT NULL DEFAULT clock_timestamp()
);
ALTER TABLE public.user_page_preferences ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.user_page_preferences FROM PUBLIC, anon, authenticated, service_role;
GRANT SELECT, INSERT, UPDATE ON public.user_page_preferences TO service_role;
CREATE OR REPLACE FUNCTION public.keep_latest_user_page()
RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
BEGIN
 IF NEW.visited_at < OLD.visited_at THEN RETURN OLD; END IF;
 NEW.recorded_at := clock_timestamp();
 RETURN NEW;
END;
$$;
REVOKE ALL ON FUNCTION public.keep_latest_user_page() FROM PUBLIC, anon, authenticated;
GRANT EXECUTE ON FUNCTION public.keep_latest_user_page() TO service_role;
DROP TRIGGER IF EXISTS keep_latest_user_page ON public.user_page_preferences;
CREATE TRIGGER keep_latest_user_page BEFORE UPDATE ON public.user_page_preferences
FOR EACH ROW EXECUTE FUNCTION public.keep_latest_user_page();
COMMENT ON TABLE public.user_page_preferences IS 'Server-only last visited application page per Futmondo account. No credentials. Login is excluded; authorization is checked before restoring Admin.';
NOTIFY pgrst, 'reload schema';
COMMIT;

-- Server-only admission policy. Application admins are verified on the R server.
CREATE TABLE IF NOT EXISTS public.application_access (
  id TEXT PRIMARY KEY DEFAULT 'main' CHECK (id = 'main'),
  admin_only BOOLEAN NOT NULL DEFAULT TRUE,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
ALTER TABLE public.application_access ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.application_access FROM PUBLIC, anon, authenticated, service_role;
GRANT SELECT, INSERT, UPDATE ON public.application_access TO service_role;
INSERT INTO public.application_access (id, admin_only) VALUES ('main', TRUE) ON CONFLICT (id) DO NOTHING;
COMMENT ON TABLE public.application_access IS 'Server-only application access switch. Default blocks non-admins. No browser policies; app server verifies administrator identity before writes. Excluded from factual-data reset.';

BEGIN;
CREATE TABLE IF NOT EXISTS public.team_lineup_snapshots (
 account_id text NOT NULL CHECK (length(account_id) BETWEEN 1 AND 256),
 championship_id text NOT NULL CHECK (length(championship_id) BETWEEN 1 AND 256),
 competition_id text NOT NULL DEFAULT 'unknown',
 user_team_id text NOT NULL CHECK (length(user_team_id) BETWEEN 1 AND 256),
 target_round text NOT NULL CHECK (length(target_round) <= 256),
 season text NOT NULL,
 scoring_version text NOT NULL,
 payload jsonb NOT NULL CHECK (jsonb_typeof(payload) = 'object' AND octet_length(payload::text) <= 524288),
 observed_at timestamptz NOT NULL,
 expires_at timestamptz NOT NULL CHECK (expires_at >= observed_at),
 complete boolean NOT NULL CHECK (complete),
 PRIMARY KEY (account_id, championship_id, competition_id, user_team_id, target_round, season, scoring_version)
);
ALTER TABLE public.team_lineup_snapshots ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.team_lineup_snapshots FROM PUBLIC, anon, authenticated, service_role;
GRANT SELECT, INSERT, UPDATE, DELETE ON public.team_lineup_snapshots TO service_role;
CREATE OR REPLACE FUNCTION public.keep_latest_team_lineup_snapshot()
RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
BEGIN
 IF NEW.observed_at < OLD.observed_at THEN RETURN OLD; END IF;
 RETURN NEW;
END;
$$;
REVOKE ALL ON FUNCTION public.keep_latest_team_lineup_snapshot() FROM PUBLIC, anon, authenticated;
GRANT EXECUTE ON FUNCTION public.keep_latest_team_lineup_snapshot() TO service_role;
DROP TRIGGER IF EXISTS keep_latest_team_lineup_snapshot ON public.team_lineup_snapshots;
CREATE TRIGGER keep_latest_team_lineup_snapshot BEFORE UPDATE ON public.team_lineup_snapshots
 FOR EACH ROW EXECUTE FUNCTION public.keep_latest_team_lineup_snapshot();
COMMENT ON TABLE public.team_lineup_snapshots IS 'Server-only normalized editable lineup, roster eligibility and formation entitlement snapshots. Exact account/team/round scope; no credentials. Incomplete acquisitions are never saved.';

NOTIFY pgrst, 'reload schema';
COMMIT;

-- Shared competition contracts for a fresh installation.
BEGIN;

-- Normalized, account-scoped source context. This is metadata, not permission
-- to access a championship: the R server verifies current account membership.
CREATE TABLE IF NOT EXISTS public.league_context_observations (
 account_id text NOT NULL CHECK (length(account_id) BETWEEN 1 AND 256),
 championship_id text NOT NULL CHECK (length(championship_id) BETWEEN 1 AND 256),
 competition_id text NOT NULL CHECK (length(competition_id) BETWEEN 1 AND 256),
 season text NOT NULL CHECK (length(season) BETWEEN 1 AND 256),
 scoring_version text NOT NULL CHECK (length(scoring_version) BETWEEN 1 AND 256),
 observed_at timestamptz NOT NULL CHECK (isfinite(observed_at)),
 expires_at timestamptz NOT NULL CHECK (isfinite(expires_at) AND expires_at >= observed_at),
 complete boolean NOT NULL,
 payload jsonb NOT NULL CHECK (jsonb_typeof(payload) = 'object' AND octet_length(payload::text) <= 1048576),
 PRIMARY KEY (account_id, championship_id, competition_id, season, scoring_version, observed_at)
);
CREATE INDEX IF NOT EXISTS league_context_latest
 ON public.league_context_observations(account_id, championship_id, observed_at DESC);

-- Source player IDs are opaque records, not permanent people. Multiple real
-- competitions may observe the same source player simultaneously. Source
-- effective dates are optional; first observation is never a transfer date.
CREATE TABLE IF NOT EXISTS public.player_membership_observations (
 player_id text NOT NULL CHECK (length(player_id) BETWEEN 1 AND 256),
 competition_id text NOT NULL CHECK (length(competition_id) BETWEEN 1 AND 256),
 season text NOT NULL CHECK (length(season) BETWEEN 1 AND 256),
 real_club_id text CHECK (real_club_id IS NULL OR length(real_club_id) BETWEEN 1 AND 256),
 observed_at timestamptz NOT NULL CHECK (isfinite(observed_at)),
 effective_at timestamptz CHECK (effective_at IS NULL OR isfinite(effective_at)),
 source text NOT NULL CHECK (length(source) BETWEEN 1 AND 128),
 UNIQUE NULLS NOT DISTINCT (player_id, competition_id, season, observed_at, real_club_id)
);
CREATE INDEX IF NOT EXISTS player_membership_context_time
 ON public.player_membership_observations(competition_id, season, player_id, observed_at DESC);

DO $$ DECLARE tbl text;
BEGIN
 FOREACH tbl IN ARRAY ARRAY['league_context_observations','player_membership_observations'] LOOP
  EXECUTE format('ALTER TABLE public.%I ENABLE ROW LEVEL SECURITY',tbl);
  EXECUTE format('REVOKE ALL ON public.%I FROM PUBLIC, anon, authenticated, service_role',tbl);
  EXECUTE format('GRANT SELECT, INSERT ON public.%I TO service_role',tbl);
 END LOOP;
END $$;
COMMENT ON TABLE public.league_context_observations IS
 'Immutable normalized context/configuration evidence. No authentication material. Cached metadata never authorizes league membership.';
COMMENT ON TABLE public.player_membership_observations IS
 'Append-only source player/competition/season club observations. No inferred person aliases, transfer dates, or retirement from catalog disappearance.';

CREATE INDEX IF NOT EXISTS player_round_league_context_revision
 ON public.player_match_observations(championship_id,competition_id,season,scoring_version,player_id,round,source_round_key,observed_at DESC);
CREATE INDEX IF NOT EXISTS player_round_checks_league_context
 ON public.player_round_history_checks(championship_id,competition_id,season,scoring_version,player_id,checked_at DESC);
CREATE INDEX IF NOT EXISTS player_history_full_context_page
 ON public.player_history(championship_id,competition_id,season,player_id,recorded_at,id);
CREATE INDEX IF NOT EXISTS team_history_full_context_page
 ON public.user_team_history(championship_id,competition_id,season,recorded_at,id);

-- Validate only incoming writes. Existing rows are neither deleted nor
-- relabeled; any legacy inconsistency remains available for reconciliation.
CREATE OR REPLACE FUNCTION public.guard_team_linked_league()
RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
DECLARE ids text[]; tid text; owner_championship text;
BEGIN
 IF NEW.championship_id IS NULL OR btrim(NEW.championship_id) = '' THEN
  RAISE EXCEPTION 'Team-linked observations require a championship' USING ERRCODE='23514';
 END IF;
 IF TG_TABLE_NAME = 'market_transactions' THEN
  -- The Futmondo System/Market has no team ID. Empty IDs have this same meaning.
  NEW.buyer_team_id := NULLIF(btrim(NEW.buyer_team_id),'');
  NEW.seller_team_id := NULLIF(btrim(NEW.seller_team_id),'');
  ids := ARRAY[NEW.buyer_team_id,NEW.seller_team_id];
 ELSIF TG_TABLE_NAME = 'player_daily_snapshots' THEN
  NEW.owner_team_id := NULLIF(btrim(NEW.owner_team_id),'');
  ids := ARRAY[NEW.owner_team_id];
 ELSE
  RAISE EXCEPTION 'Unsupported league ownership guard' USING ERRCODE='23514';
 END IF;
 FOREACH tid IN ARRAY ids LOOP
  IF tid IS NULL THEN CONTINUE; END IF;
  SELECT championship_id INTO owner_championship FROM public.user_teams WHERE id=tid;
  IF owner_championship IS NULL OR owner_championship IS DISTINCT FROM NEW.championship_id THEN
   RAISE EXCEPTION 'Counterparty does not belong to observation championship' USING ERRCODE='23514';
  END IF;
 END LOOP;
 RETURN NEW;
END;
$$;
REVOKE ALL ON FUNCTION public.guard_team_linked_league() FROM PUBLIC, anon, authenticated;
GRANT EXECUTE ON FUNCTION public.guard_team_linked_league() TO service_role;
DROP TRIGGER IF EXISTS guard_market_transaction_league ON public.market_transactions;
CREATE TRIGGER guard_market_transaction_league BEFORE INSERT OR UPDATE ON public.market_transactions
 FOR EACH ROW EXECUTE FUNCTION public.guard_team_linked_league();
DROP TRIGGER IF EXISTS guard_daily_snapshot_league ON public.player_daily_snapshots;
CREATE TRIGGER guard_daily_snapshot_league BEFORE INSERT OR UPDATE ON public.player_daily_snapshots
 FOR EACH ROW EXECUTE FUNCTION public.guard_team_linked_league();

CREATE OR REPLACE FUNCTION public.keep_user_team_league_identity()
RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
BEGIN
 IF OLD.championship_id IS NOT NULL AND NEW.championship_id IS DISTINCT FROM OLD.championship_id THEN
  RAISE EXCEPTION 'An existing source team cannot change championship ownership' USING ERRCODE='23514';
 END IF;
 RETURN NEW;
END;
$$;
REVOKE ALL ON FUNCTION public.keep_user_team_league_identity() FROM PUBLIC, anon, authenticated;
GRANT EXECUTE ON FUNCTION public.keep_user_team_league_identity() TO service_role;
DROP TRIGGER IF EXISTS keep_user_team_league_identity ON public.user_teams;
CREATE TRIGGER keep_user_team_league_identity BEFORE UPDATE ON public.user_teams
 FOR EACH ROW EXECUTE FUNCTION public.keep_user_team_league_identity();

NOTIFY pgrst, 'reload schema';
COMMIT;


-- Durable, server-only background acquisition. Additive; no existing facts are rewritten.
BEGIN;
CREATE TABLE IF NOT EXISTS public.worker_accounts (
 account_id text PRIMARY KEY, enabled boolean NOT NULL DEFAULT false,
 generation bigint NOT NULL DEFAULT 1, encrypted_token text,credential_id text,
 timezone text NOT NULL DEFAULT 'UTC', quiet_start integer NOT NULL DEFAULT 0 CHECK(quiet_start BETWEEN 0 AND 23),
 quiet_end integer NOT NULL DEFAULT 7 CHECK(quiet_end BETWEEN 0 AND 23), excluded_leagues jsonb NOT NULL DEFAULT '[]',
 verified_leagues jsonb NOT NULL DEFAULT '{}',last_dispatched timestamptz,rate_limited_until timestamptz,
 auth_status text NOT NULL DEFAULT 'active' CHECK(auth_status IN ('active','reauthorize','configuration')),
 updated_at timestamptz NOT NULL DEFAULT now(), CHECK(NOT enabled OR (encrypted_token IS NOT NULL AND credential_id IS NOT NULL)),
 CHECK(jsonb_typeof(excluded_leagues)='array'), CHECK(octet_length(encrypted_token)<=16384)
);
CREATE TABLE IF NOT EXISTS public.worker_jobs (
 account_id text NOT NULL REFERENCES public.worker_accounts(account_id), resource_key text NOT NULL CHECK(resource_key ~ '^[a-f0-9]{64}$'),
 descriptor jsonb NOT NULL, generation bigint NOT NULL, interval_seconds integer NOT NULL DEFAULT 60 CHECK(interval_seconds BETWEEN 15 AND 86400),
 base_priority integer NOT NULL DEFAULT 0 CHECK(base_priority BETWEEN 0 AND 4),
 requested_at timestamptz NOT NULL DEFAULT now(),started_at timestamptz,
 priority integer NOT NULL DEFAULT 0 CHECK(priority BETWEEN 0 AND 10), due_at timestamptz NOT NULL DEFAULT now(),
 owner text, lease_until timestamptz, run_id uuid NOT NULL DEFAULT gen_random_uuid(), attempts integer NOT NULL DEFAULT 0,
 last_error text, checked_at timestamptz,last_audit_at timestamptz, checkpoint jsonb NOT NULL DEFAULT '{}',
 PRIMARY KEY(account_id,resource_key), CHECK(octet_length(descriptor::text)<=262144),CHECK(octet_length(checkpoint::text)<=1048576)
);
CREATE INDEX IF NOT EXISTS worker_jobs_due ON public.worker_jobs(due_at,priority DESC) WHERE owner IS NULL;
CREATE TABLE IF NOT EXISTS public.worker_snapshots (
 account_id text NOT NULL REFERENCES public.worker_accounts(account_id), resource_key text NOT NULL,
 context jsonb NOT NULL, handler text NOT NULL, version uuid NOT NULL,
 observed_at timestamptz NOT NULL, checked_at timestamptz NOT NULL, valid_until timestamptz NOT NULL,
 completeness text NOT NULL CHECK(completeness IN ('complete','partial','unknown')), status text NOT NULL,
 json_bytes integer NOT NULL CHECK(json_bytes BETWEEN 1 AND 16777216), sha256 text NOT NULL CHECK(sha256 ~ '^[a-f0-9]{64}$'),
 parts integer NOT NULL CHECK(parts BETWEEN 1 AND 128), PRIMARY KEY(account_id,resource_key)
);
CREATE TABLE IF NOT EXISTS public.worker_chunks (
 account_id text NOT NULL,resource_key text NOT NULL,version uuid NOT NULL,part integer NOT NULL CHECK(part BETWEEN 0 AND 127),
 data text NOT NULL CHECK(octet_length(data)<=131072),created_at timestamptz NOT NULL DEFAULT now(),
 PRIMARY KEY(account_id,resource_key,version,part)
);
CREATE INDEX IF NOT EXISTS worker_chunks_created ON public.worker_chunks(created_at);
CREATE TABLE IF NOT EXISTS public.worker_health (
 id text PRIMARY KEY, heartbeat timestamptz NOT NULL DEFAULT now(), status text NOT NULL,
 requests bigint NOT NULL DEFAULT 0, jobs bigint NOT NULL DEFAULT 0
);
CREATE TABLE IF NOT EXISTS public.worker_leader (
 id integer PRIMARY KEY CHECK(id=1),owner text NOT NULL,lease_until timestamptz NOT NULL
);
ALTER TABLE public.worker_leader ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.worker_leader FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.worker_leader TO service_role;
CREATE OR REPLACE FUNCTION public.worker_elect(p_owner text) RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 INSERT INTO worker_leader(id,owner,lease_until) VALUES(1,p_owner,now()+interval '60 seconds')
 ON CONFLICT(id) DO UPDATE SET owner=excluded.owner,lease_until=excluded.lease_until
 WHERE worker_leader.owner=p_owner OR worker_leader.lease_until<now();
 RETURN FOUND;
END $$;
CREATE OR REPLACE FUNCTION public.worker_release(p_owner text) RETURNS void LANGUAGE sql SECURITY INVOKER SET search_path=public,pg_temp AS $$
 DELETE FROM worker_leader WHERE owner=p_owner;
$$;
REVOKE ALL ON FUNCTION public.worker_elect(text),public.worker_release(text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_elect(text),public.worker_release(text) TO service_role;

CREATE OR REPLACE FUNCTION public.worker_authorize(p_account text,p_enabled boolean,p_token text DEFAULT NULL,
 p_timezone text DEFAULT 'UTC',p_start integer DEFAULT 0,p_end integer DEFAULT 7,p_excluded jsonb DEFAULT '[]',p_credential text DEFAULT NULL)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE result worker_accounts;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM pg_timezone_names WHERE name=p_timezone) THEN RAISE EXCEPTION 'Invalid timezone'; END IF;
 INSERT INTO worker_accounts(account_id,enabled,encrypted_token,timezone,quiet_start,quiet_end,excluded_leagues,credential_id)
 VALUES(p_account,p_enabled,CASE WHEN p_enabled THEN p_token ELSE NULL END,p_timezone,p_start,p_end,p_excluded,CASE WHEN p_enabled THEN p_credential ELSE NULL END)
 ON CONFLICT(account_id) DO UPDATE SET enabled=excluded.enabled,encrypted_token=excluded.encrypted_token,credential_id=excluded.credential_id,
 generation=worker_accounts.generation+1,timezone=excluded.timezone,quiet_start=excluded.quiet_start,quiet_end=excluded.quiet_end,
 excluded_leagues=excluded.excluded_leagues,auth_status='active',updated_at=now() RETURNING * INTO result;
 IF p_enabled THEN
 UPDATE worker_jobs SET generation=result.generation,owner=NULL,lease_until=NULL,checkpoint='{}',run_id=gen_random_uuid(),attempts=0,last_error=NULL WHERE account_id=p_account;
 ELSE DELETE FROM worker_jobs WHERE account_id=p_account; END IF;
 RETURN to_jsonb(result)-'encrypted_token'-'last_dispatched'-'verified_leagues';
END $$;
CREATE OR REPLACE FUNCTION public.worker_enqueue(p_account text,p_descriptor jsonb,p_interval integer DEFAULT 60,p_priority integer DEFAULT 10)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;k text:=p_descriptor->>'resource_key';
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' THEN RETURN false; END IF;
 IF p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account OR (p_descriptor->>'handler') !~ '^(get_|read_|fm_worker_finances$)' THEN RAISE EXCEPTION 'Invalid descriptor'; END IF;
 IF a.excluded_leagues ? (p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF NOT EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k) AND
 (SELECT count(*) FROM worker_jobs WHERE account_id=p_account)>=10000 THEN RAISE EXCEPTION 'Worker job limit'; END IF;
 INSERT INTO worker_jobs(account_id,resource_key,descriptor,generation,interval_seconds,priority,base_priority)
 VALUES(p_account,k,p_descriptor,a.generation,p_interval,greatest(p_priority,CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END),CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET
 due_at=CASE WHEN worker_jobs.owner IS NULL AND excluded.priority>=5 THEN least(worker_jobs.due_at,now()) ELSE worker_jobs.due_at END,
 requested_at=CASE WHEN excluded.priority>=5 THEN now() ELSE worker_jobs.requested_at END,priority=greatest(worker_jobs.priority,excluded.priority),base_priority=greatest(worker_jobs.base_priority,excluded.base_priority),interval_seconds=least(worker_jobs.interval_seconds,excluded.interval_seconds);
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 SELECT q.* INTO j FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND (q.owner IS NULL OR q.lease_until<now()) AND (NOT p_foreground OR q.priority>=5)
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND (q.priority>=5 OR q.checked_at IS NULL OR q.checked_at +
 make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE q.interval_seconds END)<=now())
 ORDER BY q.priority DESC,a.last_dispatched NULLS FIRST,q.due_at,q.account_id,q.resource_key FOR UPDATE OF q SKIP LOCKED LIMIT 1;
 IF j.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
CREATE OR REPLACE FUNCTION public.worker_guard(p_account text,p_key text,p_owner text,p_generation bigint,p_checkpoint jsonb DEFAULT NULL)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 UPDATE worker_jobs j SET lease_until=now()+interval '60 seconds',checkpoint=coalesce(p_checkpoint,j.checkpoint)
 FROM worker_accounts a WHERE j.account_id=p_account AND j.resource_key=p_key AND j.owner=p_owner
 AND j.lease_until>now() AND a.account_id=j.account_id AND a.enabled AND a.auth_status='active'
 AND a.generation=p_generation AND j.generation=p_generation
 AND EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now());
 RETURN FOUND;
END $$;
CREATE OR REPLACE FUNCTION public.worker_publish(p_account text,p_key text,p_owner text,p_generation bigint,p_manifest jsonb)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;a worker_accounts;
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key FOR UPDATE;
 IF a.account_id IS NULL OR j.account_id IS NULL OR NOT a.enabled OR a.generation<>p_generation OR a.auth_status<>'active' OR j.owner IS NULL OR j.lease_until IS NULL OR j.owner IS DISTINCT FROM p_owner OR j.lease_until<=now() OR NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN false; END IF;
 IF (SELECT count(*) FROM worker_chunks WHERE account_id=p_account AND resource_key=p_key AND version=(p_manifest->>'version')::uuid)<>(p_manifest->>'parts')::integer THEN RAISE EXCEPTION 'Incomplete snapshot'; END IF;
 IF j.descriptor->>'handler'='get_active_championships' AND jsonb_typeof(p_manifest->'memberships')='object' THEN
 UPDATE worker_accounts SET verified_leagues=p_manifest->'memberships' WHERE account_id=p_account;
 DELETE FROM worker_jobs q WHERE q.account_id=p_account AND q.resource_key<>p_key AND coalesce(q.descriptor->'context'->>'championship_id','')<>'' AND
 (NOT (p_manifest->'memberships' ? (q.descriptor->'context'->>'championship_id')) OR EXISTS(
 SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) AS dim WHERE
 coalesce(q.descriptor->'context'->>dim,'unknown')<>'unknown' AND
 coalesce(p_manifest->'memberships'->(q.descriptor->'context'->>'championship_id')->>dim,'unknown')<>'unknown' AND
 q.descriptor->'context'->>dim IS DISTINCT FROM p_manifest->'memberships'->(q.descriptor->'context'->>'championship_id')->>dim)); END IF;
 IF p_manifest->'context' IS DISTINCT FROM j.descriptor->'context' THEN RAISE EXCEPTION 'Foreign context'; END IF;
 INSERT INTO worker_snapshots(account_id,resource_key,context,handler,version,observed_at,checked_at,valid_until,completeness,status,json_bytes,sha256,parts)
 VALUES(p_account,p_key,p_manifest->'context',j.descriptor->>'handler',(p_manifest->>'version')::uuid,
 (p_manifest->>'observed_at')::timestamptz,(p_manifest->>'checked_at')::timestamptz,CASE WHEN j.requested_at>j.started_at THEN least((p_manifest->>'valid_until')::timestamptz,now()-interval '1 second') ELSE (p_manifest->>'valid_until')::timestamptz END,
 p_manifest->>'completeness',p_manifest->>'status',(p_manifest->>'json_bytes')::integer,p_manifest->>'sha256',(p_manifest->>'parts')::integer)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET context=excluded.context,handler=excluded.handler,version=excluded.version,
 observed_at=excluded.observed_at,checked_at=excluded.checked_at,valid_until=excluded.valid_until,completeness=excluded.completeness,
 status=excluded.status,json_bytes=excluded.json_bytes,sha256=excluded.sha256,parts=excluded.parts
 WHERE worker_snapshots.checked_at<=excluded.checked_at;
 UPDATE worker_jobs SET owner=NULL,lease_until=NULL,checked_at=now(),due_at=CASE WHEN requested_at>started_at THEN now() ELSE now()+make_interval(secs=>interval_seconds) END,
 priority=CASE WHEN requested_at>started_at THEN 10 ELSE base_priority END,attempts=0,last_error=p_manifest->>'error',last_audit_at=CASE WHEN p_manifest->>'full_audit'='true' THEN now() ELSE last_audit_at END,checkpoint='{}',run_id=gen_random_uuid() WHERE account_id=p_account AND resource_key=p_key;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.worker_read(p_account text,p_versions jsonb DEFAULT '{}')
RETURNS jsonb LANGUAGE sql SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT jsonb_build_object(
 'account',(SELECT to_jsonb(a)-'encrypted_token'-'last_dispatched'-'verified_leagues' FROM worker_accounts a WHERE account_id=p_account),
 'health',(SELECT to_jsonb(h) FROM worker_health h WHERE status='running' ORDER BY heartbeat DESC LIMIT 1),
 'resources',coalesce((SELECT jsonb_agg(jsonb_build_object('key',s.resource_key,'manifest',to_jsonb(s),
 'chunks',(SELECT jsonb_agg(c.data ORDER BY c.part) FROM worker_chunks c WHERE c.account_id=s.account_id AND c.resource_key=s.resource_key AND c.version=s.version),
 'error',j.last_error)) FROM worker_snapshots s LEFT JOIN worker_jobs j USING(account_id,resource_key)
 WHERE s.account_id=p_account AND p_versions ? s.resource_key AND s.version::text IS DISTINCT FROM p_versions->>s.resource_key),'[]'),
 'jobs',coalesce((SELECT jsonb_agg(jsonb_build_object('key',resource_key,'error',last_error,'running',owner IS NOT NULL,'pending',owner IS NOT NULL OR due_at<=now()))
 FROM worker_jobs WHERE account_id=p_account AND p_versions ? resource_key),'[]'));
$$;
-- Server-only objects and invoker functions. No browser token grants access.
DO $$ DECLARE t text;f record; BEGIN
 FOREACH t IN ARRAY ARRAY['worker_accounts','worker_jobs','worker_snapshots','worker_chunks','worker_health'] LOOP
 EXECUTE format('ALTER TABLE public.%I ENABLE ROW LEVEL SECURITY',t);
 EXECUTE format('REVOKE ALL ON public.%I FROM PUBLIC,anon,authenticated',t);
 EXECUTE format('GRANT SELECT,INSERT,UPDATE,DELETE ON public.%I TO service_role',t);
 END LOOP;
 FOR f IN SELECT oid::regprocedure AS signature FROM pg_proc WHERE pronamespace='public'::regnamespace AND proname IN
 ('worker_authorize','worker_enqueue','worker_claim','worker_guard','worker_publish','worker_read') LOOP
 EXECUTE format('REVOKE ALL ON FUNCTION %s FROM PUBLIC,anon,authenticated',f.signature);
 EXECUTE format('GRANT EXECUTE ON FUNCTION %s TO service_role',f.signature);
 END LOOP;
END $$;

CREATE OR REPLACE FUNCTION public.worker_cleanup() RETURNS void LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 DELETE FROM worker_chunks c WHERE created_at<now()-interval '1 day' AND NOT EXISTS(
 SELECT 1 FROM worker_snapshots s WHERE s.account_id=c.account_id AND s.resource_key=c.resource_key AND s.version=c.version);
 DELETE FROM worker_health WHERE heartbeat<now()-interval '1 day';
END $$;
REVOKE ALL ON FUNCTION public.worker_cleanup() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_cleanup() TO service_role;
ALTER TABLE public.worker_accounts ADD COLUMN IF NOT EXISTS verified_leagues jsonb NOT NULL DEFAULT '{}';
ALTER TABLE public.worker_accounts ADD COLUMN IF NOT EXISTS last_dispatched timestamptz;
CREATE TABLE IF NOT EXISTS public.worker_checkpoints (
 account_id text NOT NULL,resource_key text NOT NULL,run_id uuid NOT NULL,request_key text NOT NULL,
 response jsonb NOT NULL CHECK(octet_length(response::text)<=4194304),bytes integer GENERATED ALWAYS AS (octet_length(response::text)) STORED,created_at timestamptz NOT NULL DEFAULT now(),
 PRIMARY KEY(account_id,resource_key,run_id,request_key),
 FOREIGN KEY(account_id,resource_key) REFERENCES public.worker_jobs(account_id,resource_key) ON DELETE CASCADE
);
ALTER TABLE public.worker_checkpoints ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.worker_checkpoints FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.worker_checkpoints TO service_role;
CREATE OR REPLACE FUNCTION public.worker_checkpoint(p_account text,p_key text,p_owner text,p_generation bigint,p_request text,p_response jsonb DEFAULT NULL)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;r jsonb;
BEGIN
 PERFORM 1 FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RAISE EXCEPTION 'Worker lease lost'; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key;
 IF p_response IS NULL THEN
 SELECT response INTO r FROM worker_checkpoints WHERE account_id=p_account AND resource_key=p_key AND run_id=j.run_id AND request_key=p_request;
 ELSE
 IF (SELECT coalesce(sum(bytes),0) FROM worker_checkpoints WHERE account_id=p_account)+octet_length(p_response::text)>16777216 THEN RETURN NULL; END IF;
 INSERT INTO worker_checkpoints(account_id,resource_key,run_id,request_key,response) VALUES(p_account,p_key,j.run_id,p_request,p_response)
 ON CONFLICT DO NOTHING;
 r:=p_response;
 END IF;
 RETURN r;
END $$;
REVOKE ALL ON FUNCTION public.worker_checkpoint(text,text,text,bigint,text,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_checkpoint(text,text,text,bigint,text,jsonb) TO service_role;
CREATE OR REPLACE FUNCTION public.worker_cleanup() RETURNS void LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 DELETE FROM worker_chunks c WHERE created_at<now()-interval '1 day' AND NOT EXISTS(
 SELECT 1 FROM worker_snapshots s WHERE s.account_id=c.account_id AND s.resource_key=c.resource_key AND s.version=c.version);
 DELETE FROM worker_checkpoints c WHERE created_at<now()-interval '1 day' OR NOT EXISTS(
 SELECT 1 FROM worker_jobs j WHERE j.account_id=c.account_id AND j.resource_key=c.resource_key AND j.run_id=c.run_id);
 DELETE FROM worker_health WHERE heartbeat<now()-interval '1 day';
END $$;
CREATE TABLE IF NOT EXISTS public.worker_fact_heads (
 table_name text NOT NULL,entity_id text NOT NULL,observed_at timestamptz NOT NULL,PRIMARY KEY(table_name,entity_id)
);
ALTER TABLE public.worker_fact_heads ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.worker_fact_heads FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE ON public.worker_fact_heads TO service_role;
CREATE OR REPLACE FUNCTION public.worker_write_fact(p_account text,p_key text,p_owner text,p_generation bigint,
 p_table text,p_payload jsonb,p_conflict text,p_ignore boolean,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;cols text;conflicts text;updates text;clause text;field text;head text;j worker_jobs;
BEGIN
 PERFORM 1 FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN false; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key;
 IF p_table<>ALL(ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history',
 'market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations',
 'market_observations','player_match_observations','league_rule_snapshots','player_round_history_checks',
 'rival_finance_evidence','complete_history_baselines','league_context_observations','player_membership_observations']) THEN RAISE EXCEPTION 'Invalid fact table'; END IF;
 -- Match PostgREST's default merge identity for mutable source catalogs.
 IF p_conflict IS NULL AND p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
  p_conflict:='id';
 END IF;
 IF p_observed IS NULL OR p_observed>now()+interval '60 seconds' THEN RAISE EXCEPTION 'Invalid source time'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
  IF jsonb_typeof(row_data)<>'object' OR octet_length(row_data::text)>1048576 THEN RAISE EXCEPTION 'Invalid fact row'; END IF;
  IF row_data ? 'account_id' AND row_data->>'account_id' IS DISTINCT FROM p_account THEN RAISE EXCEPTION 'Foreign fact account'; END IF;
  IF row_data ? 'championship_id' AND row_data->>'championship_id' IS DISTINCT FROM j.descriptor->'context'->>'championship_id'
    AND j.descriptor->>'handler'<>'get_active_championships' THEN RAISE EXCEPTION 'Foreign fact league'; END IF;
  FOR field IN SELECT jsonb_object_keys(row_data) LOOP
   IF field ~* '(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)' OR NOT EXISTS(
    SELECT 1 FROM pg_attribute WHERE attrelid=('public.'||p_table)::regclass AND attname=field AND attnum>0 AND NOT attisdropped)
    THEN RAISE EXCEPTION 'Invalid fact field'; END IF;
  END LOOP;
  IF p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
   head:=NULL;
   IF coalesce(row_data->>'id','')='' THEN RAISE EXCEPTION 'Missing fact identity'; END IF;
   INSERT INTO worker_fact_heads(table_name,entity_id,observed_at) VALUES(p_table,row_data->>'id',p_observed)
   ON CONFLICT(table_name,entity_id) DO UPDATE SET observed_at=excluded.observed_at
   WHERE worker_fact_heads.observed_at<=excluded.observed_at RETURNING entity_id INTO head;
   IF head IS NULL THEN CONTINUE; END IF;
  END IF;
  SELECT string_agg(format('%I',key),',' ORDER BY key),string_agg(format('%I=excluded.%I',key,key),',' ORDER BY key)
  INTO cols,updates FROM jsonb_object_keys(row_data) AS key;
  clause:='';
  IF p_conflict IS NOT NULL THEN
   IF p_conflict !~ '^[a-z_]+(,[a-z_]+)*$' THEN RAISE EXCEPTION 'Invalid fact conflict'; END IF;
   SELECT string_agg(format('%I',v),',') INTO conflicts FROM unnest(string_to_array(p_conflict,',')) AS v;
   clause:=format(' ON CONFLICT (%s) DO %s',conflicts,CASE WHEN p_ignore THEN 'NOTHING' ELSE 'UPDATE SET '||updates END);
  END IF;
  EXECUTE format('INSERT INTO public.%I (%s) SELECT %s FROM jsonb_populate_record(NULL::public.%I,$1)%s',p_table,cols,cols,p_table,clause) USING row_data;
 END LOOP;
 RETURN true;
END $$;
REVOKE ALL ON FUNCTION public.worker_write_fact(text,text,text,bigint,text,jsonb,text,boolean,timestamptz) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_write_fact(text,text,text,bigint,text,jsonb,text,boolean,timestamptz) TO service_role;
CREATE OR REPLACE FUNCTION public.worker_publish_child(p_account text,p_parent text,p_owner text,p_generation bigint,p_descriptor jsonb,p_manifest jsonb)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;k text:=p_descriptor->>'resource_key';
BEGIN
 PERFORM 1 FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT worker_guard(p_account,p_parent,p_owner,p_generation) THEN RETURN false; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_parent;
 IF k !~ '^[a-f0-9]{64}$' OR p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account
 OR p_manifest->'context' IS DISTINCT FROM p_descriptor->'context'
 OR (coalesce(p_descriptor->'context'->>'championship_id','')<>'' AND
 p_descriptor->'context'->>'championship_id' IS DISTINCT FROM j.descriptor->'context'->>'championship_id')
 THEN RAISE EXCEPTION 'Foreign child resource'; END IF;
 IF (SELECT count(*) FROM worker_chunks WHERE account_id=p_account AND resource_key=k AND version=(p_manifest->>'version')::uuid)<>(p_manifest->>'parts')::integer THEN RAISE EXCEPTION 'Incomplete child snapshot'; END IF;
 INSERT INTO worker_snapshots(account_id,resource_key,context,handler,version,observed_at,checked_at,valid_until,completeness,status,json_bytes,sha256,parts)
 VALUES(p_account,k,p_descriptor->'context',p_descriptor->>'handler',(p_manifest->>'version')::uuid,
 (p_manifest->>'observed_at')::timestamptz,(p_manifest->>'checked_at')::timestamptz,CASE WHEN j.requested_at>j.started_at THEN least((p_manifest->>'valid_until')::timestamptz,now()-interval '1 second') ELSE (p_manifest->>'valid_until')::timestamptz END,
 p_manifest->>'completeness',p_manifest->>'status',(p_manifest->>'json_bytes')::integer,p_manifest->>'sha256',(p_manifest->>'parts')::integer)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET context=excluded.context,handler=excluded.handler,version=excluded.version,
 observed_at=excluded.observed_at,checked_at=excluded.checked_at,valid_until=excluded.valid_until,completeness=excluded.completeness,
 status=excluded.status,json_bytes=excluded.json_bytes,sha256=excluded.sha256,parts=excluded.parts
 WHERE worker_snapshots.checked_at<=excluded.checked_at;
 RETURN true;
END $$;
REVOKE ALL ON FUNCTION public.worker_publish_child(text,text,text,bigint,jsonb,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_publish_child(text,text,text,bigint,jsonb,jsonb) TO service_role;

CREATE OR REPLACE FUNCTION public.worker_renew(p_account text,p_token text,p_credential text DEFAULT NULL)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;
BEGIN
 UPDATE worker_accounts SET encrypted_token=p_token,credential_id=p_credential,generation=generation+1,auth_status='active',updated_at=now()
 WHERE account_id=p_account AND enabled RETURNING * INTO a;
 IF a.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_jobs SET generation=a.generation,owner=NULL,lease_until=NULL,checkpoint='{}',run_id=gen_random_uuid(),attempts=0,last_error=NULL WHERE account_id=p_account;
 RETURN to_jsonb(a)-'encrypted_token'-'last_dispatched'-'verified_leagues';
END $$;
REVOKE ALL ON FUNCTION public.worker_renew(text,text,text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_renew(text,text,text) TO service_role;

COMMIT;

-- Football-only application scope and durable last selected league per account.
BEGIN;
CREATE TABLE IF NOT EXISTS public.blocked_leagues (
 championship_id text PRIMARY KEY,
 sport text NOT NULL CHECK(sport IN ('basket','basketball','baloncesto')),
 blocked_at timestamptz NOT NULL DEFAULT now()
);
ALTER TABLE public.blocked_leagues ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.blocked_leagues FROM PUBLIC,anon,authenticated,service_role;
GRANT SELECT,INSERT ON public.blocked_leagues TO service_role;
INSERT INTO public.blocked_leagues(championship_id,sport)
 SELECT id,lower(btrim(sport)) FROM public.championships
 WHERE lower(btrim(coalesce(sport,''))) IN ('basket','basketball','baloncesto')
 ON CONFLICT DO NOTHING;

CREATE TABLE IF NOT EXISTS public.user_league_preferences (
 user_id text PRIMARY KEY CHECK(length(user_id) BETWEEN 1 AND 256 AND user_id ~ '^[A-Za-z0-9_-]+$'),
 championship_id text NOT NULL REFERENCES public.championships(id) ON DELETE CASCADE,
 selected_at timestamptz NOT NULL CHECK(isfinite(selected_at)),
 recorded_at timestamptz NOT NULL DEFAULT clock_timestamp()
);
ALTER TABLE public.user_league_preferences ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.user_league_preferences FROM PUBLIC,anon,authenticated,service_role;
GRANT SELECT,INSERT,UPDATE ON public.user_league_preferences TO service_role;
CREATE OR REPLACE FUNCTION public.keep_latest_user_league()
RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path='' AS $$
BEGIN
 IF NEW.selected_at < OLD.selected_at THEN RETURN OLD; END IF;
 NEW.recorded_at:=clock_timestamp();RETURN NEW;
END $$;
REVOKE ALL ON FUNCTION public.keep_latest_user_league() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.keep_latest_user_league() TO service_role;
DROP TRIGGER IF EXISTS keep_latest_user_league ON public.user_league_preferences;
CREATE TRIGGER keep_latest_user_league BEFORE UPDATE ON public.user_league_preferences
 FOR EACH ROW EXECUTE FUNCTION public.keep_latest_user_league();

-- A minimal ID/sport tombstone prevents old sessions recreating removed data.
CREATE OR REPLACE FUNCTION public.block_basketball_observation()
RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path='' AS $$
BEGIN
 IF TG_TABLE_NAME='championships' THEN
  IF lower(btrim(coalesce(NEW.sport,''))) IN ('basket','basketball','baloncesto') THEN
   INSERT INTO public.blocked_leagues(championship_id,sport) VALUES(NEW.id,lower(btrim(NEW.sport))) ON CONFLICT DO NOTHING;
   RETURN NULL;
  END IF;
  IF EXISTS(SELECT 1 FROM public.blocked_leagues WHERE championship_id=NEW.id) THEN RETURN NULL; END IF;
 ELSE
  IF EXISTS(SELECT 1 FROM public.blocked_leagues WHERE championship_id=NEW.championship_id) THEN
   IF TG_TABLE_NAME='user_league_preferences' THEN RAISE EXCEPTION 'Unsupported league preference' USING ERRCODE='23514'; END IF;
   RETURN NULL;
  END IF;
 END IF;
 RETURN NEW;
END $$;
REVOKE ALL ON FUNCTION public.block_basketball_observation() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.block_basketball_observation() TO service_role;
DROP TRIGGER IF EXISTS block_basketball_observation ON public.championships;
CREATE TRIGGER block_basketball_observation BEFORE INSERT OR UPDATE ON public.championships
 FOR EACH ROW EXECUTE FUNCTION public.block_basketball_observation();
DO $$ DECLARE tbl text;
BEGIN
 FOR tbl IN SELECT t.table_name FROM information_schema.tables t JOIN information_schema.columns c
  ON c.table_schema=t.table_schema AND c.table_name=t.table_name AND c.column_name='championship_id'
  WHERE t.table_schema='public' AND t.table_type='BASE TABLE' AND t.table_name<>'blocked_leagues' LOOP
  EXECUTE format('DROP TRIGGER IF EXISTS block_basketball_observation ON public.%I',tbl);
  EXECUTE format('CREATE TRIGGER block_basketball_observation BEFORE INSERT OR UPDATE ON public.%I FOR EACH ROW EXECUTE FUNCTION public.block_basketball_observation()',tbl);
 END LOOP;
END $$;

-- Use existing consent-aware queue admission and lease guards; no new worker.
CREATE OR REPLACE FUNCTION public.worker_enqueue(p_account text,p_descriptor jsonb,p_interval integer DEFAULT 60,p_priority integer DEFAULT 10)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;k text:=p_descriptor->>'resource_key';
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' THEN RETURN false; END IF;
 IF EXISTS(SELECT 1 FROM public.blocked_leagues WHERE championship_id=p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account OR (p_descriptor->>'handler') !~ '^(get_|read_|fm_worker_finances$)' THEN RAISE EXCEPTION 'Invalid descriptor'; END IF;
 IF a.excluded_leagues ? (p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF NOT EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k) AND
 (SELECT count(*) FROM worker_jobs WHERE account_id=p_account)>=10000 THEN RAISE EXCEPTION 'Worker job limit'; END IF;
 INSERT INTO worker_jobs(account_id,resource_key,descriptor,generation,interval_seconds,priority,base_priority)
 VALUES(p_account,k,p_descriptor,a.generation,p_interval,greatest(p_priority,CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END),CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET
 due_at=CASE WHEN worker_jobs.owner IS NULL AND excluded.priority>=5 THEN least(worker_jobs.due_at,now()) ELSE worker_jobs.due_at END,
 requested_at=CASE WHEN excluded.priority>=5 THEN now() ELSE worker_jobs.requested_at END,priority=greatest(worker_jobs.priority,excluded.priority),base_priority=greatest(worker_jobs.base_priority,excluded.base_priority),interval_seconds=least(worker_jobs.interval_seconds,excluded.interval_seconds);
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.worker_guard(p_account text,p_key text,p_owner text,p_generation bigint,p_checkpoint jsonb DEFAULT NULL)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 UPDATE worker_jobs j SET lease_until=now()+interval '60 seconds',checkpoint=coalesce(p_checkpoint,j.checkpoint)
 FROM worker_accounts a WHERE j.account_id=p_account AND j.resource_key=p_key AND j.owner=p_owner
 AND j.lease_until>now() AND a.account_id=j.account_id AND a.enabled AND a.auth_status='active'
 AND a.generation=p_generation AND j.generation=p_generation
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=j.descriptor->'context'->>'championship_id')
 AND EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now());
 RETURN FOUND;
END $$;

REVOKE ALL ON FUNCTION public.worker_enqueue(text,jsonb,integer,integer),public.worker_guard(text,text,text,bigint,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_enqueue(text,jsonb,integer,integer),public.worker_guard(text,text,text,bigint,jsonb) TO service_role;

CREATE OR REPLACE FUNCTION public.worker_publish(p_account text,p_key text,p_owner text,p_generation bigint,p_manifest jsonb)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;a worker_accounts;
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key FOR UPDATE;
 IF a.account_id IS NULL OR j.account_id IS NULL OR NOT a.enabled OR a.generation<>p_generation OR a.auth_status<>'active' OR j.owner IS NULL OR j.lease_until IS NULL OR j.owner IS DISTINCT FROM p_owner OR j.lease_until<=now() OR NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN false; END IF;
 IF (SELECT count(*) FROM worker_chunks WHERE account_id=p_account AND resource_key=p_key AND version=(p_manifest->>'version')::uuid)<>(p_manifest->>'parts')::integer THEN RAISE EXCEPTION 'Incomplete snapshot'; END IF;
 IF j.descriptor->>'handler'='get_active_championships' AND jsonb_typeof(p_manifest->'memberships')='object' THEN
 UPDATE worker_accounts SET verified_leagues=coalesce((SELECT jsonb_object_agg(key,value) FROM jsonb_each(p_manifest->'memberships') m WHERE NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=m.key)),'{}'::jsonb) WHERE account_id=p_account;
 DELETE FROM worker_jobs q WHERE q.account_id=p_account AND q.resource_key<>p_key AND coalesce(q.descriptor->'context'->>'championship_id','')<>'' AND
 (NOT (p_manifest->'memberships' ? (q.descriptor->'context'->>'championship_id')) OR EXISTS(
 SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) AS dim WHERE
 coalesce(q.descriptor->'context'->>dim,'unknown')<>'unknown' AND
 coalesce(p_manifest->'memberships'->(q.descriptor->'context'->>'championship_id')->>dim,'unknown')<>'unknown' AND
 q.descriptor->'context'->>dim IS DISTINCT FROM p_manifest->'memberships'->(q.descriptor->'context'->>'championship_id')->>dim)); END IF;
 IF p_manifest->'context' IS DISTINCT FROM j.descriptor->'context' THEN RAISE EXCEPTION 'Foreign context'; END IF;
 INSERT INTO worker_snapshots(account_id,resource_key,context,handler,version,observed_at,checked_at,valid_until,completeness,status,json_bytes,sha256,parts)
 VALUES(p_account,p_key,p_manifest->'context',j.descriptor->>'handler',(p_manifest->>'version')::uuid,
 (p_manifest->>'observed_at')::timestamptz,(p_manifest->>'checked_at')::timestamptz,CASE WHEN j.requested_at>j.started_at THEN least((p_manifest->>'valid_until')::timestamptz,now()-interval '1 second') ELSE (p_manifest->>'valid_until')::timestamptz END,
 p_manifest->>'completeness',p_manifest->>'status',(p_manifest->>'json_bytes')::integer,p_manifest->>'sha256',(p_manifest->>'parts')::integer)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET context=excluded.context,handler=excluded.handler,version=excluded.version,
 observed_at=excluded.observed_at,checked_at=excluded.checked_at,valid_until=excluded.valid_until,completeness=excluded.completeness,
 status=excluded.status,json_bytes=excluded.json_bytes,sha256=excluded.sha256,parts=excluded.parts
 WHERE worker_snapshots.checked_at<=excluded.checked_at;
 UPDATE worker_jobs SET owner=NULL,lease_until=NULL,checked_at=now(),due_at=CASE WHEN requested_at>started_at THEN now() ELSE now()+make_interval(secs=>interval_seconds) END,
 priority=CASE WHEN requested_at>started_at THEN 10 ELSE base_priority END,attempts=0,last_error=p_manifest->>'error',last_audit_at=CASE WHEN p_manifest->>'full_audit'='true' THEN now() ELSE last_audit_at END,checkpoint='{}',run_id=gen_random_uuid() WHERE account_id=p_account AND resource_key=p_key;
 RETURN true;
END $$;
REVOKE ALL ON FUNCTION public.worker_publish(text,text,text,bigint,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_publish(text,text,text,bigint,jsonb) TO service_role;

CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 SELECT q.* INTO j FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND (q.owner IS NULL OR q.lease_until<now()) AND (NOT p_foreground OR q.priority>=5)
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.priority>=5 OR q.checked_at IS NULL OR q.checked_at +
 make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE q.interval_seconds END)<=now())
 ORDER BY q.priority DESC,a.last_dispatched NULLS FIRST,q.due_at,q.account_id,q.resource_key FOR UPDATE OF q SKIP LOCKED LIMIT 1;
 IF j.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
REVOKE ALL ON FUNCTION public.worker_claim(text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_claim(text,boolean) TO service_role;

-- Reversible blocking only. Stored league data remains until separately approved cleanup.
DO $$ DECLARE blocked text[];affected text[];tbl text;
BEGIN
 SELECT array_agg(championship_id) INTO blocked FROM public.blocked_leagues;
 IF blocked IS NULL THEN RETURN; END IF;
 SELECT array_agg(account_id) INTO affected FROM public.worker_accounts a
 WHERE EXISTS(SELECT 1 FROM unnest(blocked) id WHERE a.verified_leagues ? id)
 OR EXISTS(SELECT 1 FROM public.worker_jobs j WHERE j.account_id=a.account_id AND j.descriptor->'context'->>'championship_id'=ANY(blocked));
 UPDATE public.worker_accounts a SET verified_leagues=a.verified_leagues-blocked,
  excluded_leagues=(SELECT jsonb_agg(DISTINCT value) FROM jsonb_array_elements(a.excluded_leagues||to_jsonb(blocked)))
 WHERE a.account_id=ANY(affected);
END $$;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Active finance preparation must match verified current league context.
-- Retire unresolved work without deleting observations, snapshots or checkpoints.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_finance_context_matches(p_descriptor jsonb,p_membership jsonb)
RETURNS boolean LANGUAGE sql IMMUTABLE SECURITY INVOKER SET search_path='' AS $$
 SELECT CASE WHEN p_descriptor->>'handler'<>'fm_worker_finances' THEN true ELSE coalesce(
  jsonb_typeof(p_membership)='object'
  AND coalesce(p_membership->>'competition_id','unknown') NOT IN ('','unknown')
  AND coalesce(p_membership->>'season','unknown') NOT IN ('','unknown')
  AND p_descriptor->'context'->>'competition_id'=p_membership->>'competition_id'
  AND p_descriptor->'context'->>'season'=p_membership->>'season'
  AND coalesce(p_descriptor->'context'->>'user_team_id','')<>''
  AND (coalesce(p_membership->>'scoring_version','unknown') IN ('','unknown')
   OR p_descriptor->'context'->>'scoring_version'=p_membership->>'scoring_version'),false) END;
$$;
REVOKE ALL ON FUNCTION public.worker_finance_context_matches(jsonb,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_finance_context_matches(jsonb,jsonb) TO service_role;
CREATE OR REPLACE FUNCTION public.worker_enqueue(p_account text,p_descriptor jsonb,p_interval integer DEFAULT 60,p_priority integer DEFAULT 10)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;k text:=p_descriptor->>'resource_key';
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' THEN RETURN false; END IF;
 IF NOT public.worker_finance_context_matches(p_descriptor,a.verified_leagues->(p_descriptor->'context'->>'championship_id')) THEN RETURN false; END IF;
 IF EXISTS(SELECT 1 FROM public.blocked_leagues WHERE championship_id=p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account OR (p_descriptor->>'handler') !~ '^(get_|read_|fm_worker_finances$)' THEN RAISE EXCEPTION 'Invalid descriptor'; END IF;
 IF a.excluded_leagues ? (p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF NOT EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k) AND
 (SELECT count(*) FROM worker_jobs WHERE account_id=p_account)>=10000 THEN RAISE EXCEPTION 'Worker job limit'; END IF;
 INSERT INTO worker_jobs(account_id,resource_key,descriptor,generation,interval_seconds,priority,base_priority)
 VALUES(p_account,k,p_descriptor,a.generation,p_interval,greatest(p_priority,CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END),CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET
 due_at=CASE WHEN worker_jobs.owner IS NULL AND excluded.priority>=5 THEN least(worker_jobs.due_at,now()) ELSE worker_jobs.due_at END,
 requested_at=CASE WHEN excluded.priority>=5 THEN now() ELSE worker_jobs.requested_at END,priority=greatest(worker_jobs.priority,excluded.priority),base_priority=greatest(worker_jobs.base_priority,excluded.base_priority),interval_seconds=least(worker_jobs.interval_seconds,excluded.interval_seconds);
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 SELECT q.* INTO j FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND public.worker_finance_context_matches(q.descriptor,a.verified_leagues->(q.descriptor->'context'->>'championship_id'))
 AND (q.owner IS NULL OR q.lease_until<now()) AND (NOT p_foreground OR q.priority>=5)
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.priority>=5 OR q.checked_at IS NULL OR q.checked_at +
 make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE q.interval_seconds END)<=now())
 ORDER BY q.priority DESC,a.last_dispatched NULLS FIRST,q.due_at,q.account_id,q.resource_key FOR UPDATE OF q SKIP LOCKED LIMIT 1;
 IF j.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
CREATE OR REPLACE FUNCTION public.worker_guard(p_account text,p_key text,p_owner text,p_generation bigint,p_checkpoint jsonb DEFAULT NULL)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 UPDATE worker_jobs j SET lease_until=now()+interval '60 seconds',checkpoint=coalesce(p_checkpoint,j.checkpoint)
 FROM worker_accounts a WHERE j.account_id=p_account AND j.resource_key=p_key AND j.owner=p_owner
 AND j.lease_until>now() AND a.account_id=j.account_id AND a.enabled AND a.auth_status='active'
 AND a.generation=p_generation AND j.generation=p_generation
 AND public.worker_finance_context_matches(j.descriptor,a.verified_leagues->(j.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=j.descriptor->'context'->>'championship_id')
 AND EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now());
 RETURN FOUND;
END $$;
REVOKE ALL ON FUNCTION public.worker_enqueue(text,jsonb,integer,integer),public.worker_claim(text,boolean),public.worker_guard(text,text,text,bigint,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_enqueue(text,jsonb,integer,integer),public.worker_claim(text,boolean),public.worker_guard(text,text,text,bigint,jsonb) TO service_role;
UPDATE public.worker_jobs j SET owner=NULL,lease_until=NULL,due_at='infinity'::timestamptz,last_error='context_unresolved'
 FROM public.worker_accounts a WHERE a.account_id=j.account_id AND j.descriptor->>'handler'='fm_worker_finances'
 AND NOT public.worker_finance_context_matches(j.descriptor,a.verified_leagues->(j.descriptor->'context'->>'championship_id'));
NOTIFY pgrst,'reload schema';
COMMIT;

-- Order progress within its leased run without renewing source freshness.
BEGIN;
ALTER TABLE public.worker_snapshots ADD COLUMN IF NOT EXISTS run_id uuid;
CREATE OR REPLACE FUNCTION public.worker_publish(p_account text,p_key text,p_owner text,p_generation bigint,p_manifest jsonb)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;a worker_accounts;
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key FOR UPDATE;
 IF a.account_id IS NULL OR j.account_id IS NULL OR NOT a.enabled OR a.generation<>p_generation OR a.auth_status<>'active' OR j.owner IS NULL OR j.lease_until IS NULL OR j.owner IS DISTINCT FROM p_owner OR j.lease_until<=now() OR NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN false; END IF;
 IF (SELECT count(*) FROM worker_chunks WHERE account_id=p_account AND resource_key=p_key AND version=(p_manifest->>'version')::uuid)<>(p_manifest->>'parts')::integer THEN RAISE EXCEPTION 'Incomplete snapshot'; END IF;
 IF j.descriptor->>'handler'='get_active_championships' AND jsonb_typeof(p_manifest->'memberships')='object' THEN
 UPDATE worker_accounts SET verified_leagues=coalesce((SELECT jsonb_object_agg(key,value) FROM jsonb_each(p_manifest->'memberships') m WHERE NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=m.key)),'{}'::jsonb) WHERE account_id=p_account;
 DELETE FROM worker_jobs q WHERE q.account_id=p_account AND q.resource_key<>p_key AND coalesce(q.descriptor->'context'->>'championship_id','')<>'' AND
 (NOT (p_manifest->'memberships' ? (q.descriptor->'context'->>'championship_id')) OR EXISTS(
 SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) AS dim WHERE
 coalesce(q.descriptor->'context'->>dim,'unknown')<>'unknown' AND
 coalesce(p_manifest->'memberships'->(q.descriptor->'context'->>'championship_id')->>dim,'unknown')<>'unknown' AND
 q.descriptor->'context'->>dim IS DISTINCT FROM p_manifest->'memberships'->(q.descriptor->'context'->>'championship_id')->>dim)); END IF;
 IF p_manifest->'context' IS DISTINCT FROM j.descriptor->'context' THEN RAISE EXCEPTION 'Foreign context'; END IF;
 INSERT INTO worker_snapshots(account_id,resource_key,context,handler,version,observed_at,checked_at,valid_until,completeness,status,json_bytes,sha256,parts,run_id)
 VALUES(p_account,p_key,p_manifest->'context',j.descriptor->>'handler',(p_manifest->>'version')::uuid,
 (p_manifest->>'observed_at')::timestamptz,(p_manifest->>'checked_at')::timestamptz,CASE WHEN j.requested_at>j.started_at THEN least((p_manifest->>'valid_until')::timestamptz,now()-interval '1 second') ELSE (p_manifest->>'valid_until')::timestamptz END,
 p_manifest->>'completeness',p_manifest->>'status',(p_manifest->>'json_bytes')::integer,p_manifest->>'sha256',(p_manifest->>'parts')::integer,j.run_id)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET context=excluded.context,handler=excluded.handler,version=excluded.version,
 observed_at=excluded.observed_at,checked_at=excluded.checked_at,valid_until=excluded.valid_until,completeness=excluded.completeness,
 status=excluded.status,json_bytes=excluded.json_bytes,sha256=excluded.sha256,parts=excluded.parts,run_id=excluded.run_id
 WHERE worker_snapshots.checked_at<=excluded.checked_at OR worker_snapshots.run_id=j.run_id
 OR (j.descriptor->>'handler'='fm_worker_finances' AND worker_snapshots.resource_key=j.resource_key);
 UPDATE worker_jobs SET owner=NULL,lease_until=NULL,checked_at=now(),due_at=CASE WHEN requested_at>started_at THEN now() ELSE now()+make_interval(secs=>interval_seconds) END,
 priority=CASE WHEN requested_at>started_at THEN 10 ELSE base_priority END,attempts=0,last_error=p_manifest->>'error',last_audit_at=CASE WHEN p_manifest->>'full_audit'='true' THEN now() ELSE last_audit_at END,checkpoint='{}',run_id=gen_random_uuid() WHERE account_id=p_account AND resource_key=p_key;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.worker_publish_child(p_account text,p_parent text,p_owner text,p_generation bigint,p_descriptor jsonb,p_manifest jsonb)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;k text:=p_descriptor->>'resource_key';
BEGIN
 PERFORM 1 FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT worker_guard(p_account,p_parent,p_owner,p_generation) THEN RETURN false; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_parent;
 IF k !~ '^[a-f0-9]{64}$' OR p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account
 OR p_manifest->'context' IS DISTINCT FROM p_descriptor->'context'
 OR (coalesce(p_descriptor->'context'->>'championship_id','')<>'' AND
 p_descriptor->'context'->>'championship_id' IS DISTINCT FROM j.descriptor->'context'->>'championship_id')
 THEN RAISE EXCEPTION 'Foreign child resource'; END IF;
 IF (SELECT count(*) FROM worker_chunks WHERE account_id=p_account AND resource_key=k AND version=(p_manifest->>'version')::uuid)<>(p_manifest->>'parts')::integer THEN RAISE EXCEPTION 'Incomplete child snapshot'; END IF;
 INSERT INTO worker_snapshots(account_id,resource_key,context,handler,version,observed_at,checked_at,valid_until,completeness,status,json_bytes,sha256,parts,run_id)
 VALUES(p_account,k,p_descriptor->'context',p_descriptor->>'handler',(p_manifest->>'version')::uuid,
 (p_manifest->>'observed_at')::timestamptz,(p_manifest->>'checked_at')::timestamptz,CASE WHEN j.requested_at>j.started_at THEN least((p_manifest->>'valid_until')::timestamptz,now()-interval '1 second') ELSE (p_manifest->>'valid_until')::timestamptz END,
 p_manifest->>'completeness',p_manifest->>'status',(p_manifest->>'json_bytes')::integer,p_manifest->>'sha256',(p_manifest->>'parts')::integer,j.run_id)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET context=excluded.context,handler=excluded.handler,version=excluded.version,
 observed_at=excluded.observed_at,checked_at=excluded.checked_at,valid_until=excluded.valid_until,completeness=excluded.completeness,
 status=excluded.status,json_bytes=excluded.json_bytes,sha256=excluded.sha256,parts=excluded.parts,run_id=excluded.run_id
 WHERE worker_snapshots.checked_at<=excluded.checked_at OR worker_snapshots.run_id=j.run_id
 OR (j.descriptor->>'handler'='fm_worker_finances' AND worker_snapshots.resource_key=j.resource_key);
 RETURN true;
END $$;
REVOKE ALL ON FUNCTION public.worker_publish(text,text,text,bigint,jsonb),public.worker_publish_child(text,text,text,bigint,jsonb,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_publish(text,text,text,bigint,jsonb),public.worker_publish_child(text,text,text,bigint,jsonb,jsonb) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Bound discovery queue round trips; no source facts or snapshots are rewritten.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_enqueue_batch(p_account text,p_owner text,p_generation bigint,p_descriptors jsonb)
RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;item jsonb;d jsonb;seconds integer;accepted integer:=0;
BEGIN
 IF jsonb_typeof(p_descriptors) IS DISTINCT FROM 'array' THEN RAISE EXCEPTION 'Invalid discovery batch'; END IF;
 IF jsonb_array_length(p_descriptors)>128 OR octet_length(p_descriptors::text)>1048576 THEN RAISE EXCEPTION 'Discovery batch limit'; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' OR a.generation<>p_generation
 OR NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 FOR item IN SELECT value FROM jsonb_array_elements(p_descriptors) LOOP
  d:=item-'interval_seconds';seconds:=coalesce((item->>'interval_seconds')::integer,300);
  IF jsonb_typeof(d) IS DISTINCT FROM 'object' OR d->'context'->>'account_id' IS DISTINCT FROM p_account
   OR coalesce(d->>'resource_key','') !~ '^[a-f0-9]{64}$'
   OR coalesce(d->>'handler','') !~ '^(get_|read_|fm_worker_finances$)' OR seconds NOT BETWEEN 15 AND 86400
  THEN RAISE EXCEPTION 'Invalid discovery descriptor'; END IF;
  IF a.excluded_leagues ? (d->'context'->>'championship_id')
   OR EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=d->'context'->>'championship_id')
   OR NOT worker_finance_context_matches(d,a.verified_leagues->(d->'context'->>'championship_id')) THEN CONTINUE; END IF;
  -- Routine rediscovery must not rewrite thousands of unchanged durable jobs.
  IF EXISTS(SELECT 1 FROM worker_jobs j WHERE j.account_id=p_account AND j.resource_key=d->>'resource_key'
   AND j.generation=p_generation AND j.descriptor=d AND j.interval_seconds<=seconds
   AND j.base_priority>=CASE WHEN seconds<=60 THEN 4 WHEN seconds<=300 THEN 3 ELSE 1 END) THEN
   accepted:=accepted+1;
  ELSIF worker_enqueue(p_account,d,seconds,0) THEN accepted:=accepted+1;
  END IF;
 END LOOP;
 RETURN accepted;
END $$;
REVOKE ALL ON FUNCTION public.worker_enqueue_batch(text,text,bigint,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_enqueue_batch(text,text,bigint,jsonb) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Protect visible prerequisite reads from long finance and history work.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_request_priority(p_handler text)
RETURNS integer LANGUAGE sql IMMUTABLE SECURITY INVOKER SET search_path='' AS $$
 SELECT CASE WHEN p_handler IN ('get_players_from_team','get_championship_pressroom','get_market_players',
  'get_my_market_players','get_user_team_info','get_roster_bids','get_lineup_from_team',
  'get_notifications','get_notification_unread','get_active_championships') THEN 10
 WHEN p_handler IN ('get_resolved_league_context','get_finished_rounds') THEN 9
 WHEN p_handler IN ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot') THEN 8
 ELSE 6 END;
$$;
REVOKE ALL ON FUNCTION public.worker_request_priority(text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_request_priority(text) TO service_role;
CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 SELECT q.* INTO j FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND public.worker_finance_context_matches(q.descriptor,a.verified_leagues->(q.descriptor->'context'->>'championship_id'))
 AND (q.owner IS NULL OR q.lease_until<now()) AND (NOT p_foreground OR (q.priority>=5 AND q.descriptor->>'handler' NOT IN
  ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot')))
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.priority>=5 OR q.checked_at IS NULL OR q.checked_at +
 make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE q.interval_seconds END)<=now())
 ORDER BY q.priority DESC,a.last_dispatched NULLS FIRST,q.due_at,q.account_id,q.resource_key FOR UPDATE OF q SKIP LOCKED LIMIT 1;
 IF j.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
-- Preserve leases, demand timestamps and snapshots; normalize only queued
-- historical/default demand so old priority-10 entries cannot defeat the policy.
UPDATE public.worker_jobs SET priority=public.worker_request_priority(descriptor->>'handler')
 WHERE owner IS NULL AND priority>=5 AND priority>public.worker_request_priority(descriptor->>'handler');
-- Recent points reuse the same five-minute summary source. Keep the two
-- resource cadences aligned rather than refetching the same saved source/minute.
UPDATE public.worker_jobs SET interval_seconds=300,base_priority=3
 WHERE descriptor->>'handler'='get_player_recent_points' AND interval_seconds=60;
REVOKE ALL ON FUNCTION public.worker_claim(text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_claim(text,boolean) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Keep mixed-version browser requests aligned with summary source validity.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_enqueue(p_account text,p_descriptor jsonb,p_interval integer DEFAULT 60,p_priority integer DEFAULT 10)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;k text:=p_descriptor->>'resource_key';
BEGIN
 -- Browser processes from the previous image may still send the old default.
 IF p_descriptor->>'handler'='get_player_recent_points' AND p_interval=60 THEN p_interval:=300; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' THEN RETURN false; END IF;
 IF NOT public.worker_finance_context_matches(p_descriptor,a.verified_leagues->(p_descriptor->'context'->>'championship_id')) THEN RETURN false; END IF;
 IF EXISTS(SELECT 1 FROM public.blocked_leagues WHERE championship_id=p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account OR (p_descriptor->>'handler') !~ '^(get_|read_|fm_worker_finances$)' THEN RAISE EXCEPTION 'Invalid descriptor'; END IF;
 IF a.excluded_leagues ? (p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF NOT EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k) AND
 (SELECT count(*) FROM worker_jobs WHERE account_id=p_account)>=10000 THEN RAISE EXCEPTION 'Worker job limit'; END IF;
 INSERT INTO worker_jobs(account_id,resource_key,descriptor,generation,interval_seconds,priority,base_priority)
 VALUES(p_account,k,p_descriptor,a.generation,p_interval,greatest(p_priority,CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END),CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET
 due_at=CASE WHEN worker_jobs.owner IS NULL AND excluded.priority>=5 THEN least(worker_jobs.due_at,now()) ELSE worker_jobs.due_at END,
 requested_at=CASE WHEN excluded.priority>=5 THEN now() ELSE worker_jobs.requested_at END,priority=greatest(worker_jobs.priority,excluded.priority),base_priority=greatest(worker_jobs.base_priority,excluded.base_priority),interval_seconds=least(worker_jobs.interval_seconds,excluded.interval_seconds);
 RETURN true;
END $$;
UPDATE public.worker_jobs SET interval_seconds=300,base_priority=3 WHERE descriptor->>'handler'='get_player_recent_points' AND interval_seconds=60;
REVOKE ALL ON FUNCTION public.worker_enqueue(text,jsonb,integer,integer) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_enqueue(text,jsonb,integer,integer) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Reuse the reserved lane for short core factual reads while no browser is open.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 SELECT q.* INTO j FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND public.worker_finance_context_matches(q.descriptor,a.verified_leagues->(q.descriptor->'context'->>'championship_id'))
 AND (q.owner IS NULL OR q.lease_until<now()) AND (NOT p_foreground OR ((q.priority>=5 OR (q.priority>=3 AND public.worker_request_priority(q.descriptor->>'handler')>=9)) AND q.descriptor->>'handler' NOT IN
  ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot')))
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.priority>=5 OR q.checked_at IS NULL OR q.checked_at +
 make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE q.interval_seconds END)<=now())
 ORDER BY q.priority DESC,a.last_dispatched NULLS FIRST,q.due_at,q.account_id,q.resource_key FOR UPDATE OF q SKIP LOCKED LIMIT 1;
 IF j.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
UPDATE public.worker_jobs SET priority=base_priority WHERE owner IS NULL AND descriptor->>'handler'='get_player_recent_points' AND priority=4 AND base_priority=3;
REVOKE ALL ON FUNCTION public.worker_claim(text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_claim(text,boolean) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Begin core refresh before source validity ends; never renew source time.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_next_refresh_due(p_handler text,p_interval integer,p_valid_until timestamptz,p_started timestamptz,p_now timestamptz DEFAULT now())
RETURNS timestamptz LANGUAGE sql IMMUTABLE SECURITY INVOKER SET search_path='' AS $$
 SELECT CASE WHEN public.worker_request_priority(p_handler)>=9 AND p_interval BETWEEN 15 AND 300 THEN
  CASE WHEN p_valid_until<=p_now THEN p_now+make_interval(secs=>least(15,p_interval/2))
  ELSE greatest(p_now+interval '5 seconds',least(p_now+make_interval(secs=>p_interval),
   p_valid_until-make_interval(secs=>least(p_interval/2.0,greatest(5,coalesce(extract(epoch from p_now-p_started),0)+5))::double precision))) END
 ELSE p_now+make_interval(secs=>p_interval) END;
$$;
REVOKE ALL ON FUNCTION public.worker_next_refresh_due(text,integer,timestamptz,timestamptz,timestamptz) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_next_refresh_due(text,integer,timestamptz,timestamptz,timestamptz) TO service_role;
CREATE OR REPLACE FUNCTION public.worker_publish(p_account text,p_key text,p_owner text,p_generation bigint,p_manifest jsonb)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;a worker_accounts;
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key FOR UPDATE;
 IF a.account_id IS NULL OR j.account_id IS NULL OR NOT a.enabled OR a.generation<>p_generation OR a.auth_status<>'active' OR j.owner IS NULL OR j.lease_until IS NULL OR j.owner IS DISTINCT FROM p_owner OR j.lease_until<=now() OR NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN false; END IF;
 IF (SELECT count(*) FROM worker_chunks WHERE account_id=p_account AND resource_key=p_key AND version=(p_manifest->>'version')::uuid)<>(p_manifest->>'parts')::integer THEN RAISE EXCEPTION 'Incomplete snapshot'; END IF;
 IF j.descriptor->>'handler'='get_active_championships' AND jsonb_typeof(p_manifest->'memberships')='object' THEN
 UPDATE worker_accounts SET verified_leagues=coalesce((SELECT jsonb_object_agg(key,value) FROM jsonb_each(p_manifest->'memberships') m WHERE NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=m.key)),'{}'::jsonb) WHERE account_id=p_account;
 DELETE FROM worker_jobs q WHERE q.account_id=p_account AND q.resource_key<>p_key AND coalesce(q.descriptor->'context'->>'championship_id','')<>'' AND
 (NOT (p_manifest->'memberships' ? (q.descriptor->'context'->>'championship_id')) OR EXISTS(
 SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) AS dim WHERE
 coalesce(q.descriptor->'context'->>dim,'unknown')<>'unknown' AND
 coalesce(p_manifest->'memberships'->(q.descriptor->'context'->>'championship_id')->>dim,'unknown')<>'unknown' AND
 q.descriptor->'context'->>dim IS DISTINCT FROM p_manifest->'memberships'->(q.descriptor->'context'->>'championship_id')->>dim)); END IF;
 IF p_manifest->'context' IS DISTINCT FROM j.descriptor->'context' THEN RAISE EXCEPTION 'Foreign context'; END IF;
 INSERT INTO worker_snapshots(account_id,resource_key,context,handler,version,observed_at,checked_at,valid_until,completeness,status,json_bytes,sha256,parts,run_id)
 VALUES(p_account,p_key,p_manifest->'context',j.descriptor->>'handler',(p_manifest->>'version')::uuid,
 (p_manifest->>'observed_at')::timestamptz,(p_manifest->>'checked_at')::timestamptz,CASE WHEN j.requested_at>j.started_at THEN least((p_manifest->>'valid_until')::timestamptz,now()-interval '1 second') ELSE (p_manifest->>'valid_until')::timestamptz END,
 p_manifest->>'completeness',p_manifest->>'status',(p_manifest->>'json_bytes')::integer,p_manifest->>'sha256',(p_manifest->>'parts')::integer,j.run_id)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET context=excluded.context,handler=excluded.handler,version=excluded.version,
 observed_at=excluded.observed_at,checked_at=excluded.checked_at,valid_until=excluded.valid_until,completeness=excluded.completeness,
 status=excluded.status,json_bytes=excluded.json_bytes,sha256=excluded.sha256,parts=excluded.parts,run_id=excluded.run_id
 WHERE worker_snapshots.checked_at<=excluded.checked_at OR worker_snapshots.run_id=j.run_id
 OR (j.descriptor->>'handler'='fm_worker_finances' AND worker_snapshots.resource_key=j.resource_key);
 UPDATE worker_jobs SET owner=NULL,lease_until=NULL,checked_at=now(),due_at=CASE WHEN requested_at>started_at THEN now() WHEN p_manifest->>'status' IN ('ok','empty') THEN public.worker_next_refresh_due(j.descriptor->>'handler',interval_seconds,(p_manifest->>'valid_until')::timestamptz,started_at,now()) ELSE now()+make_interval(secs=>interval_seconds) END,
 priority=CASE WHEN requested_at>started_at THEN 10 ELSE base_priority END,attempts=0,last_error=p_manifest->>'error',last_audit_at=CASE WHEN p_manifest->>'full_audit'='true' THEN now() ELSE last_audit_at END,checkpoint='{}',run_id=gen_random_uuid() WHERE account_id=p_account AND resource_key=p_key;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 SELECT q.* INTO j FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND public.worker_finance_context_matches(q.descriptor,a.verified_leagues->(q.descriptor->'context'->>'championship_id'))
 AND (q.owner IS NULL OR q.lease_until<now()) AND (NOT p_foreground OR ((q.priority>=5 OR (q.priority>=3 AND public.worker_request_priority(q.descriptor->>'handler')>=9)) AND q.descriptor->>'handler' NOT IN
  ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot')))
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.priority>=5 OR q.checked_at IS NULL OR q.checked_at +
 make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE 0 END)<=now())
 ORDER BY q.priority DESC,a.last_dispatched NULLS FIRST,q.due_at,q.account_id,q.resource_key FOR UPDATE OF q SKIP LOCKED LIMIT 1;
 IF j.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
REVOKE ALL ON FUNCTION public.worker_publish(text,text,text,bigint,jsonb),public.worker_claim(text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_publish(text,text,text,bigint,jsonb),public.worker_claim(text,boolean) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Protect visible prerequisite reads from long finance and history work.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_request_priority(p_handler text)
RETURNS integer LANGUAGE sql IMMUTABLE SECURITY INVOKER SET search_path='' AS $$
 SELECT CASE WHEN p_handler IN ('get_players_from_team','get_championship_pressroom','get_market_players',
  'get_my_market_players','get_user_team_info','get_roster_bids','get_lineup_from_team',
  'get_notifications','get_notification_unread','get_active_championships','get_clause_transfer_summary') THEN 10
 WHEN p_handler IN ('get_resolved_league_context','get_finished_rounds') THEN 9
 WHEN p_handler IN ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot') THEN 8
 ELSE 6 END;
$$;
REVOKE ALL ON FUNCTION public.worker_request_priority(text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_request_priority(text) TO service_role;
CREATE INDEX IF NOT EXISTS worker_jobs_peer_scope ON public.worker_jobs(account_id,(descriptor->>'handler'),md5((descriptor->'args')::text));
CREATE OR REPLACE FUNCTION public.worker_has_resolved_peer(p_account text,p_descriptor jsonb)
RETURNS boolean LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT p_descriptor->>'handler' IN ('get_players_from_team','get_championship_pressroom')
 AND EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
   WHERE coalesce(p_descriptor->'context'->>f,'unknown') IN ('','unknown'))
 AND EXISTS(SELECT 1 FROM worker_jobs peer JOIN worker_accounts a USING(account_id)
   WHERE peer.account_id=p_account AND peer.generation=a.generation
   AND peer.descriptor->>'handler'=p_descriptor->>'handler'
   AND md5((peer.descriptor->'args')::text)=md5((p_descriptor->'args')::text)
   AND peer.descriptor->'args'=p_descriptor->'args'
   AND ((peer.descriptor->'context') - ARRAY['competition_id','season','scoring_version']) =
       ((p_descriptor->'context') - ARRAY['competition_id','season','scoring_version'])
   AND NOT EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
     WHERE coalesce(peer.descriptor->'context'->>f,'unknown') IN ('','unknown')
       OR (coalesce(p_descriptor->'context'->>f,'unknown') NOT IN ('','unknown')
         AND peer.descriptor->'context'->>f IS DISTINCT FROM p_descriptor->'context'->>f))
   AND public.worker_finance_context_matches(peer.descriptor,a.verified_leagues->(peer.descriptor->'context'->>'championship_id')));
$$;
CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 SELECT q.* INTO j FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND public.worker_finance_context_matches(q.descriptor,a.verified_leagues->(q.descriptor->'context'->>'championship_id'))
 AND NOT public.worker_has_resolved_peer(q.account_id,q.descriptor)
 AND (q.owner IS NULL OR q.lease_until<now()) AND (NOT p_foreground OR ((q.priority>=5 OR (q.priority>=3 AND public.worker_request_priority(q.descriptor->>'handler')>=9)) AND q.descriptor->>'handler' NOT IN
  ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot')))
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.priority>=5 OR q.checked_at IS NULL OR q.checked_at +
 make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE 0 END)<=now())
 ORDER BY q.priority DESC,a.last_dispatched NULLS FIRST,q.due_at,q.account_id,q.resource_key FOR UPDATE OF q SKIP LOCKED LIMIT 1;
 IF j.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
CREATE OR REPLACE FUNCTION public.worker_enqueue(p_account text,p_descriptor jsonb,p_interval integer DEFAULT 60,p_priority integer DEFAULT 10)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;k text:=p_descriptor->>'resource_key';
BEGIN
 -- Browser processes from the previous image may still send the old default.
 IF p_descriptor->>'handler'='get_player_recent_points' AND p_interval=60 THEN p_interval:=300; END IF;
 IF p_descriptor->>'handler'='get_clause_transfer_summary' THEN p_interval:=60; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' THEN RETURN false; END IF;
 IF NOT public.worker_finance_context_matches(p_descriptor,a.verified_leagues->(p_descriptor->'context'->>'championship_id')) THEN RETURN false; END IF;
 IF EXISTS(SELECT 1 FROM public.blocked_leagues WHERE championship_id=p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account OR (p_descriptor->>'handler') !~ '^(get_|read_|fm_worker_finances$)' THEN RAISE EXCEPTION 'Invalid descriptor'; END IF;
 IF a.excluded_leagues ? (p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF NOT EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k) AND
 (SELECT count(*) FROM worker_jobs WHERE account_id=p_account)>=10000 THEN RAISE EXCEPTION 'Worker job limit'; END IF;
 INSERT INTO worker_jobs(account_id,resource_key,descriptor,generation,interval_seconds,priority,base_priority)
 VALUES(p_account,k,p_descriptor,a.generation,p_interval,greatest(p_priority,CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END),CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET
 due_at=CASE WHEN worker_jobs.owner IS NULL AND excluded.priority>=5 THEN least(worker_jobs.due_at,now()) ELSE worker_jobs.due_at END,
 requested_at=CASE WHEN excluded.priority>=5 THEN now() ELSE worker_jobs.requested_at END,priority=greatest(worker_jobs.priority,excluded.priority),base_priority=greatest(worker_jobs.base_priority,excluded.base_priority),interval_seconds=least(worker_jobs.interval_seconds,excluded.interval_seconds);
 RETURN true;
END $$;
UPDATE public.worker_jobs SET interval_seconds=60,base_priority=4,priority=greatest(priority,10),due_at=least(due_at,now())
 WHERE descriptor->>'handler'='get_clause_transfer_summary';
REVOKE ALL ON FUNCTION public.worker_has_resolved_peer(text,jsonb),public.worker_claim(text,boolean),public.worker_enqueue(text,jsonb,integer,integer) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_has_resolved_peer(text,jsonb),public.worker_claim(text,boolean),public.worker_enqueue(text,jsonb,integer,integer) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Background acquisition stays independent of GUI navigation.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_request_priority(p_handler text)
RETURNS integer LANGUAGE sql IMMUTABLE SECURITY INVOKER SET search_path='' AS $$
 SELECT CASE WHEN p_handler IN ('get_players_from_team','get_championship_pressroom','get_market_players',
  'get_my_market_players','get_user_team_info','get_roster_bids','get_lineup_from_team',
  'get_notifications','get_notification_unread','get_active_championships') THEN 10
 WHEN p_handler IN ('get_resolved_league_context','get_finished_rounds') THEN 9
 WHEN p_handler IN ('get_clause_transfer_summary','fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot') THEN 8
 ELSE 6 END;
$$;
REVOKE ALL ON FUNCTION public.worker_request_priority(text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_request_priority(text) TO service_role;
CREATE OR REPLACE FUNCTION public.worker_enqueue(p_account text,p_descriptor jsonb,p_interval integer DEFAULT 60,p_priority integer DEFAULT 10)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;k text:=p_descriptor->>'resource_key';
BEGIN
 -- Browser processes from the previous image may still send the old default.
 IF p_descriptor->>'handler'='get_player_recent_points' AND p_interval=60 THEN p_interval:=300; END IF;
 IF p_descriptor->>'handler'='get_clause_transfer_summary' THEN p_interval:=300; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' THEN RETURN false; END IF;
 IF NOT public.worker_finance_context_matches(p_descriptor,a.verified_leagues->(p_descriptor->'context'->>'championship_id')) THEN RETURN false; END IF;
 IF EXISTS(SELECT 1 FROM public.blocked_leagues WHERE championship_id=p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account OR (p_descriptor->>'handler') !~ '^(get_|read_|fm_worker_finances$)' THEN RAISE EXCEPTION 'Invalid descriptor'; END IF;
 IF a.excluded_leagues ? (p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF NOT EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k) AND
 (SELECT count(*) FROM worker_jobs WHERE account_id=p_account)>=10000 THEN RAISE EXCEPTION 'Worker job limit'; END IF;
 INSERT INTO worker_jobs(account_id,resource_key,descriptor,generation,interval_seconds,priority,base_priority)
 VALUES(p_account,k,p_descriptor,a.generation,p_interval,greatest(p_priority,CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END),CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET
 due_at=CASE WHEN worker_jobs.owner IS NULL AND excluded.priority>=5 THEN least(worker_jobs.due_at,now()) ELSE worker_jobs.due_at END,
 requested_at=CASE WHEN excluded.priority>=5 THEN now() ELSE worker_jobs.requested_at END,priority=greatest(worker_jobs.priority,excluded.priority),base_priority=greatest(worker_jobs.base_priority,excluded.base_priority),interval_seconds=least(worker_jobs.interval_seconds,excluded.interval_seconds);
 RETURN true;
END $$;
UPDATE public.worker_jobs SET interval_seconds=300,base_priority=3,
 priority=CASE WHEN owner IS NULL AND priority<10 THEN 3 ELSE priority END,
 due_at=CASE WHEN owner IS NULL AND checked_at IS NOT NULL AND priority<10
   THEN greatest(due_at,checked_at+interval '300 seconds') ELSE due_at END
 WHERE descriptor->>'handler'='get_clause_transfer_summary';
REVOKE ALL ON FUNCTION public.worker_enqueue(text,jsonb,integer,integer) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_enqueue(text,jsonb,integer,integer) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Resolve obsolete unknown scopes without relabelling persisted observations.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_resolved_peer(p_account text,p_descriptor jsonb)
RETURNS jsonb LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 WITH candidates AS (
 SELECT peer.descriptor FROM worker_jobs peer JOIN worker_accounts a USING(account_id)
 WHERE p_descriptor->>'handler' IN ('get_players_from_team','get_championship_pressroom','get_clause_transfer_summary')
 AND p_descriptor->'context'->>'account_id'=p_account
 AND EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
   WHERE coalesce(p_descriptor->'context'->>f,'unknown') IN ('','unknown'))
 AND peer.account_id=p_account AND peer.generation=a.generation AND a.enabled AND a.auth_status='active'
 AND peer.descriptor->'version'=p_descriptor->'version'
 AND peer.descriptor->>'handler'=p_descriptor->>'handler'
 AND md5((peer.descriptor->'args')::text)=md5((p_descriptor->'args')::text)
 AND peer.descriptor->'args'=p_descriptor->'args'
 AND ((peer.descriptor->'context')-ARRAY['competition_id','season','scoring_version']) =
     ((p_descriptor->'context')-ARRAY['competition_id','season','scoring_version'])
 AND NOT EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
   WHERE coalesce(peer.descriptor->'context'->>f,'unknown') IN ('','unknown')
     OR coalesce(a.verified_leagues->(peer.descriptor->'context'->>'championship_id')->>f,'unknown') IN ('','unknown')
     OR peer.descriptor->'context'->>f IS DISTINCT FROM a.verified_leagues->(peer.descriptor->'context'->>'championship_id')->>f
     OR (coalesce(p_descriptor->'context'->>f,'unknown') NOT IN ('','unknown')
       AND peer.descriptor->'context'->>f IS DISTINCT FROM p_descriptor->'context'->>f))
 AND NOT(a.excluded_leagues ? (peer.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM blocked_leagues b WHERE b.championship_id=peer.descriptor->'context'->>'championship_id')
 LIMIT 2)
 SELECT CASE WHEN count(*)=1 THEN (jsonb_agg(descriptor))->0 ELSE NULL END FROM candidates;
$$;
CREATE OR REPLACE FUNCTION public.worker_has_resolved_peer(p_account text,p_descriptor jsonb)
RETURNS boolean LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT public.worker_resolved_peer(p_account,p_descriptor) IS NOT NULL;
$$;
CREATE OR REPLACE FUNCTION public.worker_read(p_account text,p_versions jsonb DEFAULT '{}')
RETURNS jsonb LANGUAGE sql SECURITY INVOKER SET search_path=public,pg_temp AS $$
 WITH requested AS MATERIALIZED (SELECT key,value FROM jsonb_each_text(p_versions) LIMIT 128),
 routes AS MATERIALIZED (
  SELECT r.key requested_key,coalesce(peer.descriptor->>'resource_key',r.key) key,peer.descriptor
  FROM requested r LEFT JOIN worker_jobs j ON j.account_id=p_account AND j.resource_key=r.key
  LEFT JOIN LATERAL (SELECT public.worker_resolved_peer(p_account,j.descriptor) descriptor) peer ON true),
 targets AS MATERIALIZED (SELECT DISTINCT key FROM routes)
 SELECT jsonb_build_object(
 'account',(SELECT to_jsonb(a)-'encrypted_token'-'last_dispatched'-'verified_leagues' FROM worker_accounts a WHERE account_id=p_account),
 'health',(SELECT to_jsonb(h) FROM worker_health h WHERE status='running' ORDER BY heartbeat DESC LIMIT 1),
 'redirects',coalesce((SELECT jsonb_agg(jsonb_build_object('requested_key',requested_key,'descriptor',descriptor)) FROM routes WHERE descriptor IS NOT NULL),'[]'),
 'resources',coalesce((SELECT jsonb_agg(jsonb_build_object('key',s.resource_key,'manifest',to_jsonb(s),
 'chunks',(SELECT jsonb_agg(c.data ORDER BY c.part) FROM worker_chunks c WHERE c.account_id=s.account_id AND c.resource_key=s.resource_key AND c.version=s.version),
 'error',j.last_error)) FROM worker_snapshots s JOIN targets t ON t.key=s.resource_key LEFT JOIN worker_jobs j USING(account_id,resource_key)
 WHERE s.account_id=p_account AND s.version::text IS DISTINCT FROM p_versions->>s.resource_key),'[]'),
 'jobs',coalesce((SELECT jsonb_agg(jsonb_build_object('key',j.resource_key,'error',j.last_error,
 'running',j.owner IS NOT NULL AND j.lease_until>now(),'pending',(j.owner IS NOT NULL AND j.lease_until>now()) OR j.due_at<=now()))
 FROM worker_jobs j JOIN targets t ON t.key=j.resource_key WHERE j.account_id=p_account),'[]'));
$$;
CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 SELECT q.* INTO j FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND public.worker_finance_context_matches(q.descriptor,a.verified_leagues->(q.descriptor->'context'->>'championship_id'))
 AND NOT public.worker_has_resolved_peer(q.account_id,q.descriptor)
 AND (q.owner IS NULL OR q.lease_until<now()) AND (NOT p_foreground OR ((q.priority>=5 OR (q.priority>=3 AND (public.worker_request_priority(q.descriptor->>'handler')>=9 OR q.descriptor->>'handler'='get_clause_transfer_summary'))) AND q.descriptor->>'handler' NOT IN
  ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot')))
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.priority>=5 OR q.checked_at IS NULL OR q.checked_at +
 make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE 0 END)<=now())
 ORDER BY CASE
 WHEN p_foreground AND q.priority<5 AND public.worker_request_priority(q.descriptor->>'handler')>=9 THEN 9
 WHEN p_foreground AND q.descriptor->>'handler'='get_clause_transfer_summary' THEN greatest(q.priority,8)
 ELSE q.priority END DESC,a.last_dispatched NULLS FIRST,q.due_at,q.account_id,q.resource_key FOR UPDATE OF q SKIP LOCKED LIMIT 1;
 IF j.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
REVOKE ALL ON FUNCTION public.worker_resolved_peer(text,jsonb),public.worker_has_resolved_peer(text,jsonb),public.worker_read(text,jsonb),public.worker_claim(text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_resolved_peer(text,jsonb),public.worker_has_resolved_peer(text,jsonb),public.worker_read(text,jsonb),public.worker_claim(text,boolean) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Aging prevents continuously due core observations starving clause checks.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 SELECT q.* INTO j FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND public.worker_finance_context_matches(q.descriptor,a.verified_leagues->(q.descriptor->'context'->>'championship_id'))
 AND NOT public.worker_has_resolved_peer(q.account_id,q.descriptor)
 AND (q.owner IS NULL OR q.lease_until<now()) AND (NOT p_foreground OR ((q.priority>=5 OR (q.priority>=3 AND (public.worker_request_priority(q.descriptor->>'handler')>=9 OR q.descriptor->>'handler'='get_clause_transfer_summary'))) AND q.descriptor->>'handler' NOT IN
  ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot')))
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.priority>=5 OR q.checked_at IS NULL OR q.checked_at +
 make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE 0 END)<=now())
 ORDER BY CASE
 WHEN p_foreground AND q.priority<5 AND public.worker_request_priority(q.descriptor->>'handler')>=9 THEN 9
 WHEN p_foreground AND q.descriptor->>'handler'='get_clause_transfer_summary' THEN greatest(q.priority,CASE WHEN q.due_at<=now()-interval '60 seconds' THEN 9 ELSE 8 END)
 ELSE q.priority END DESC,a.last_dispatched NULLS FIRST,q.due_at,q.account_id,q.resource_key FOR UPDATE OF q SKIP LOCKED LIMIT 1;
 IF j.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
REVOKE ALL ON FUNCTION public.worker_claim(text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_claim(text,boolean) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Acquisition belongs to the autonomous worker; browser lookups never create jobs.
BEGIN;
-- Enrollment seeds one source job in the database; login/page rendering does not.
CREATE OR REPLACE FUNCTION public.worker_account_descriptor(p_account text,p_handler text DEFAULT 'get_active_championships')
RETURNS jsonb LANGUAGE plpgsql IMMUTABLE SECURITY INVOKER SET search_path='' AS $$
DECLARE wire text;
BEGIN
 IF p_handler NOT IN ('get_active_championships','get_notifications','get_notification_unread') THEN RAISE EXCEPTION 'Invalid account source'; END IF;
 wire:=format('{"args":[],"context":{"account_id":%s,"championship_id":"","competition_id":"unknown","player_id":"","scoring_version":"unknown","season":"unknown","user_team_id":""},"encoded_args":{"context":false,"kind":"list","meta":[],"names":null,"values":[]},"handler":%s,"version":1}',to_json(p_account)::text,to_json(p_handler)::text);
 RETURN wire::jsonb || jsonb_build_object('resource_key',encode(sha256(convert_to(wire,'UTF8')),'hex'));
END $$;
CREATE OR REPLACE FUNCTION public.worker_seed_enrollment()
RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE d jsonb;
BEGIN
 IF NEW.enabled AND NEW.auth_status='active' THEN
  d:=public.worker_account_descriptor(NEW.account_id);
  INSERT INTO worker_jobs(account_id,resource_key,descriptor,generation,interval_seconds,priority,base_priority)
   VALUES(NEW.account_id,d->>'resource_key',d,NEW.generation,300,3,3) ON CONFLICT DO NOTHING;
 END IF;
 RETURN NEW;
END $$;
REVOKE ALL ON FUNCTION public.worker_account_descriptor(text,text),public.worker_seed_enrollment() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_account_descriptor(text,text),public.worker_seed_enrollment() TO service_role;
DROP TRIGGER IF EXISTS worker_seed_enrollment ON public.worker_accounts;
CREATE TRIGGER worker_seed_enrollment AFTER INSERT OR UPDATE OF enabled,auth_status,generation ON public.worker_accounts
 FOR EACH ROW EXECUTE FUNCTION public.worker_seed_enrollment();
INSERT INTO public.worker_jobs(account_id,resource_key,descriptor,generation,interval_seconds,priority,base_priority)
 SELECT a.account_id,d->>'resource_key',d,a.generation,300,3,3 FROM public.worker_accounts a
 CROSS JOIN LATERAL (SELECT public.worker_account_descriptor(a.account_id) d) bootstrap
 WHERE a.enabled AND a.auth_status='active' ON CONFLICT DO NOTHING;
ALTER TABLE public.worker_snapshots ADD COLUMN IF NOT EXISTS descriptor jsonb;
UPDATE public.worker_snapshots s SET descriptor=j.descriptor FROM public.worker_jobs j
 WHERE s.descriptor IS NULL AND s.account_id=j.account_id AND s.resource_key=j.resource_key
 AND s.context=j.descriptor->'context' AND s.handler=j.descriptor->>'handler';
CREATE INDEX IF NOT EXISTS worker_snapshots_peer_scope ON public.worker_snapshots(account_id,handler,md5((descriptor->'args')::text)) WHERE descriptor IS NOT NULL;
CREATE OR REPLACE FUNCTION public.worker_publish(p_account text,p_key text,p_owner text,p_generation bigint,p_manifest jsonb)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;a worker_accounts;
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key FOR UPDATE;
 IF a.account_id IS NULL OR j.account_id IS NULL OR NOT a.enabled OR a.generation<>p_generation OR a.auth_status<>'active' OR j.owner IS NULL OR j.lease_until IS NULL OR j.owner IS DISTINCT FROM p_owner OR j.lease_until<=now() OR NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN false; END IF;
 IF (SELECT count(*) FROM worker_chunks WHERE account_id=p_account AND resource_key=p_key AND version=(p_manifest->>'version')::uuid)<>(p_manifest->>'parts')::integer THEN RAISE EXCEPTION 'Incomplete snapshot'; END IF;
 IF j.descriptor->>'handler'='get_active_championships' AND jsonb_typeof(p_manifest->'memberships')='object' THEN
 UPDATE worker_accounts SET verified_leagues=coalesce((SELECT jsonb_object_agg(key,value) FROM jsonb_each(p_manifest->'memberships') m WHERE NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=m.key)),'{}'::jsonb) WHERE account_id=p_account;
 DELETE FROM worker_jobs q WHERE q.account_id=p_account AND q.resource_key<>p_key AND coalesce(q.descriptor->'context'->>'championship_id','')<>'' AND
 (NOT (p_manifest->'memberships' ? (q.descriptor->'context'->>'championship_id')) OR EXISTS(
 SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) AS dim WHERE
 coalesce(q.descriptor->'context'->>dim,'unknown')<>'unknown' AND
 coalesce(p_manifest->'memberships'->(q.descriptor->'context'->>'championship_id')->>dim,'unknown')<>'unknown' AND
 q.descriptor->'context'->>dim IS DISTINCT FROM p_manifest->'memberships'->(q.descriptor->'context'->>'championship_id')->>dim)); END IF;
 IF p_manifest->'context' IS DISTINCT FROM j.descriptor->'context' THEN RAISE EXCEPTION 'Foreign context'; END IF;
 INSERT INTO worker_snapshots(account_id,resource_key,context,handler,version,observed_at,checked_at,valid_until,completeness,status,json_bytes,sha256,parts,run_id,descriptor)
 VALUES(p_account,p_key,p_manifest->'context',j.descriptor->>'handler',(p_manifest->>'version')::uuid,
 (p_manifest->>'observed_at')::timestamptz,(p_manifest->>'checked_at')::timestamptz,CASE WHEN j.requested_at>j.started_at THEN least((p_manifest->>'valid_until')::timestamptz,now()-interval '1 second') ELSE (p_manifest->>'valid_until')::timestamptz END,
 p_manifest->>'completeness',p_manifest->>'status',(p_manifest->>'json_bytes')::integer,p_manifest->>'sha256',(p_manifest->>'parts')::integer,j.run_id,j.descriptor)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET context=excluded.context,handler=excluded.handler,version=excluded.version,
 observed_at=excluded.observed_at,checked_at=excluded.checked_at,valid_until=excluded.valid_until,completeness=excluded.completeness,
 status=excluded.status,json_bytes=excluded.json_bytes,sha256=excluded.sha256,parts=excluded.parts,run_id=excluded.run_id,descriptor=excluded.descriptor
 WHERE worker_snapshots.checked_at<=excluded.checked_at OR worker_snapshots.run_id=j.run_id
 OR (j.descriptor->>'handler'='fm_worker_finances' AND worker_snapshots.resource_key=j.resource_key);
 UPDATE worker_jobs SET owner=NULL,lease_until=NULL,checked_at=now(),due_at=CASE WHEN requested_at>started_at THEN now() WHEN p_manifest->>'status' IN ('ok','empty') THEN public.worker_next_refresh_due(j.descriptor->>'handler',interval_seconds,(p_manifest->>'valid_until')::timestamptz,started_at,now()) ELSE now()+make_interval(secs=>interval_seconds) END,
 priority=CASE WHEN requested_at>started_at THEN 10 ELSE base_priority END,attempts=0,last_error=p_manifest->>'error',last_audit_at=CASE WHEN p_manifest->>'full_audit'='true' THEN now() ELSE last_audit_at END,checkpoint='{}',run_id=gen_random_uuid() WHERE account_id=p_account AND resource_key=p_key;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.worker_publish_child(p_account text,p_parent text,p_owner text,p_generation bigint,p_descriptor jsonb,p_manifest jsonb)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;k text:=p_descriptor->>'resource_key';
BEGIN
 PERFORM 1 FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT worker_guard(p_account,p_parent,p_owner,p_generation) THEN RETURN false; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_parent;
 IF k !~ '^[a-f0-9]{64}$' OR p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account
 OR p_manifest->'context' IS DISTINCT FROM p_descriptor->'context'
 OR (coalesce(p_descriptor->'context'->>'championship_id','')<>'' AND
 p_descriptor->'context'->>'championship_id' IS DISTINCT FROM j.descriptor->'context'->>'championship_id')
 THEN RAISE EXCEPTION 'Foreign child resource'; END IF;
 IF (SELECT count(*) FROM worker_chunks WHERE account_id=p_account AND resource_key=k AND version=(p_manifest->>'version')::uuid)<>(p_manifest->>'parts')::integer THEN RAISE EXCEPTION 'Incomplete child snapshot'; END IF;
 INSERT INTO worker_snapshots(account_id,resource_key,context,handler,version,observed_at,checked_at,valid_until,completeness,status,json_bytes,sha256,parts,run_id,descriptor)
 VALUES(p_account,k,p_descriptor->'context',p_descriptor->>'handler',(p_manifest->>'version')::uuid,
 (p_manifest->>'observed_at')::timestamptz,(p_manifest->>'checked_at')::timestamptz,CASE WHEN j.requested_at>j.started_at THEN least((p_manifest->>'valid_until')::timestamptz,now()-interval '1 second') ELSE (p_manifest->>'valid_until')::timestamptz END,
 p_manifest->>'completeness',p_manifest->>'status',(p_manifest->>'json_bytes')::integer,p_manifest->>'sha256',(p_manifest->>'parts')::integer,j.run_id,p_descriptor)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET context=excluded.context,handler=excluded.handler,version=excluded.version,
 observed_at=excluded.observed_at,checked_at=excluded.checked_at,valid_until=excluded.valid_until,completeness=excluded.completeness,
 status=excluded.status,json_bytes=excluded.json_bytes,sha256=excluded.sha256,parts=excluded.parts,run_id=excluded.run_id,descriptor=excluded.descriptor
 WHERE worker_snapshots.checked_at<=excluded.checked_at OR worker_snapshots.run_id=j.run_id
 OR (j.descriptor->>'handler'='fm_worker_finances' AND worker_snapshots.resource_key=j.resource_key);
 IF j.descriptor->>'handler'='get_player_summary' AND p_descriptor->>'handler' IN ('get_clause_transfer_summary','get_player_recent_points')
 AND p_manifest->>'status' IN ('ok','empty') THEN
  DELETE FROM worker_jobs WHERE account_id=p_account AND resource_key=k AND owner IS NULL;
 END IF;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.worker_resolved_peer(p_account text,p_descriptor jsonb)
RETURNS jsonb LANGUAGE plpgsql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 IF p_descriptor IS NULL OR p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account
 OR NOT EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
 WHERE coalesce(p_descriptor->'context'->>f,'unknown') IN ('','unknown')) THEN RETURN NULL; END IF;
 RETURN (WITH possible AS (
  SELECT j.descriptor FROM worker_jobs j JOIN worker_accounts a USING(account_id)
  WHERE j.account_id=p_account AND j.generation=a.generation
   AND j.descriptor->>'handler'=p_descriptor->>'handler'
   AND md5((j.descriptor->'args')::text)=md5((p_descriptor->'args')::text)
  UNION
  SELECT s.descriptor FROM worker_snapshots s WHERE s.account_id=p_account AND s.descriptor IS NOT NULL
   AND s.handler=p_descriptor->>'handler' AND md5((s.descriptor->'args')::text)=md5((p_descriptor->'args')::text)
 ), candidates AS (
 SELECT peer.descriptor FROM possible peer JOIN worker_accounts a ON a.account_id=p_account
 WHERE p_descriptor->'context'->>'account_id'=p_account AND a.enabled AND a.auth_status='active'
 AND EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
   WHERE coalesce(p_descriptor->'context'->>f,'unknown') IN ('','unknown'))
 AND peer.descriptor->'version'=p_descriptor->'version'
 AND peer.descriptor->'args'=p_descriptor->'args'
 AND ((peer.descriptor->'context')-ARRAY['competition_id','season','scoring_version']) =
     ((p_descriptor->'context')-ARRAY['competition_id','season','scoring_version'])
 AND NOT EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
   WHERE coalesce(peer.descriptor->'context'->>f,'unknown') IN ('','unknown')
     OR coalesce(a.verified_leagues->(peer.descriptor->'context'->>'championship_id')->>f,'unknown') IN ('','unknown')
     OR peer.descriptor->'context'->>f IS DISTINCT FROM a.verified_leagues->(peer.descriptor->'context'->>'championship_id')->>f
     OR (coalesce(p_descriptor->'context'->>f,'unknown') NOT IN ('','unknown')
       AND peer.descriptor->'context'->>f IS DISTINCT FROM p_descriptor->'context'->>f))
 AND NOT(a.excluded_leagues ? (peer.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM blocked_leagues b WHERE b.championship_id=peer.descriptor->'context'->>'championship_id')
 LIMIT 2)
 SELECT CASE WHEN count(*)=1 THEN (jsonb_agg(descriptor))->0 ELSE NULL END FROM candidates);
END $$;
-- Replace the old signature: legacy two-argument callers still use the default.
DROP FUNCTION IF EXISTS public.worker_read(text,jsonb);
CREATE OR REPLACE FUNCTION public.worker_read(p_account text,p_versions jsonb DEFAULT '{}',p_descriptors jsonb DEFAULT '{}')
RETURNS jsonb LANGUAGE plpgsql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 IF jsonb_typeof(p_versions) IS DISTINCT FROM 'object' OR jsonb_typeof(p_descriptors) IS DISTINCT FROM 'object'
 OR octet_length(p_versions::text)>65536 OR octet_length(p_descriptors::text)>1048576
 OR (SELECT count(*) FROM jsonb_object_keys(p_versions))>128
 OR (SELECT count(*) FROM jsonb_object_keys(p_descriptors))>128 THEN RAISE EXCEPTION 'Invalid read request'; END IF;
 IF EXISTS(SELECT 1 FROM jsonb_each(p_descriptors) d WHERE d.key !~ '^[a-f0-9]{64}$'
  OR d.value->>'resource_key' IS DISTINCT FROM d.key OR d.value->'context'->>'account_id' IS DISTINCT FROM p_account
  OR coalesce(d.value->>'handler','') !~ '^(get_|read_|fm_worker_finances$)') THEN RAISE EXCEPTION 'Foreign read descriptor'; END IF;
 RETURN (
 WITH requested AS MATERIALIZED (SELECT key,value FROM jsonb_each_text(p_versions)),
 routes AS MATERIALIZED (
  SELECT r.key requested_key,coalesce(peer.descriptor->>'resource_key',r.key) key,peer.descriptor
  FROM requested r LEFT JOIN worker_jobs j ON j.account_id=p_account AND j.resource_key=r.key
  LEFT JOIN LATERAL (SELECT public.worker_resolved_peer(p_account,coalesce(p_descriptors->r.key,j.descriptor)) descriptor) peer ON true),
 targets AS MATERIALIZED (SELECT DISTINCT key FROM routes)
 SELECT jsonb_build_object(
 'account',(SELECT to_jsonb(a)-'encrypted_token'-'last_dispatched'-'verified_leagues' FROM worker_accounts a WHERE account_id=p_account),
 'health',(SELECT to_jsonb(h) FROM worker_health h WHERE status='running' ORDER BY heartbeat DESC LIMIT 1),
 'redirects',coalesce((SELECT jsonb_agg(jsonb_build_object('requested_key',requested_key,'descriptor',descriptor)) FROM routes WHERE descriptor IS NOT NULL),'[]'),
 'resources',coalesce((SELECT jsonb_agg(jsonb_build_object('key',s.resource_key,'manifest',to_jsonb(s)-'descriptor',
 'chunks',(SELECT jsonb_agg(c.data ORDER BY c.part) FROM worker_chunks c WHERE c.account_id=s.account_id AND c.resource_key=s.resource_key AND c.version=s.version),
 'error',j.last_error)) FROM worker_snapshots s JOIN targets t ON t.key=s.resource_key LEFT JOIN worker_jobs j USING(account_id,resource_key)
 WHERE s.account_id=p_account AND s.version::text IS DISTINCT FROM p_versions->>s.resource_key),'[]'),
 'jobs',coalesce((SELECT jsonb_agg(jsonb_build_object('key',j.resource_key,'error',j.last_error,
 'running',j.owner IS NOT NULL AND j.lease_until>now(),'pending',(j.owner IS NOT NULL AND j.lease_until>now()) OR j.due_at<=now(),
 'next_due_at',j.due_at)) FROM worker_jobs j JOIN targets t ON t.key=j.resource_key
 JOIN worker_accounts a ON a.account_id=j.account_id WHERE j.account_id=p_account AND j.generation=a.generation
 AND a.enabled AND a.auth_status='active' AND NOT(a.excluded_leagues ? (j.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM blocked_leagues b WHERE b.championship_id=j.descriptor->'context'->>'championship_id')),'[]')));
END $$;
REVOKE ALL ON FUNCTION public.worker_read(text,jsonb,jsonb),public.worker_resolved_peer(text,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_read(text,jsonb,jsonb),public.worker_resolved_peer(text,jsonb) TO service_role;
CREATE OR REPLACE FUNCTION public.worker_enqueue_batch(p_account text,p_owner text,p_generation bigint,p_descriptors jsonb)
RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;item jsonb;d jsonb;seconds integer;accepted integer:=0;
BEGIN
 IF jsonb_typeof(p_descriptors) IS DISTINCT FROM 'array' THEN RAISE EXCEPTION 'Invalid discovery batch'; END IF;
 IF jsonb_array_length(p_descriptors)>128 OR octet_length(p_descriptors::text)>1048576 THEN RAISE EXCEPTION 'Discovery batch limit'; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' OR a.generation<>p_generation
 OR NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 FOR item IN SELECT value FROM jsonb_array_elements(p_descriptors) LOOP
  d:=item-'interval_seconds';seconds:=coalesce((item->>'interval_seconds')::integer,300);
  IF jsonb_typeof(d) IS DISTINCT FROM 'object' OR d->'context'->>'account_id' IS DISTINCT FROM p_account
   OR coalesce(d->>'resource_key','') !~ '^[a-f0-9]{64}$'
   OR coalesce(d->>'handler','') !~ '^(get_|read_|fm_worker_finances$)' OR seconds NOT BETWEEN 15 AND 86400
  THEN RAISE EXCEPTION 'Invalid discovery descriptor'; END IF;
  IF a.excluded_leagues ? (d->'context'->>'championship_id')
   OR EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=d->'context'->>'championship_id')
   OR NOT worker_finance_context_matches(d,a.verified_leagues->(d->'context'->>'championship_id')) THEN CONTINUE; END IF;
  -- Routine rediscovery must not rewrite thousands of unchanged durable jobs.
  IF EXISTS(SELECT 1 FROM worker_jobs j WHERE j.account_id=p_account AND j.resource_key=d->>'resource_key'
   AND j.generation=p_generation AND j.descriptor=d AND j.interval_seconds<=seconds
   AND j.base_priority>=CASE WHEN seconds<=60 THEN 4 WHEN seconds<=300 THEN 3 ELSE 1 END) THEN
   accepted:=accepted+1;
  ELSIF worker_enqueue(p_account,d,seconds,0) THEN accepted:=accepted+1;
  END IF;
  -- Account-only endpoints used to inherit browser league scope / named empty
  -- arguments. Retire duplicate jobs only after the canonical replacement is
  -- durably registered. Factual snapshots and source times are preserved.
  IF d->>'handler' IN ('get_active_championships','get_notifications','get_notification_unread')
   AND d->'args'='[]'::jsonb AND coalesce(d->'context'->>'championship_id','')=''
   AND EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=d->>'resource_key') THEN
   DELETE FROM worker_jobs WHERE account_id=p_account AND descriptor->>'handler'=d->>'handler'
    AND resource_key<>d->>'resource_key' AND owner IS NULL;
  END IF;
 END LOOP;
 DELETE FROM worker_jobs old WHERE old.account_id=p_account AND old.owner IS NULL
 AND old.descriptor->>'handler' IN ('get_active_championships','get_notifications','get_notification_unread')
 AND old.resource_key<>public.worker_account_descriptor(p_account,old.descriptor->>'handler')->>'resource_key'
 AND EXISTS(SELECT 1 FROM worker_jobs current WHERE current.account_id=p_account
  AND current.resource_key=public.worker_account_descriptor(p_account,old.descriptor->>'handler')->>'resource_key');
 -- Card history now comes from summary publication and existing DB readers.
 DELETE FROM worker_jobs WHERE account_id=p_account AND descriptor->>'handler'='get_player_card_history' AND owner IS NULL;
 RETURN accepted;
END $$;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Fixed completion-based cadence and fair service between independent query families.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_next_refresh_due(p_handler text,p_interval integer,p_valid_until timestamptz,p_started timestamptz,p_now timestamptz DEFAULT now())
RETURNS timestamptz LANGUAGE sql IMMUTABLE SECURITY INVOKER SET search_path='' AS $$
 SELECT p_now+make_interval(secs=>p_interval);
$$;
CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 WITH dispatched AS MATERIALIZED (
  SELECT account_id,descriptor->>'handler' handler,max(started_at) served_at FROM worker_jobs GROUP BY 1,2)
 SELECT q.* INTO j FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 JOIN dispatched d ON d.account_id=q.account_id AND d.handler=q.descriptor->>'handler'
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND public.worker_finance_context_matches(q.descriptor,a.verified_leagues->(q.descriptor->'context'->>'championship_id'))
 AND NOT public.worker_has_resolved_peer(q.account_id,q.descriptor)
 AND (q.owner IS NULL OR q.lease_until<now())
 AND (NOT p_foreground OR q.descriptor->>'handler' NOT IN
   ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot'))
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.checked_at IS NULL OR q.checked_at + make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE 0 END)<=now())
 -- The short lane prefers core observations, then helps other short reads. The other lane gives each due
 -- query family a turn, so a recurring minute job or527 player jobs cannot
 -- indefinitely exclude catalogs, history or accounting. One-lane installs
 -- retain the same family fairness across core and background work.
 ORDER BY CASE WHEN p_foreground AND (public.worker_request_priority(q.descriptor->>'handler')>=9 OR q.descriptor->>'handler'='get_clause_transfer_summary') THEN 0 ELSE 1 END,
 d.served_at NULLS FIRST,a.last_dispatched NULLS FIRST,q.due_at,q.account_id,q.resource_key
 FOR UPDATE OF q SKIP LOCKED LIMIT 1;
 IF j.account_id IS NULL THEN RETURN NULL; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
REVOKE ALL ON FUNCTION public.worker_next_refresh_due(text,integer,timestamptz,timestamptz,timestamptz),public.worker_claim(text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_next_refresh_due(text,integer,timestamptz,timestamptz,timestamptz),public.worker_claim(text,boolean) TO service_role;
UPDATE public.worker_jobs SET interval_seconds=300,base_priority=3,
 due_at=CASE WHEN owner IS NULL AND checked_at IS NOT NULL THEN greatest(due_at,checked_at+interval '300 seconds') ELSE due_at END
 WHERE descriptor->>'handler'='get_team_acquisition_capacity' AND interval_seconds<300;
DELETE FROM public.worker_jobs WHERE descriptor->>'handler'='get_player_card_history' AND owner IS NULL;
NOTIFY pgrst,'reload schema';
COMMIT;

-- November 14: retire superseded player-summary queue descriptors only.
-- Retire only idle legacy summary jobs with an acknowledged current-context
-- replacement. Retain every factual snapshot/chunk and all ambiguous team scopes.
-- The database-only GUI and canonical worker discovery no longer recreate these
-- historical browser-generated descriptors, so no recurring queue scan is needed.
BEGIN;
WITH active AS MATERIALIZED (
 SELECT j.*,a.verified_leagues->(j.descriptor->'context'->>'championship_id') membership
 FROM public.worker_jobs j JOIN public.worker_accounts a USING(account_id)
 WHERE j.descriptor->>'handler'='get_player_summary'
 AND a.enabled AND a.auth_status='active' AND j.generation=a.generation
 AND j.descriptor->'context'->>'account_id'=j.account_id
 AND NOT(a.excluded_leagues ? (j.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b
  WHERE b.championship_id=j.descriptor->'context'->>'championship_id')
), canonical AS MATERIALIZED (
 SELECT j.* FROM active j JOIN public.worker_snapshots s USING(account_id,resource_key)
 WHERE s.handler='get_player_summary' AND s.context=j.descriptor->'context'
 AND s.status IN ('ok','empty') AND s.completeness IN ('complete','unknown') AND s.observed_at<=now()
 AND NOT EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
  WHERE coalesce(j.descriptor->'context'->>f,'unknown') IN ('','unknown')
  OR j.descriptor->'context'->>f IS DISTINCT FROM j.membership->>f)
), unknown_replaced AS (
 SELECT old.account_id,old.resource_key FROM active old JOIN canonical peer
 ON peer.account_id=old.account_id AND peer.resource_key<>old.resource_key
 AND peer.descriptor->'args'=old.descriptor->'args'
 AND ((peer.descriptor->'context')-ARRAY['competition_id','season','scoring_version'])=
     ((old.descriptor->'context')-ARRAY['competition_id','season','scoring_version'])
 WHERE old.owner IS NULL
 AND EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
  WHERE coalesce(old.descriptor->'context'->>f,'unknown') IN ('','unknown'))
 AND NOT EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
  WHERE coalesce(old.descriptor->'context'->>f,'unknown') NOT IN ('','unknown')
  AND old.descriptor->'context'->>f IS DISTINCT FROM peer.descriptor->'context'->>f)
 GROUP BY old.account_id,old.resource_key HAVING count(*)=1
), blank_team_replaced AS (
 SELECT old.account_id,old.resource_key FROM canonical old JOIN canonical peer
 ON peer.account_id=old.account_id AND peer.resource_key<>old.resource_key
 AND ((peer.descriptor->'args')-'user_team_id')=((old.descriptor->'args')-'user_team_id')
 AND ((peer.descriptor->'context')-'user_team_id')=((old.descriptor->'context')-'user_team_id')
 WHERE old.owner IS NULL AND coalesce(old.descriptor->'context'->>'user_team_id','')=''
 AND coalesce(peer.descriptor->'context'->>'user_team_id','')<>''
 GROUP BY old.account_id,old.resource_key HAVING count(*)=1
), retired AS (
 SELECT * FROM unknown_replaced UNION SELECT * FROM blank_team_replaced
)
DELETE FROM public.worker_jobs old USING retired
WHERE old.account_id=retired.account_id AND old.resource_key=retired.resource_key AND old.owner IS NULL;
COMMIT;

-- Make a shorter autonomous cadence effective for an existing successful job.
-- This changes scheduling only; saved observations and freshness never change.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_enqueue(p_account text,p_descriptor jsonb,p_interval integer DEFAULT 60,p_priority integer DEFAULT 10)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;k text:=p_descriptor->>'resource_key';
BEGIN
 -- Browser processes from the previous image may still send the old default.
 IF p_descriptor->>'handler'='get_player_recent_points' AND p_interval=60 THEN p_interval:=300; END IF;
 IF p_descriptor->>'handler'='get_clause_transfer_summary' THEN p_interval:=300; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' THEN RETURN false; END IF;
 IF NOT public.worker_finance_context_matches(p_descriptor,a.verified_leagues->(p_descriptor->'context'->>'championship_id')) THEN RETURN false; END IF;
 IF EXISTS(SELECT 1 FROM public.blocked_leagues WHERE championship_id=p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account OR (p_descriptor->>'handler') !~ '^(get_|read_|fm_worker_finances$)' THEN RAISE EXCEPTION 'Invalid descriptor'; END IF;
 IF a.excluded_leagues ? (p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF NOT EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k) AND
 (SELECT count(*) FROM worker_jobs WHERE account_id=p_account)>=10000 THEN RAISE EXCEPTION 'Worker job limit'; END IF;
 INSERT INTO worker_jobs(account_id,resource_key,descriptor,generation,interval_seconds,priority,base_priority)
 VALUES(p_account,k,p_descriptor,a.generation,p_interval,greatest(p_priority,CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END),CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET
 due_at=CASE WHEN worker_jobs.owner IS NULL AND excluded.priority>=5 THEN least(worker_jobs.due_at,now())
  -- A newly observed roster/transfer can shorten an existing hourly summary
  -- cadence. Apply that cadence from its last completion instead of keeping
  -- the old hourly due date. Rediscovery at the same cadence is inert, and
  -- failed or running work retains its retry/lease schedule.
  WHEN worker_jobs.owner IS NULL AND worker_jobs.last_error IS NULL
   AND worker_jobs.checked_at IS NOT NULL AND excluded.interval_seconds<worker_jobs.interval_seconds
  THEN least(worker_jobs.due_at,worker_jobs.checked_at+make_interval(secs=>excluded.interval_seconds))
  ELSE worker_jobs.due_at END,
 requested_at=CASE WHEN excluded.priority>=5 THEN now() ELSE worker_jobs.requested_at END,priority=greatest(worker_jobs.priority,excluded.priority),base_priority=greatest(worker_jobs.base_priority,excluded.base_priority),interval_seconds=least(worker_jobs.interval_seconds,excluded.interval_seconds);
 RETURN true;
END $$;
REVOKE ALL ON FUNCTION public.worker_enqueue(text,jsonb,integer,integer) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_enqueue(text,jsonb,integer,integer) TO service_role;
-- Earlier promotions changed the interval but retained the hourly due date.
-- Repair only the account's current successful market scope; rival/ambiguous
-- identities, retries, active leases and every source snapshot remain untouched.
UPDATE public.worker_jobs j SET due_at=j.checked_at+make_interval(secs=>j.interval_seconds)
FROM public.worker_accounts a
WHERE j.account_id=a.account_id AND a.enabled AND a.auth_status='active' AND j.generation=a.generation
 AND j.descriptor->>'handler'='get_player_summary' AND j.interval_seconds=300
 AND j.owner IS NULL AND j.last_error IS NULL AND j.checked_at IS NOT NULL
 AND j.due_at>j.checked_at+make_interval(secs=>j.interval_seconds)
 AND j.descriptor->'context'->>'account_id'=j.account_id
 AND coalesce(j.descriptor->'context'->>'user_team_id','')<>''
 AND NOT(a.excluded_leagues ? (j.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=j.descriptor->'context'->>'championship_id')
 AND NOT EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) f
  WHERE coalesce(j.descriptor->'context'->>f,'unknown') IN ('','unknown')
   OR j.descriptor->'context'->>f IS DISTINCT FROM a.verified_leagues->(j.descriptor->'context'->>'championship_id')->>f)
 AND EXISTS(SELECT 1 FROM public.worker_jobs own JOIN public.worker_snapshots s USING(account_id,resource_key)
  WHERE own.account_id=j.account_id AND own.generation=a.generation AND own.descriptor->>'handler'='get_market_players'
   AND s.handler='get_market_players' AND s.context=own.descriptor->'context'
   AND s.status IN ('ok','empty') AND s.completeness IN ('complete','unknown') AND s.observed_at<=now()
   AND ((own.descriptor->'context')-'player_id')=((j.descriptor->'context')-'player_id'));
NOTIFY pgrst,'reload schema';
COMMIT;
BEGIN;
SET LOCAL lock_timeout='5s';
SET LOCAL statement_timeout='30s';
CREATE TABLE IF NOT EXISTS public.user_timezone_preferences (
 user_id text PRIMARY KEY CHECK (length(user_id) BETWEEN 1 AND 256 AND user_id ~ '^[A-Za-z0-9_-]+$'),
 display_name text NOT NULL DEFAULT '' CHECK (length(display_name)<=256),
 timezone text NOT NULL DEFAULT 'Europe/Madrid',
 source text NOT NULL CHECK (source IN ('browser','user','admin')),
 updated_at timestamptz NOT NULL DEFAULT clock_timestamp()
);
ALTER TABLE public.user_timezone_preferences ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.user_timezone_preferences FROM PUBLIC, anon, authenticated, service_role;
GRANT SELECT, INSERT, UPDATE ON public.user_timezone_preferences TO service_role;
-- Server-only validated RPCs; no credentials or browser locations.
CREATE OR REPLACE FUNCTION public.initialize_user_timezone(p_user text,p_timezone text,p_label text DEFAULT '')
RETURNS SETOF public.user_timezone_preferences LANGUAGE plpgsql SECURITY INVOKER SET search_path='' AS $$
BEGIN
 IF NOT EXISTS(SELECT 1 FROM pg_timezone_names WHERE name=p_timezone) THEN RAISE EXCEPTION 'Invalid timezone'; END IF;
 RETURN QUERY INSERT INTO public.user_timezone_preferences(user_id,display_name,timezone,source)
 VALUES(p_user,p_label,p_timezone,'browser') ON CONFLICT(user_id) DO UPDATE SET display_name=excluded.display_name
 RETURNING *;
END;
$$;
CREATE OR REPLACE FUNCTION public.set_user_timezone(p_user text,p_timezone text,p_source text)
RETURNS SETOF public.user_timezone_preferences LANGUAGE plpgsql SECURITY INVOKER SET search_path='' AS $$
BEGIN
 IF NOT EXISTS(SELECT 1 FROM pg_timezone_names WHERE name=p_timezone) THEN RAISE EXCEPTION 'Invalid timezone'; END IF;
 IF p_source NOT IN ('user','admin') OR p_source IS NULL THEN RAISE EXCEPTION 'Invalid source'; END IF;
 RETURN QUERY INSERT INTO public.user_timezone_preferences(user_id,timezone,source)
 VALUES(p_user,p_timezone,p_source) ON CONFLICT(user_id) DO UPDATE
 SET timezone=excluded.timezone,source=excluded.source,updated_at=clock_timestamp() RETURNING *;
END;
$$;
CREATE OR REPLACE FUNCTION public.list_user_timezones(p_after text DEFAULT '',p_search text DEFAULT '')
RETURNS TABLE(user_id text,display_name text,timezone text,source text,updated_at timestamptz)
LANGUAGE sql STABLE SECURITY INVOKER SET search_path='' AS $$
 WITH accounts AS (
  SELECT user_id FROM public.user_timezone_preferences
  UNION SELECT user_id FROM public.user_page_preferences
  UNION SELECT account_id FROM public.worker_accounts
 )
 SELECT a.user_id,coalesce(t.display_name,''),t.timezone,t.source,t.updated_at
 FROM accounts a LEFT JOIN public.user_timezone_preferences t ON t.user_id=a.user_id
 WHERE a.user_id>p_after AND (p_search='' OR strpos(lower(a.user_id),lower(p_search))>0
  OR strpos(lower(coalesce(t.display_name,'')),lower(p_search))>0)
 ORDER BY a.user_id LIMIT 201;
$$;
REVOKE ALL ON FUNCTION public.initialize_user_timezone(text,text,text),public.set_user_timezone(text,text,text),public.list_user_timezones(text,text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.initialize_user_timezone(text,text,text),public.set_user_timezone(text,text,text),public.list_user_timezones(text,text) TO service_role;
COMMENT ON TABLE public.user_timezone_preferences IS 'Server-only display timezone per Futmondo account; browser initialized once, user/admin override persists. No coordinates or authentication secrets.';
NOTIFY pgrst,'reload schema';
COMMIT;

-- Explicitly authorized, one-shot clause purchases. Independent of factual-sync consent.
BEGIN;
CREATE TABLE IF NOT EXISTS public.clause_authorizations (
 account_id text PRIMARY KEY, encrypted_token text, credential_id text,
 generation bigint NOT NULL DEFAULT 1, enabled boolean NOT NULL DEFAULT true,
 auth_status text NOT NULL DEFAULT 'active' CHECK(auth_status IN ('active','reauthorize','revoked')),
 updated_at timestamptz NOT NULL DEFAULT now(), rate_limited_until timestamptz,
 CHECK(octet_length(encrypted_token)<=16384)
);
CREATE TABLE IF NOT EXISTS public.clause_jobs (
 id text PRIMARY KEY CHECK(id ~ '^[a-f0-9]{32}$'), account_id text NOT NULL,
 context jsonb NOT NULL, kind text NOT NULL CHECK(kind IN ('scheduled','manual')),
 mode text NOT NULL CHECK(mode IN ('bid','offer','modify','clause')),
 player_id text NOT NULL, player_slug text NOT NULL, player_name text NOT NULL,
 original_owner text NOT NULL, max_price numeric NOT NULL CHECK(max_price>0),
 reserved_amount numeric NOT NULL CHECK(reserved_amount>=0), reserved_slot integer NOT NULL CHECK(reserved_slot IN (0,1)),
 opens_at timestamptz NOT NULL, due_at timestamptz NOT NULL, expires_at timestamptz NOT NULL,
 state text NOT NULL DEFAULT 'scheduled' CHECK(state IN ('scheduled','preparing','dispatched','uncertain','accepted','succeeded','failed','cancelled','expired')),
 result_code text NOT NULL DEFAULT '', actual_price numeric, consent_version integer NOT NULL DEFAULT 1,
 attempts integer NOT NULL DEFAULT 0,reconciliation_attempts integer NOT NULL DEFAULT 0, owner text, lease_until timestamptz,
 dispatched_at timestamptz, finished_at timestamptz, acknowledged_at timestamptz,
 created_at timestamptz NOT NULL DEFAULT now(), updated_at timestamptz NOT NULL DEFAULT now(),player_observed_at timestamptz NOT NULL DEFAULT now(),
 CHECK(context->>'account_id'=account_id), CHECK(context->>'player_id'=player_id),
 CHECK(octet_length(context::text)<=4096), CHECK(length(player_name)<=256), CHECK(length(player_slug)<=256),
 CHECK(result_code ~ '^[a-zA-Z0-9_.:]{0,160}$')
);
CREATE UNIQUE INDEX IF NOT EXISTS clause_jobs_active_player ON public.clause_jobs
 (account_id,(context->>'championship_id'),(context->>'season'),player_id)
 WHERE kind='scheduled' AND state IN ('scheduled','preparing','dispatched','uncertain','accepted');
CREATE INDEX IF NOT EXISTS clause_jobs_deadline ON public.clause_jobs(due_at)
 WHERE state IN ('scheduled','preparing','dispatched','uncertain','accepted');
CREATE INDEX IF NOT EXISTS clause_jobs_expiry ON public.clause_jobs(expires_at) WHERE kind='scheduled' AND state IN ('scheduled','preparing');
CREATE INDEX IF NOT EXISTS clause_jobs_account ON public.clause_jobs(account_id,created_at DESC);
CREATE INDEX IF NOT EXISTS clause_jobs_account_active ON public.clause_jobs(account_id) WHERE state IN ('scheduled','preparing','dispatched','uncertain','accepted');
CREATE INDEX IF NOT EXISTS clause_jobs_recovery ON public.clause_jobs(lease_until) WHERE state IN ('dispatched','preparing');
CREATE TABLE IF NOT EXISTS public.clause_attempts (
 job_id text NOT NULL REFERENCES public.clause_jobs(id), attempt integer NOT NULL,
 started_at timestamptz NOT NULL DEFAULT now(), finished_at timestamptz, result_code text,
 PRIMARY KEY(job_id,attempt), CHECK(result_code ~ '^[a-zA-Z0-9_.:]{0,160}$')
);
CREATE TABLE IF NOT EXISTS public.clause_evidence (
 account_id text NOT NULL, evidence_key text NOT NULL CHECK(evidence_key ~ '^[a-f0-9]{64}$'),
 context jsonb NOT NULL, payload jsonb NOT NULL,payload_bytes integer NOT NULL CHECK(payload_bytes BETWEEN 1 AND 16777216), observed_at timestamptz NOT NULL,
 valid_until timestamptz NOT NULL, complete boolean NOT NULL,
 PRIMARY KEY(account_id,evidence_key), CHECK(octet_length(payload::text)<=16777216)
);
CREATE OR REPLACE FUNCTION public.clause_team_lock(p_context jsonb) RETURNS void
 LANGUAGE sql SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT pg_advisory_xact_lock(hashtextextended(concat_ws('|',p_context->>'account_id',p_context->>'championship_id',p_context->>'user_team_id',p_context->>'season'),0));
$$;
CREATE OR REPLACE FUNCTION public.clause_same_team(a jsonb,b jsonb) RETURNS boolean
 LANGUAGE sql IMMUTABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT a->>'account_id'=b->>'account_id' AND a->>'championship_id'=b->>'championship_id'
 AND a->>'user_team_id'=b->>'user_team_id' AND a->>'competition_id'=b->>'competition_id'
 AND a->>'season'=b->>'season' AND a->>'scoring_version'=b->>'scoring_version';
$$;
CREATE OR REPLACE FUNCTION public.clause_check_facts(p_context jsonb,p_facts jsonb) RETURNS void
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE f text;
BEGIN
 FOREACH f IN ARRAY ARRAY['account_id','championship_id','user_team_id','competition_id','season','scoring_version'] LOOP
  IF coalesce(p_context->>f,'') IN ('','unknown') THEN RAISE EXCEPTION 'clause_context_unverified'; END IF;
 END LOOP;
 IF p_facts->>'status' IS DISTINCT FROM 'ok' OR p_facts->'roster'->>'status' IS DISTINCT FROM 'ok'
 OR p_facts->>'valid_until' IS NULL OR p_facts->>'checked_at' IS NULL OR p_facts->>'financial_observed_at' IS NULL
 OR (p_facts->>'valid_until')::timestamptz>now()+interval '16 seconds' OR (p_facts->>'financial_observed_at')::timestamptz>now()+interval '2 seconds'
 OR (p_facts->>'valid_until')::timestamptz<=now() OR (p_facts->>'checked_at')::timestamptz<now()-interval '30 seconds'
 OR (p_facts->>'checked_at')::timestamptz>now()+interval '2 seconds'
 OR NOT clause_same_team(p_context,p_facts->'context')
 THEN RAISE EXCEPTION 'clause_facts_unverified'; END IF;
 IF (p_facts->'funds'->>'spendable_budget')::numeric IS NULL
 OR (p_facts->'funds'->>'api_bid_limit')::numeric IS NULL
 OR (p_facts->'roster'->>'effective_count')::integer IS NULL
 OR (p_facts->'roster'->>'cap')::integer IS NULL
 OR (p_facts->'outstanding'->>'count')::integer IS NULL
 OR (p_facts->'funds'->>'spendable_budget')::numeric<0 OR (p_facts->'funds'->>'spendable_budget')::numeric>1e16
 OR (p_facts->'funds'->>'api_bid_limit')::numeric<0 OR (p_facts->'funds'->>'api_bid_limit')::numeric>1e16
 OR (p_facts->'outstanding'->>'count')::integer<0 OR (p_facts->'roster'->>'effective_count')::integer<0
 OR (p_facts->'roster'->>'cap')::integer<1
 OR jsonb_typeof(p_facts->'offers') IS DISTINCT FROM 'array'
 THEN RAISE EXCEPTION 'clause_facts_incomplete'; END IF;
END $$;
-- Called only with verified current source facts. Accepted purchases retain funds
-- until both financial checks and the corresponding source identity are current.
CREATE OR REPLACE FUNCTION public.clause_reconcile_reservations(p_context jsonb,p_facts jsonb) RETURNS void
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 PERFORM clause_check_facts(p_context,p_facts);PERFORM clause_team_lock(p_context);
 UPDATE clause_jobs j SET state='succeeded',reserved_amount=0,reserved_slot=0,
  finished_at=coalesce(finished_at,now()),updated_at=now(),owner=NULL,lease_until=NULL
 WHERE j.account_id=p_context->>'account_id' AND clause_same_team(j.context,p_context)
 AND j.state IN ('accepted','uncertain','dispatched') AND j.dispatched_at IS NOT NULL
 AND (p_facts->>'financial_observed_at')::timestamptz>j.dispatched_at
 AND (CASE WHEN j.mode IN ('bid','offer','modify') THEN EXISTS(
  SELECT 1 FROM jsonb_array_elements(p_facts->'offers') o WHERE o->>'player_id'=j.player_id AND (o->>'price')::numeric=j.max_price)
 ELSE EXISTS(SELECT 1 FROM jsonb_array_elements(coalesce(p_facts->'transactions','[]')) tx
  WHERE tx->>'player_id'=j.player_id AND tx->>'buyer_team_id'=p_context->>'user_team_id'
  AND (tx->>'created')::timestamptz>=j.dispatched_at-interval '2 seconds'
  AND (tx->>'price')::numeric=coalesce(j.actual_price,j.max_price)) END);
 UPDATE clause_jobs j SET state='cancelled',result_code='another_buyer_confirmed',reserved_amount=0,reserved_slot=0,
  finished_at=now(),updated_at=now(),owner=NULL,lease_until=NULL
 WHERE j.account_id=p_context->>'account_id' AND clause_same_team(j.context,p_context)
 AND j.state IN ('scheduled','preparing','uncertain') AND EXISTS(
  SELECT 1 FROM jsonb_array_elements(coalesce(p_facts->'transactions','[]')) tx WHERE tx->>'player_id'=j.player_id
  AND coalesce(tx->>'buyer_team_id','')<>p_context->>'user_team_id'
  AND (tx->>'created')::timestamptz>j.created_at);
 PERFORM clause_forget_if_idle(p_context->>'account_id');
END $$;
CREATE OR REPLACE FUNCTION public.clause_admit(p_id text,p_context jsonb,p_kind text,p_mode text,p_player jsonb,
 p_price numeric,p_facts jsonb,p_token text DEFAULT NULL,p_credential text DEFAULT NULL) RETURNS jsonb
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j clause_jobs; money numeric; slots integer; delta numeric; existing numeric:=0; opening timestamptz;
BEGIN
 PERFORM clause_check_facts(p_context,p_facts);PERFORM clause_team_lock(p_context);
 PERFORM clause_reconcile_reservations(p_context,p_facts);
 IF p_id !~ '^[a-f0-9]{32}$' OR p_kind NOT IN ('scheduled','manual') OR p_mode NOT IN ('bid','offer','modify','clause')
 OR p_price IS NULL OR p_price<=0 OR p_price>1e16 OR p_context->>'player_id' IS DISTINCT FROM p_player->>'id'
 OR p_context->>'player_id' IS DISTINCT FROM p_facts->'player'->>'id'
 THEN RAISE EXCEPTION 'clause_invalid_request'; END IF;
 SELECT * INTO j FROM clause_jobs WHERE id=p_id;
 IF FOUND THEN
  IF j.context IS DISTINCT FROM p_context OR j.max_price<>p_price OR j.kind<>p_kind THEN RAISE EXCEPTION 'clause_request_conflict'; END IF;
  RETURN to_jsonb(j);
 END IF;
 IF (SELECT count(*) FROM clause_jobs WHERE account_id=p_context->>'account_id' AND state IN ('scheduled','preparing','dispatched','uncertain','accepted'))>=256 THEN RAISE EXCEPTION 'clause_queue_capacity'; END IF;
 IF EXISTS(SELECT 1 FROM clause_jobs WHERE account_id=p_context->>'account_id' AND clause_same_team(context,p_context)
 AND state IN ('preparing','dispatched','uncertain')) THEN RAISE EXCEPTION 'clause_team_busy'; END IF;
 IF p_kind='scheduled' THEN
  IF p_mode<>'clause' OR coalesce(p_facts->'player'->>'slug','')='' OR p_token IS NULL OR p_credential IS NULL OR length(p_token)>16384
  OR coalesce(p_player->>'owner_id','')='' OR p_player->>'owner_id'=p_context->>'user_team_id'
  OR p_player->>'owner_id' IS DISTINCT FROM p_facts->'player'->>'owner_id'
  OR p_facts->'player'->>'owner_verified' IS DISTINCT FROM 'true'
  OR p_facts->'player'->>'transferred' IS DISTINCT FROM 'false'
  OR (p_facts->'player'->>'price')::numeric>p_price
  THEN RAISE EXCEPTION 'clause_player_changed'; END IF;
  opening:=(p_facts->'player'->>'opens_at')::timestamptz;
  IF opening IS NULL OR opening<=now() THEN RAISE EXCEPTION 'clause_not_future'; END IF;
 ELSE opening:=now(); END IF;
 SELECT coalesce(sum(reserved_amount),0),coalesce(sum(reserved_slot),0) INTO money,slots FROM clause_jobs
 WHERE account_id=p_context->>'account_id' AND clause_same_team(context,p_context)
 AND state IN ('scheduled','preparing','dispatched','uncertain','accepted');
 IF p_mode='modify' THEN
  SELECT (o->>'price')::numeric INTO existing FROM jsonb_array_elements(p_facts->'offers') o WHERE o->>'player_id'=p_context->>'player_id' LIMIT 1;
  IF existing IS NULL THEN RAISE EXCEPTION 'clause_existing_offer_unverified'; END IF;
 END IF;
 delta:=greatest(0,p_price-existing);
 IF (p_facts->'roster'->>'effective_count')::integer+(p_facts->'outstanding'->>'count')::integer+slots
   >=(p_facts->'roster'->>'cap')::integer AND p_mode<>'modify' THEN RAISE EXCEPTION 'clause_offer_capacity'; END IF;
 IF delta+money>(p_facts->'funds'->>'spendable_budget')::numeric OR p_price>(p_facts->'funds'->>'api_bid_limit')::numeric
 THEN RAISE EXCEPTION 'clause_offer_funds'; END IF;
 IF p_kind='scheduled' THEN
  INSERT INTO clause_authorizations(account_id,encrypted_token,credential_id) VALUES(p_context->>'account_id',p_token,p_credential)
  ON CONFLICT(account_id) DO UPDATE SET encrypted_token=excluded.encrypted_token,credential_id=excluded.credential_id,
    enabled=true,auth_status='active',generation=clause_authorizations.generation+1,updated_at=now();
 END IF;
 INSERT INTO clause_jobs(id,account_id,context,kind,mode,player_id,player_slug,player_name,original_owner,max_price,reserved_amount,reserved_slot,
  opens_at,due_at,expires_at,state)
 VALUES(p_id,p_context->>'account_id',p_context,p_kind,p_mode,p_player->>'id',coalesce(p_facts->'player'->>'slug',''),left(coalesce(p_player->>'name','Player'),256),
 coalesce(p_player->>'owner_id',''),p_price,delta,CASE WHEN p_mode='modify' THEN 0 ELSE 1 END,
 opening,CASE WHEN p_kind='scheduled' THEN opening-interval '10 seconds' ELSE now() END,opening+interval '5 minutes',
 CASE WHEN p_kind='scheduled' THEN 'scheduled' ELSE 'preparing' END) RETURNING * INTO j;
 IF p_kind='manual' THEN UPDATE clause_jobs SET lease_until=now()+interval '60 seconds' WHERE id=p_id RETURNING * INTO j; END IF;
 RETURN to_jsonb(j);
END $$;
CREATE OR REPLACE FUNCTION public.clause_read(p_account text) RETURNS jsonb
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 UPDATE clause_jobs SET state='expired',result_code='opening_window_expired',reserved_amount=0,reserved_slot=0,
 finished_at=now(),updated_at=now(),owner=NULL,lease_until=NULL
 WHERE account_id=p_account AND kind='scheduled' AND state IN ('scheduled','preparing') AND expires_at<now();
 PERFORM clause_forget_if_idle(p_account);
 RETURN jsonb_build_object('jobs',coalesce((SELECT jsonb_agg(to_jsonb(j)-'owner'-'lease_until' ORDER BY created_at) FROM (
 SELECT * FROM clause_jobs WHERE account_id=p_account AND state IN ('scheduled','preparing','dispatched','uncertain','accepted')
 UNION ALL
 (SELECT * FROM clause_jobs WHERE account_id=p_account AND kind='scheduled' AND acknowledged_at IS NULL
 AND state NOT IN ('scheduled','preparing','dispatched','uncertain','accepted') ORDER BY finished_at DESC LIMIT 100)
 UNION ALL
 (SELECT * FROM clause_jobs WHERE account_id=p_account AND kind='scheduled' AND acknowledged_at IS NOT NULL
 AND state='succeeded' AND finished_at>now()-interval '7 days' ORDER BY finished_at DESC LIMIT 100)
 ) j),'[]'::jsonb),
 'more_outcomes',(SELECT count(*)>100 FROM clause_jobs WHERE account_id=p_account AND kind='scheduled' AND acknowledged_at IS NULL
 AND state NOT IN ('scheduled','preparing','dispatched','uncertain','accepted')),
 'health',(SELECT to_jsonb(h) FROM worker_health h WHERE status='running' ORDER BY heartbeat DESC LIMIT 1));
END $$;
CREATE OR REPLACE FUNCTION public.clause_cancel(p_account text,p_id text) RETURNS boolean
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE ctx jsonb;changed boolean;
BEGIN
 SELECT context INTO ctx FROM clause_jobs WHERE id=p_id AND account_id=p_account;PERFORM clause_team_lock(ctx);
 UPDATE clause_jobs SET state='cancelled',result_code='user_cancelled',reserved_amount=0,reserved_slot=0,finished_at=now(),updated_at=now()
 WHERE id=p_id AND account_id=p_account AND state IN ('scheduled','preparing');
 changed:=FOUND;PERFORM clause_forget_if_idle(p_account);RETURN changed;
END $$;
CREATE OR REPLACE FUNCTION public.clause_ack(p_account text,p_id text) RETURNS boolean
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 UPDATE clause_jobs SET acknowledged_at=now() WHERE id=p_id AND account_id=p_account AND kind='scheduled'
 AND state IN ('accepted','succeeded','failed','cancelled','expired','uncertain');RETURN FOUND;
END $$;
CREATE OR REPLACE FUNCTION public.clause_renew(p_account text,p_token text,p_credential text) RETURNS boolean
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 UPDATE clause_authorizations SET encrypted_token=p_token,credential_id=p_credential,auth_status='active',updated_at=now(),generation=generation+1
 WHERE account_id=p_account AND (enabled OR EXISTS(SELECT 1 FROM clause_jobs WHERE account_id=p_account AND state IN ('dispatched','uncertain','accepted'))) AND EXISTS(SELECT 1 FROM clause_jobs WHERE account_id=p_account
 AND state IN ('scheduled','preparing','dispatched','uncertain','accepted'));RETURN FOUND;
END $$;
CREATE OR REPLACE FUNCTION public.clause_revoke(p_account text) RETURNS void
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 UPDATE clause_authorizations SET enabled=false,auth_status=CASE WHEN EXISTS(SELECT 1 FROM clause_jobs WHERE account_id=p_account AND state IN ('dispatched','uncertain','accepted')) THEN 'active' ELSE 'revoked' END,
 encrypted_token=CASE WHEN EXISTS(SELECT 1 FROM clause_jobs WHERE account_id=p_account AND state IN ('dispatched','uncertain','accepted')) THEN encrypted_token ELSE NULL END,generation=generation+1 WHERE account_id=p_account;
 UPDATE clause_jobs SET state='cancelled',result_code='authorization_revoked',reserved_amount=0,reserved_slot=0,finished_at=now(),updated_at=now()
 WHERE account_id=p_account AND kind='scheduled' AND state IN ('scheduled','preparing');
END $$;
CREATE OR REPLACE FUNCTION public.clause_guard(p_id text,p_owner text) RETURNS boolean
 LANGUAGE sql SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT EXISTS(SELECT 1 FROM clause_jobs j JOIN clause_authorizations a USING(account_id)
 WHERE j.id=p_id AND j.owner=p_owner AND j.lease_until>now() AND j.state IN ('preparing','dispatched','uncertain','accepted')
 AND (a.enabled OR j.state IN ('dispatched','uncertain','accepted')) AND a.auth_status='active' AND a.encrypted_token IS NOT NULL
 AND EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()));
$$;
CREATE OR REPLACE FUNCTION public.clause_claim(p_owner text) RETURNS jsonb
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j clause_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 UPDATE clause_jobs SET state='failed',result_code='dispatch_not_sent',reserved_amount=0,reserved_slot=0,finished_at=now()
 WHERE kind='manual' AND state='preparing' AND lease_until<now();
 -- A lease loss after dispatch authorizes reconciliation only, never replay.
 UPDATE clause_jobs SET state='uncertain',result_code='dispatch_interrupted',due_at=now(),owner=NULL,lease_until=NULL,updated_at=now()
 WHERE state='dispatched' AND lease_until<now();
 SELECT q.* INTO j FROM clause_jobs q JOIN clause_authorizations a USING(account_id)
 WHERE q.kind='scheduled' AND q.state IN ('scheduled','preparing','uncertain','accepted') AND q.due_at<=now()
 AND (q.lease_until IS NULL OR q.lease_until<now()) AND (a.enabled OR q.state IN ('dispatched','uncertain','accepted')) AND a.auth_status='active' AND a.encrypted_token IS NOT NULL
 ORDER BY q.due_at LIMIT 1 FOR UPDATE OF q SKIP LOCKED;
 IF j.id IS NULL THEN RETURN NULL; END IF;
 PERFORM clause_team_lock(j.context);
 IF EXISTS(SELECT 1 FROM clause_jobs x WHERE x.id<>j.id AND clause_same_team(x.context,j.context)
 AND x.state IN ('preparing','dispatched') AND x.lease_until>now()) THEN RETURN NULL; END IF;
 UPDATE clause_jobs SET state=CASE WHEN state='scheduled' THEN 'preparing' ELSE state END,
 reconciliation_attempts=CASE WHEN state IN ('uncertain','accepted') THEN reconciliation_attempts+1 ELSE reconciliation_attempts END,
 owner=p_owner,lease_until=now()+interval '60 seconds',updated_at=now() WHERE id=j.id RETURNING * INTO j;
 RETURN to_jsonb(j);
END $$;
CREATE OR REPLACE FUNCTION public.clause_touch(p_id text,p_owner text) RETURNS boolean
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 IF NOT clause_guard(p_id,p_owner) THEN RETURN false; END IF;
 UPDATE clause_jobs SET lease_until=now()+interval '60 seconds' WHERE id=p_id;RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.clause_dispatch(p_id text,p_owner text,p_facts jsonb) RETURNS boolean
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j clause_jobs; money numeric; slots integer; spend numeric;
BEGIN
 SELECT * INTO j FROM clause_jobs WHERE id=p_id;PERFORM clause_team_lock(j.context);
 IF j.kind='scheduled' AND (NOT clause_guard(p_id,p_owner) OR NOT EXISTS(SELECT 1 FROM clause_authorizations WHERE account_id=j.account_id AND enabled)) THEN RETURN false; END IF;
 IF j.state<>'preparing' OR j.expires_at<now() THEN RETURN false; END IF;
 PERFORM clause_check_facts(j.context,p_facts);PERFORM clause_reconcile_reservations(j.context,p_facts);
 SELECT coalesce(sum(reserved_amount),0),coalesce(sum(reserved_slot),0) INTO money,slots FROM clause_jobs
 WHERE id<>p_id AND account_id=j.account_id AND clause_same_team(context,j.context)
 AND state IN ('scheduled','preparing','dispatched','uncertain','accepted');
 spend:=CASE WHEN j.kind='scheduled' THEN (p_facts->'player'->>'price')::numeric ELSE j.reserved_amount END;
 IF spend IS NULL OR spend<=0 AND j.mode<>'modify' THEN RETURN false; END IF;
 IF (j.mode<>'modify' AND (p_facts->'roster'->>'effective_count')::integer+(p_facts->'outstanding'->>'count')::integer+slots+j.reserved_slot
  >(p_facts->'roster'->>'cap')::integer)
 OR (spend>0 AND spend+money>(p_facts->'funds'->>'spendable_budget')::numeric)
 OR (CASE WHEN j.kind='scheduled' THEN spend ELSE j.max_price END)>(p_facts->'funds'->>'api_bid_limit')::numeric THEN RETURN false; END IF;
 IF j.kind='scheduled' AND (j.opens_at>now() OR p_facts->'player'->>'owner_id' IS DISTINCT FROM j.original_owner
 OR p_facts->'player'->>'transferred' IS DISTINCT FROM 'false'
 OR (p_facts->'player'->>'price')::numeric IS NULL OR (p_facts->'player'->>'price')::numeric>j.max_price
 OR (p_facts->'player'->>'opens_at')::timestamptz>now()) THEN RETURN false; END IF;
 UPDATE clause_jobs SET state='dispatched',dispatched_at=now(),attempts=attempts+1,
 actual_price=CASE WHEN kind='scheduled' THEN (p_facts->'player'->>'price')::numeric ELSE max_price END,
 lease_until=now()+interval '60 seconds',updated_at=now() WHERE id=p_id AND state='preparing';
 IF NOT FOUND THEN RETURN false; END IF;
 INSERT INTO clause_attempts(job_id,attempt) SELECT id,attempts FROM clause_jobs WHERE id=p_id;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.clause_settle(p_id text,p_owner text,p_state text,p_code text,p_due timestamptz DEFAULT NULL,p_open timestamptz DEFAULT NULL) RETURNS boolean
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j clause_jobs;
BEGIN
 SELECT * INTO j FROM clause_jobs WHERE id=p_id FOR UPDATE;
 IF j.kind='scheduled' AND j.owner IS DISTINCT FROM p_owner THEN RETURN false; END IF;
 IF j.state NOT IN ('preparing','dispatched','uncertain','accepted') OR p_state NOT IN ('scheduled','uncertain','accepted','succeeded','failed','cancelled','expired')
 OR p_code !~ '^[a-zA-Z0-9_.:]{0,160}$' THEN RETURN false; END IF;
 -- Only a proven rejection may return a dispatched job to the queue.
 IF j.state='dispatched' AND p_state='scheduled' AND p_code NOT LIKE 'closed_verified:%' THEN RETURN false; END IF;
 UPDATE clause_attempts SET result_code=p_code,finished_at=now() WHERE job_id=p_id AND attempt=j.attempts AND finished_at IS NULL;
 UPDATE clause_jobs SET state=p_state,result_code=p_code,owner=NULL,lease_until=NULL,
 due_at=coalesce(p_due,now()+interval '30 seconds'),opens_at=coalesce(p_open,opens_at),
 expires_at=CASE WHEN p_open IS NULL THEN expires_at ELSE p_open+interval '5 minutes' END,
 reserved_amount=CASE WHEN p_state IN ('succeeded','failed','cancelled','expired') THEN 0 ELSE reserved_amount END,
 reserved_slot=CASE WHEN p_state IN ('succeeded','failed','cancelled','expired') THEN 0 ELSE reserved_slot END,
 finished_at=CASE WHEN p_state IN ('accepted','succeeded','failed','cancelled','expired') THEN now() ELSE finished_at END,
 acknowledged_at=CASE WHEN j.state IS DISTINCT FROM p_state THEN NULL ELSE acknowledged_at END,updated_at=now() WHERE id=p_id;
 PERFORM clause_forget_if_idle(j.account_id);
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.clause_write_fact(p_id text,p_owner text,
 p_table text,p_payload jsonb,p_conflict text,p_ignore boolean,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;cols text;conflicts text;updates text;clause text;field text;head text;j clause_jobs;p_account text;
BEGIN
 IF NOT clause_guard(p_id,p_owner) THEN RETURN false; END IF;
 SELECT * INTO j FROM clause_jobs WHERE id=p_id; p_account:=j.account_id;
 IF p_table<>ALL(ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history',
 'market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations',
 'market_observations','player_match_observations','league_rule_snapshots','player_round_history_checks',
 'rival_finance_evidence','complete_history_baselines','league_context_observations','player_membership_observations']) THEN RAISE EXCEPTION 'Invalid fact table'; END IF;
 -- Match PostgREST's default merge identity for mutable source catalogs.
 IF p_conflict IS NULL AND p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
  p_conflict:='id';
 END IF;
 IF p_observed IS NULL OR p_observed>now()+interval '60 seconds' THEN RAISE EXCEPTION 'Invalid source time'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
  IF jsonb_typeof(row_data)<>'object' OR octet_length(row_data::text)>1048576 THEN RAISE EXCEPTION 'Invalid fact row'; END IF;
  IF row_data ? 'account_id' AND row_data->>'account_id' IS DISTINCT FROM p_account THEN RAISE EXCEPTION 'Foreign fact account'; END IF;
  IF row_data ? 'championship_id' AND row_data->>'championship_id' IS DISTINCT FROM j.context->>'championship_id'
     THEN RAISE EXCEPTION 'Foreign fact league'; END IF;
  FOR field IN SELECT jsonb_object_keys(row_data) LOOP
   IF field ~* '(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)' OR NOT EXISTS(
    SELECT 1 FROM pg_attribute WHERE attrelid=('public.'||p_table)::regclass AND attname=field AND attnum>0 AND NOT attisdropped)
    THEN RAISE EXCEPTION 'Invalid fact field'; END IF;
  END LOOP;
  IF p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
   head:=NULL;
   IF coalesce(row_data->>'id','')='' THEN RAISE EXCEPTION 'Missing fact identity'; END IF;
   INSERT INTO worker_fact_heads(table_name,entity_id,observed_at) VALUES(p_table,row_data->>'id',p_observed)
   ON CONFLICT(table_name,entity_id) DO UPDATE SET observed_at=excluded.observed_at
   WHERE worker_fact_heads.observed_at<=excluded.observed_at RETURNING entity_id INTO head;
   IF head IS NULL THEN CONTINUE; END IF;
  END IF;
  SELECT string_agg(format('%I',key),',' ORDER BY key),string_agg(format('%I=excluded.%I',key,key),',' ORDER BY key)
  INTO cols,updates FROM jsonb_object_keys(row_data) AS key;
  clause:='';
  IF p_conflict IS NOT NULL THEN
   IF p_conflict !~ '^[a-z_]+(,[a-z_]+)*$' THEN RAISE EXCEPTION 'Invalid fact conflict'; END IF;
   SELECT string_agg(format('%I',v),',') INTO conflicts FROM unnest(string_to_array(p_conflict,',')) AS v;
   clause:=format(' ON CONFLICT (%s) DO %s',conflicts,CASE WHEN p_ignore THEN 'NOTHING' ELSE 'UPDATE SET '||updates END);
  END IF;
  EXECUTE format('INSERT INTO public.%I (%s) SELECT %s FROM jsonb_populate_record(NULL::public.%I,$1)%s',p_table,cols,cols,p_table,clause) USING row_data;
 END LOOP;
 RETURN true;
END $$;
REVOKE ALL ON FUNCTION public.clause_write_fact(text,text,text,jsonb,text,boolean,timestamptz) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.clause_write_fact(text,text,text,jsonb,text,boolean,timestamptz) TO service_role;


CREATE OR REPLACE FUNCTION public.clause_save_evidence(p_id text,p_owner text,p_key text,p_payload jsonb,p_observed timestamptz,p_until timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j clause_jobs;oldest text;
BEGIN
 IF NOT clause_guard(p_id,p_owner) THEN RETURN false; END IF;
 SELECT * INTO j FROM clause_jobs WHERE id=p_id;
 IF p_key !~ '^[a-f0-9]{64}$' OR p_observed IS NULL OR p_observed>now()+interval '2 seconds'
 OR p_until IS NULL OR p_until<p_observed OR p_until>now()+interval '1 day' OR octet_length(p_payload::text)>16777216
 THEN RAISE EXCEPTION 'clause_invalid_evidence'; END IF;
 PERFORM pg_advisory_xact_lock(hashtextextended('clause_evidence:'||j.account_id,0));
 INSERT INTO clause_evidence(account_id,evidence_key,context,payload,payload_bytes,observed_at,valid_until,complete)
 VALUES(j.account_id,p_key,j.context,p_payload,octet_length(p_payload::text),p_observed,p_until,true)
 ON CONFLICT(account_id,evidence_key) DO UPDATE SET context=excluded.context,payload=excluded.payload,payload_bytes=excluded.payload_bytes,
 observed_at=excluded.observed_at,valid_until=excluded.valid_until,complete=true;
 LOOP
  EXIT WHEN (SELECT count(*)<=256 AND coalesce(sum(payload_bytes),0)<=33554432 FROM clause_evidence WHERE account_id=j.account_id);
  SELECT evidence_key INTO oldest FROM clause_evidence WHERE account_id=j.account_id ORDER BY observed_at,evidence_key LIMIT 1;
  DELETE FROM clause_evidence WHERE account_id=j.account_id AND evidence_key=oldest;
 END LOOP;
 RETURN EXISTS(SELECT 1 FROM clause_evidence WHERE account_id=j.account_id AND evidence_key=p_key);
END $$;
CREATE OR REPLACE FUNCTION public.clause_cleanup() RETURNS void LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 UPDATE clause_jobs SET state='expired',result_code='opening_window_expired',reserved_amount=0,reserved_slot=0,
 finished_at=now(),updated_at=now(),owner=NULL,lease_until=NULL
 WHERE kind='scheduled' AND state IN ('scheduled','preparing') AND expires_at<now();
 UPDATE clause_authorizations a SET encrypted_token=NULL,credential_id=NULL,enabled=false,updated_at=now()
 WHERE encrypted_token IS NOT NULL AND NOT EXISTS(SELECT 1 FROM clause_jobs j WHERE j.account_id=a.account_id
 AND j.kind='scheduled' AND j.state IN ('scheduled','preparing','dispatched','uncertain','accepted'));
 DELETE FROM clause_evidence WHERE valid_until<now()-interval '1 day';
 DELETE FROM clause_attempts WHERE job_id IN (SELECT id FROM clause_jobs WHERE acknowledged_at<now()-interval '90 days' AND state IN ('succeeded','failed','cancelled','expired'));
 DELETE FROM clause_jobs WHERE acknowledged_at<now()-interval '90 days' AND state IN ('succeeded','failed','cancelled','expired');
 DELETE FROM clause_attempts WHERE job_id IN (SELECT id FROM clause_jobs WHERE kind='manual' AND finished_at<now()-interval '7 days' AND state IN ('succeeded','failed','cancelled','expired'));
 DELETE FROM clause_jobs WHERE kind='manual' AND finished_at<now()-interval '7 days' AND state IN ('succeeded','failed','cancelled','expired');
END $$;


CREATE OR REPLACE FUNCTION public.clause_forget_if_idle(p_account text) RETURNS void
 LANGUAGE sql SECURITY INVOKER SET search_path=public,pg_temp AS $$
 UPDATE clause_authorizations a SET encrypted_token=NULL,credential_id=NULL,enabled=false,updated_at=now()
 WHERE account_id=p_account AND encrypted_token IS NOT NULL AND NOT EXISTS(SELECT 1 FROM clause_jobs j
 WHERE j.account_id=a.account_id AND j.kind='scheduled' AND j.state IN ('scheduled','preparing','dispatched','uncertain','accepted'));
$$;
CREATE OR REPLACE FUNCTION public.clause_publish(p_id text,p_owner text,p_descriptor jsonb,p_manifest jsonb) RETURNS boolean
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j clause_jobs;k text:=p_descriptor->>'resource_key';f text;
BEGIN
 IF NOT clause_guard(p_id,p_owner) THEN RETURN false; END IF;
 SELECT * INTO j FROM clause_jobs WHERE id=p_id;
 IF NOT EXISTS(SELECT 1 FROM worker_accounts WHERE account_id=j.account_id) THEN RETURN true; END IF;
 IF k !~ '^[a-f0-9]{64}$' OR p_descriptor->'context'->>'account_id' IS DISTINCT FROM j.account_id
 OR p_descriptor->>'handler' !~ '^(get_|read_)[a-z0-9_]+$'
 OR p_manifest->'context' IS DISTINCT FROM p_descriptor->'context' THEN RAISE EXCEPTION 'clause_publication_context'; END IF;
 IF coalesce(p_descriptor->'context'->>'championship_id','')<>'' THEN
  FOREACH f IN ARRAY ARRAY['championship_id','competition_id','season','scoring_version'] LOOP
   IF coalesce(p_descriptor->'context'->>f,'unknown') NOT IN ('','unknown') AND
   p_descriptor->'context'->>f IS DISTINCT FROM j.context->>f THEN RAISE EXCEPTION 'clause_publication_context'; END IF;
  END LOOP;
 END IF;
 IF (p_manifest->>'observed_at')::timestamptz>now()+interval '2 seconds'
 OR (p_manifest->>'checked_at')::timestamptz>(p_manifest->>'observed_at')::timestamptz
 OR (SELECT count(*) FROM worker_chunks WHERE account_id=j.account_id AND resource_key=k AND version=(p_manifest->>'version')::uuid)
 IS DISTINCT FROM (p_manifest->>'parts')::integer THEN RAISE EXCEPTION 'clause_publication_incomplete'; END IF;
 INSERT INTO worker_snapshots(account_id,resource_key,context,handler,version,observed_at,checked_at,valid_until,completeness,status,json_bytes,sha256,parts)
 VALUES(j.account_id,k,p_descriptor->'context',p_descriptor->>'handler',(p_manifest->>'version')::uuid,
 (p_manifest->>'observed_at')::timestamptz,(p_manifest->>'checked_at')::timestamptz,(p_manifest->>'valid_until')::timestamptz,
 p_manifest->>'completeness',p_manifest->>'status',(p_manifest->>'json_bytes')::integer,p_manifest->>'sha256',(p_manifest->>'parts')::integer)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET context=excluded.context,handler=excluded.handler,version=excluded.version,
 observed_at=excluded.observed_at,checked_at=excluded.checked_at,valid_until=excluded.valid_until,completeness=excluded.completeness,
 status=excluded.status,json_bytes=excluded.json_bytes,sha256=excluded.sha256,parts=excluded.parts
 WHERE worker_snapshots.observed_at<=excluded.observed_at;
 RETURN true;
END $$;

-- Reuse already-acquired factual summaries; never poll distant scheduled jobs.
CREATE OR REPLACE FUNCTION public.clause_observe(p_account text,p_key text,p_owner text,p_generation bigint,p_context jsonb,p_player jsonb,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE source_job worker_jobs;f text;a text;
BEGIN
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN false; END IF;
 SELECT * INTO source_job FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key;
 IF p_context->>'account_id' IS DISTINCT FROM p_account OR p_observed IS NULL OR p_observed>now()+interval '2 seconds'
 OR coalesce(p_player->>'id','')='' THEN RETURN false; END IF;
 FOREACH f IN ARRAY ARRAY['championship_id','competition_id','season','scoring_version'] LOOP
  IF coalesce(p_context->>f,'unknown') IN ('','unknown') OR p_context->>f IS DISTINCT FROM source_job.descriptor->'context'->>f THEN RETURN false; END IF;
 END LOOP;
 -- An incomplete summary is not evidence of an owner change, zero clause or unlock.
 IF p_player->>'owner_verified' IS DISTINCT FROM 'true' OR p_player->>'owner_id' IS NULL
 OR p_player->>'transferred' IS NULL OR p_player->>'transferred' NOT IN ('true','false')
 OR (p_player->>'price')::numeric IS NULL OR (p_player->>'price')::numeric<=0
 OR p_player->>'opens_at' IS NULL THEN RETURN false; END IF;
 FOR a IN
  UPDATE clause_jobs j SET
   state=CASE WHEN p_player->>'owner_id' IS DISTINCT FROM j.original_owner OR p_player->>'transferred'='true'
      OR (p_player->>'price')::numeric>j.max_price THEN 'cancelled' ELSE state END,
   result_code=CASE WHEN p_player->>'owner_id' IS DISTINCT FROM j.original_owner OR p_player->>'transferred'='true' THEN 'ownership_or_transfer_changed'
      WHEN (p_player->>'price')::numeric>j.max_price THEN 'price_exceeds_authorized_cap' ELSE result_code END,
   reserved_amount=CASE WHEN p_player->>'owner_id' IS DISTINCT FROM j.original_owner OR p_player->>'transferred'='true'
      OR (p_player->>'price')::numeric>j.max_price THEN 0 ELSE reserved_amount END,
   reserved_slot=CASE WHEN p_player->>'owner_id' IS DISTINCT FROM j.original_owner OR p_player->>'transferred'='true'
      OR (p_player->>'price')::numeric>j.max_price THEN 0 ELSE reserved_slot END,
   opens_at=(p_player->>'opens_at')::timestamptz,
   due_at=(p_player->>'opens_at')::timestamptz-interval '10 seconds',expires_at=(p_player->>'opens_at')::timestamptz+interval '5 minutes',
   player_observed_at=p_observed,updated_at=now(),
   finished_at=CASE WHEN p_player->>'owner_id' IS DISTINCT FROM j.original_owner OR p_player->>'transferred'='true'
      OR (p_player->>'price')::numeric>j.max_price THEN now() ELSE finished_at END
  WHERE j.account_id=p_account AND j.kind='scheduled' AND j.state IN ('scheduled','preparing')
  AND j.context->>'championship_id'=p_context->>'championship_id' AND j.context->>'competition_id'=p_context->>'competition_id'
  AND j.context->>'season'=p_context->>'season' AND j.context->>'scoring_version'=p_context->>'scoring_version'
  AND j.player_id=p_player->>'id' AND p_observed>j.player_observed_at
  RETURNING j.account_id
 LOOP PERFORM clause_forget_if_idle(a); END LOOP;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.clause_observe_transfer() RETURNS trigger
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a text;
BEGIN
 IF NEW.provenance NOT IN ('futmondo_pressroom','futmondo_locker') OR NEW.season='unknown' OR NEW.competition_id='unknown'
 OR NEW.transaction_date IS NULL THEN RETURN NEW; END IF;
 FOR a IN
  UPDATE clause_jobs j SET state='cancelled',result_code='another_buyer_confirmed',reserved_amount=0,reserved_slot=0,
   finished_at=now(),updated_at=now()
  WHERE j.kind='scheduled' AND j.state IN ('scheduled','preparing') AND j.player_id=NEW.player_id
  AND j.context->>'championship_id'=NEW.championship_id AND j.context->>'competition_id'=NEW.competition_id
  AND j.context->>'season'=NEW.season AND coalesce(NEW.buyer_team_id,'')<>j.context->>'user_team_id'
  AND NEW.transaction_date>j.created_at RETURNING j.account_id
 LOOP PERFORM clause_forget_if_idle(a); END LOOP;
 RETURN NEW;
END $$;
CREATE INDEX IF NOT EXISTS clause_jobs_transfer_guard ON public.clause_jobs
 ((context->>'championship_id'),(context->>'competition_id'),(context->>'season'),player_id)
 WHERE kind='scheduled' AND state IN ('scheduled','preparing');
DROP TRIGGER IF EXISTS clause_observed_transfer ON public.market_transactions;
CREATE TRIGGER clause_observed_transfer AFTER INSERT OR UPDATE ON public.market_transactions
 FOR EACH ROW EXECUTE FUNCTION public.clause_observe_transfer();

CREATE OR REPLACE FUNCTION public.clause_retire_context(p_context jsonb,p_observed timestamptz) RETURNS integer
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE n integer;f text;
BEGIN
 FOREACH f IN ARRAY ARRAY['account_id','championship_id','competition_id','season','scoring_version'] LOOP
  IF coalesce(p_context->>f,'unknown') IN ('','unknown') THEN RETURN 0; END IF;
 END LOOP;
 IF p_observed IS NULL OR p_observed>now()+interval '2 seconds' THEN RETURN 0; END IF;
 UPDATE clause_jobs SET state='cancelled',result_code='context_superseded',reserved_amount=0,reserved_slot=0,
 finished_at=now(),updated_at=now()
 WHERE account_id=p_context->>'account_id' AND context->>'championship_id'=p_context->>'championship_id'
 AND kind='scheduled' AND state IN ('scheduled','preparing') AND player_observed_at<p_observed
 AND (context->>'competition_id' IS DISTINCT FROM p_context->>'competition_id' OR context->>'season' IS DISTINCT FROM p_context->>'season'
 OR context->>'scoring_version' IS DISTINCT FROM p_context->>'scoring_version');
 GET DIAGNOSTICS n=ROW_COUNT;
 PERFORM clause_forget_if_idle(p_context->>'account_id');RETURN n;
END $$;

DO $$ DECLARE t text; f record; BEGIN
 FOREACH t IN ARRAY ARRAY['clause_authorizations','clause_jobs','clause_attempts','clause_evidence'] LOOP
  EXECUTE format('ALTER TABLE public.%I ENABLE ROW LEVEL SECURITY',t);
  EXECUTE format('REVOKE ALL ON public.%I FROM PUBLIC,anon,authenticated',t);
  EXECUTE format('GRANT SELECT,INSERT,UPDATE,DELETE ON public.%I TO service_role',t);
 END LOOP;
 FOR f IN SELECT oid::regprocedure signature FROM pg_proc WHERE pronamespace='public'::regnamespace AND proname LIKE 'clause_%' LOOP
  EXECUTE format('REVOKE ALL ON FUNCTION %s FROM PUBLIC,anon,authenticated',f.signature);
  EXECUTE format('GRANT EXECUTE ON FUNCTION %s TO service_role',f.signature);
 END LOOP;
END $$;
COMMIT;

-- Automatic synchronization; display reads never own acquisition.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_bootstrap(p_account text)
RETURNS jsonb LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT public.worker_read(p_account,jsonb_build_object(d->>'resource_key',''),jsonb_build_object(d->>'resource_key',d))
 || jsonb_build_object('preferred_league',(SELECT jsonb_build_object('championship_id',championship_id,'selected_at',selected_at)
 FROM public.user_league_preferences WHERE user_id=p_account))
 FROM (SELECT public.worker_account_descriptor(p_account) d) descriptor;
$$;
CREATE OR REPLACE FUNCTION public.worker_connect(p_account text,p_token text,p_credential text,p_generation bigint,p_timezone text DEFAULT 'UTC')
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;
BEGIN
 IF p_account IS NULL OR length(p_account) NOT BETWEEN 1 AND 256 OR p_token IS NULL OR length(p_token) NOT BETWEEN 1 AND 65536
 OR p_credential IS NULL OR length(p_credential) NOT BETWEEN 1 AND 128 OR p_generation IS NULL OR p_generation<0 THEN RAISE EXCEPTION 'Invalid connection'; END IF;
 IF NOT EXISTS(SELECT 1 FROM pg_timezone_names WHERE name=p_timezone) THEN RAISE EXCEPTION 'Invalid timezone'; END IF;
 IF p_generation=0 THEN
  INSERT INTO worker_accounts(account_id,enabled,encrypted_token,credential_id,timezone,quiet_start,quiet_end)
  VALUES(p_account,true,p_token,p_credential,p_timezone,0,0) ON CONFLICT DO NOTHING;
 END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR UPDATE;
 IF a.account_id IS NULL OR (a.generation<>p_generation AND NOT(p_generation=0 AND a.generation=1 AND a.enabled)) THEN RETURN NULL; END IF;
 -- Token rotation is not authorization revocation. Preserve every running job.
 UPDATE worker_accounts SET enabled=true,encrypted_token=p_token,credential_id=p_credential,
  auth_status='active',quiet_start=0,quiet_end=0,updated_at=now() WHERE account_id=p_account RETURNING * INTO a;
 UPDATE worker_jobs SET due_at=least(due_at,now()),last_error=NULL,attempts=0
 WHERE account_id=p_account AND generation=a.generation AND owner IS NULL AND last_error='source_authentication';
 RETURN to_jsonb(a)-'encrypted_token'-'last_dispatched'-'verified_leagues';
END $$;
CREATE OR REPLACE FUNCTION public.worker_preferences(p_account text,p_generation bigint,p_excluded jsonb)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;
BEGIN
 IF jsonb_typeof(p_excluded) IS DISTINCT FROM 'array' OR octet_length(p_excluded::text)>65536 THEN RAISE EXCEPTION 'Invalid leagues'; END IF;
 IF EXISTS(SELECT 1 FROM jsonb_array_elements(p_excluded) v WHERE jsonb_typeof(v)<>'string') THEN RAISE EXCEPTION 'Invalid league'; END IF;
 UPDATE worker_accounts SET excluded_leagues=p_excluded,quiet_start=0,quiet_end=0,updated_at=now()
 WHERE account_id=p_account AND generation=p_generation RETURNING * INTO a;
 IF a.account_id IS NULL THEN RETURN NULL; END IF;
 DELETE FROM worker_jobs WHERE account_id=p_account AND p_excluded ? (descriptor->'context'->>'championship_id');
 RETURN to_jsonb(a)-'encrypted_token'-'last_dispatched'-'verified_leagues';
END $$;
CREATE OR REPLACE FUNCTION public.worker_disconnect(p_account text,p_generation bigint)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;
BEGIN
 UPDATE worker_accounts SET enabled=false,encrypted_token=NULL,credential_id=NULL,generation=generation+1,updated_at=now()
 WHERE account_id=p_account AND generation=p_generation RETURNING * INTO a;
 IF a.account_id IS NULL THEN RETURN NULL; END IF;
 DELETE FROM worker_jobs WHERE account_id=p_account;
 RETURN to_jsonb(a)-'encrypted_token'-'last_dispatched'-'verified_leagues';
END $$;
-- Old images can renew safely during rollout. A delayed renewal cannot re-enable revocation.
CREATE OR REPLACE FUNCTION public.worker_renew(p_account text,p_token text,p_credential text DEFAULT NULL)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account AND enabled FOR UPDATE;
 IF a.account_id IS NULL THEN RETURN NULL; END IF;
 RETURN public.worker_connect(p_account,p_token,p_credential,a.generation,a.timezone);
END $$;
CREATE OR REPLACE FUNCTION public.worker_authorize(p_account text,p_enabled boolean,p_token text DEFAULT NULL,
 p_timezone text DEFAULT 'UTC',p_start integer DEFAULT 0,p_end integer DEFAULT 7,p_excluded jsonb DEFAULT '[]',p_credential text DEFAULT NULL)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;result jsonb;
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR UPDATE;
 IF NOT p_enabled THEN RETURN public.worker_disconnect(p_account,a.generation); END IF;
 result:=public.worker_connect(p_account,p_token,p_credential,coalesce(a.generation,0),p_timezone);
 IF result IS NULL THEN RETURN NULL; END IF;
 RETURN public.worker_preferences(p_account,(result->>'generation')::bigint,p_excluded);
END $$;
CREATE OR REPLACE FUNCTION public.worker_prepare_source(p_account text,p_key text,p_owner text,p_generation bigint,p_request text)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;j worker_jobs;
BEGIN
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT public.worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN NULL; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key;
 IF a.excluded_leagues ? (j.descriptor->'context'->>'championship_id') THEN RETURN NULL; END IF;
 RETURN jsonb_build_object('account',to_jsonb(a),'checkpoint',(SELECT response FROM worker_checkpoints
 WHERE account_id=p_account AND resource_key=p_key AND run_id=j.run_id AND request_key=p_request));
END $$;
-- Already-guarded writes do not need a separate HTTP guard before this operation.
CREATE OR REPLACE FUNCTION public.worker_guard(p_account text,p_key text,p_owner text,p_generation bigint,p_checkpoint jsonb DEFAULT NULL)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 UPDATE worker_jobs j SET lease_until=now()+interval '60 seconds',checkpoint=coalesce(p_checkpoint,j.checkpoint)
 FROM worker_accounts a WHERE j.account_id=p_account AND j.resource_key=p_key AND j.owner=p_owner
 AND j.lease_until>now() AND a.account_id=j.account_id AND a.enabled AND a.auth_status='active'
 AND a.generation=p_generation AND j.generation=p_generation
 AND NOT(a.excluded_leagues ? (j.descriptor->'context'->>'championship_id'))
 AND public.worker_finance_context_matches(j.descriptor,a.verified_leagues->(j.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=j.descriptor->'context'->>'championship_id')
 AND EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now());
 RETURN FOUND;
END $$;
CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;candidate worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 FOR candidate IN
 WITH dispatched AS MATERIALIZED (
  SELECT account_id,descriptor->>'handler' handler,max(started_at) served_at FROM worker_jobs GROUP BY 1,2)
 SELECT q.* FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 JOIN dispatched d ON d.account_id=q.account_id AND d.handler=q.descriptor->>'handler'
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND (q.owner IS NULL OR q.lease_until<now())
 AND (NOT p_foreground OR q.descriptor->>'handler' NOT IN
   ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot'))
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.checked_at IS NULL OR q.checked_at + make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE 0 END)<=now())
 -- The short lane prefers core observations, then helps other short reads. The other lane gives each due
 -- query family a turn, so a recurring minute job or 527 player jobs cannot
 -- indefinitely exclude catalogs, history or accounting. One-lane installs
 -- retain the same family fairness across core and background work.
 ORDER BY CASE WHEN p_foreground AND (public.worker_request_priority(q.descriptor->>'handler')>=9 OR q.descriptor->>'handler'='get_clause_transfer_summary') THEN 0 ELSE 1 END,
 d.served_at NULLS FIRST,a.last_dispatched NULLS FIRST,
 CASE WHEN p_foreground AND q.interval_seconds<=60 THEN 0 ELSE 1 END,q.due_at,q.account_id,q.resource_key
 LOOP
 IF NOT public.worker_finance_context_matches(candidate.descriptor,(SELECT verified_leagues->(candidate.descriptor->'context'->>'championship_id') FROM worker_accounts WHERE account_id=candidate.account_id))
 OR public.worker_has_resolved_peer(candidate.account_id,candidate.descriptor) THEN CONTINUE; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=candidate.account_id AND resource_key=candidate.resource_key
 AND generation=candidate.generation AND descriptor=candidate.descriptor AND due_at<=now() AND (owner IS NULL OR lease_until<now()) FOR UPDATE SKIP LOCKED;
 IF j.account_id IS NULL THEN CONTINUE; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
 END LOOP;
 RETURN NULL;
END $$;
ALTER TABLE public.worker_accounts ALTER COLUMN quiet_end SET DEFAULT 0;
UPDATE public.worker_accounts SET quiet_start=0,quiet_end=0 WHERE enabled AND (quiet_start<>0 OR quiet_end<>0);
REVOKE ALL ON FUNCTION public.worker_bootstrap(text),public.worker_connect(text,text,text,bigint,text),
 public.worker_preferences(text,bigint,jsonb),public.worker_disconnect(text,bigint),
 public.worker_prepare_source(text,text,text,bigint,text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_bootstrap(text),public.worker_connect(text,text,text,bigint,text),
 public.worker_preferences(text,bigint,jsonb),public.worker_disconnect(text,bigint),
 public.worker_prepare_source(text,text,text,bigint,text) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Worker-owned cadence, durable login refresh, and combined maintenance.
BEGIN;
CREATE TABLE public.worker_schedule_policy(id integer PRIMARY KEY CHECK(id=1),base_interval integer NOT NULL CHECK(base_interval>0));
INSERT INTO public.worker_schedule_policy VALUES(1,1800);
ALTER TABLE public.worker_schedule_policy ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.worker_schedule_policy FROM PUBLIC,anon,authenticated;
GRANT ALL ON public.worker_schedule_policy TO service_role;
ALTER TABLE public.worker_jobs DROP CONSTRAINT worker_jobs_interval_seconds_check;
ALTER TABLE public.worker_jobs ADD CHECK(interval_seconds>=15);
ALTER TABLE public.worker_jobs ADD COLUMN native_interval_seconds integer;
UPDATE public.worker_jobs SET native_interval_seconds=interval_seconds;
ALTER TABLE public.worker_jobs ALTER COLUMN native_interval_seconds SET NOT NULL;
ALTER TABLE public.worker_accounts ADD COLUMN last_login_refresh timestamptz;
CREATE FUNCTION public.worker_interval_floor() RETURNS trigger LANGUAGE plpgsql SET search_path=public,pg_temp AS $$
DECLARE base integer;
BEGIN
 SELECT base_interval INTO base FROM worker_schedule_policy WHERE id=1;
 IF TG_OP='INSERT' THEN NEW.native_interval_seconds:=NEW.interval_seconds;
 ELSIF NEW.native_interval_seconds IS NOT DISTINCT FROM OLD.native_interval_seconds AND NEW.interval_seconds<>OLD.interval_seconds AND NEW.interval_seconds<>greatest(OLD.native_interval_seconds,base) THEN
 NEW.native_interval_seconds:=NEW.interval_seconds;
 END IF;
 NEW.interval_seconds:=greatest(NEW.native_interval_seconds,base);
 RETURN NEW;
END $$;
CREATE TRIGGER worker_interval_floor BEFORE INSERT OR UPDATE OF interval_seconds ON public.worker_jobs FOR EACH ROW EXECUTE FUNCTION public.worker_interval_floor();
CREATE OR REPLACE FUNCTION public.worker_next_refresh_due(p_handler text,p_interval integer,p_valid_until timestamptz,p_started timestamptz,p_now timestamptz DEFAULT now())
RETURNS timestamptz LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT p_now+make_interval(secs=>greatest(p_interval,(SELECT base_interval FROM worker_schedule_policy WHERE id=1)));
$$;
CREATE FUNCTION public.worker_login_refresh(p_account text) RETURNS void LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 UPDATE worker_accounts SET last_login_refresh=now() WHERE account_id=p_account AND enabled AND auth_status='active'
 AND (last_login_refresh IS NULL OR last_login_refresh<=now()-interval '5 minutes');
 IF NOT FOUND THEN RETURN; END IF;
 UPDATE worker_jobs j SET due_at=least(j.due_at,now()),priority=greatest(j.priority,10)
 FROM worker_accounts a WHERE j.account_id=p_account AND a.account_id=j.account_id AND j.generation=a.generation
 AND j.owner IS NULL AND j.last_error IS NULL
 AND NOT(a.excluded_leagues ? coalesce(j.descriptor->'context'->>'championship_id',''))
 AND NOT EXISTS(SELECT 1 FROM blocked_leagues b WHERE b.championship_id=j.descriptor->'context'->>'championship_id')
 AND (j.native_interval_seconds<=300 AND j.descriptor->>'handler' NOT IN ('get_player_full_profile','get_player_matches','get_player_summary'));
END $$;
CREATE OR REPLACE FUNCTION public.worker_connect(p_account text,p_token text,p_credential text,p_generation bigint,p_timezone text DEFAULT 'UTC')
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;
BEGIN
 IF p_account IS NULL OR length(p_account) NOT BETWEEN 1 AND 256 OR p_token IS NULL OR length(p_token) NOT BETWEEN 1 AND 65536
 OR p_credential IS NULL OR length(p_credential) NOT BETWEEN 1 AND 128 OR p_generation IS NULL OR p_generation<0 THEN RAISE EXCEPTION 'Invalid connection'; END IF;
 IF NOT EXISTS(SELECT 1 FROM pg_timezone_names WHERE name=p_timezone) THEN RAISE EXCEPTION 'Invalid timezone'; END IF;
 IF p_generation=0 THEN
  INSERT INTO worker_accounts(account_id,enabled,encrypted_token,credential_id,timezone,quiet_start,quiet_end)
  VALUES(p_account,true,p_token,p_credential,p_timezone,0,0) ON CONFLICT DO NOTHING;
 END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR UPDATE;
 IF a.account_id IS NULL OR (a.generation<>p_generation AND NOT(p_generation=0 AND a.generation=1 AND a.enabled)) THEN RETURN NULL; END IF;
 -- Token rotation is not authorization revocation. Preserve every running job.
 UPDATE worker_accounts SET enabled=true,encrypted_token=p_token,credential_id=p_credential,
  auth_status='active',quiet_start=0,quiet_end=0,updated_at=now() WHERE account_id=p_account RETURNING * INTO a;
 UPDATE worker_jobs SET due_at=least(due_at,now()),last_error=NULL,attempts=0
 WHERE account_id=p_account AND generation=a.generation AND owner IS NULL AND last_error='source_authentication';
 PERFORM public.worker_login_refresh(p_account);
 RETURN to_jsonb(a)-'encrypted_token'-'last_dispatched'-'verified_leagues';
END $$;

CREATE OR REPLACE FUNCTION public.worker_maintenance(p_owner text,p_base_interval integer,p_requests bigint,p_jobs bigint) RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE elected boolean; admitted boolean; old_base integer;
BEGIN
 IF p_base_interval<60 THEN RAISE EXCEPTION 'Invalid worker base interval'; END IF;
 INSERT INTO worker_leader(id,owner,lease_until) VALUES(1,p_owner,now()+interval '180 seconds')
 ON CONFLICT(id) DO UPDATE SET owner=excluded.owner,lease_until=excluded.lease_until
 WHERE worker_leader.owner=p_owner OR worker_leader.lease_until<now();
 elected:=FOUND;
 IF elected THEN
 SELECT base_interval INTO old_base FROM worker_schedule_policy WHERE id=1 FOR UPDATE;
 IF old_base<>p_base_interval THEN
 UPDATE worker_schedule_policy SET base_interval=p_base_interval WHERE id=1;
 UPDATE worker_jobs SET interval_seconds=greatest(native_interval_seconds,p_base_interval),
 due_at=CASE WHEN owner IS NULL AND last_error IS NULL THEN now()+make_interval(secs=>1+mod(abs(hashtext(resource_key)::bigint),greatest(native_interval_seconds,p_base_interval))) ELSE due_at END
 WHERE interval_seconds IS DISTINCT FROM greatest(native_interval_seconds,p_base_interval);
 END IF;
 END IF;
 SELECT coalesce((SELECT NOT admin_only FROM application_access WHERE id='main'),false) INTO admitted;
 INSERT INTO worker_health(id,status,heartbeat,requests,jobs) VALUES(p_owner,CASE WHEN elected THEN 'running' ELSE 'standby' END,now(),p_requests,p_jobs)
 ON CONFLICT(id) DO UPDATE SET status=excluded.status,heartbeat=excluded.heartbeat,requests=excluded.requests,jobs=excluded.jobs;
 RETURN jsonb_build_object('leader',elected,'admitted',admitted);
END $$;
UPDATE worker_jobs SET interval_seconds=greatest(native_interval_seconds,1800),
 due_at=CASE WHEN owner IS NULL AND last_error IS NULL THEN now()+make_interval(secs=>1+mod(abs(hashtext(resource_key)::bigint),greatest(native_interval_seconds,1800))) ELSE due_at END;
REVOKE ALL ON FUNCTION public.worker_interval_floor(),public.worker_login_refresh(text),public.worker_maintenance(text,integer,bigint,bigint) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_interval_floor(),public.worker_login_refresh(text),public.worker_maintenance(text,integer,bigint,bigint) TO service_role;
CREATE OR REPLACE FUNCTION public.worker_enqueue(p_account text,p_descriptor jsonb,p_interval integer DEFAULT 60,p_priority integer DEFAULT 10)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;k text:=p_descriptor->>'resource_key';
BEGIN
 -- Browser processes from the previous image may still send the old default.
 IF p_descriptor->>'handler'='get_player_recent_points' AND p_interval=60 THEN p_interval:=300; END IF;
 IF p_descriptor->>'handler'='get_clause_transfer_summary' THEN p_interval:=300; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' THEN RETURN false; END IF;
 IF NOT public.worker_finance_context_matches(p_descriptor,a.verified_leagues->(p_descriptor->'context'->>'championship_id')) THEN RETURN false; END IF;
 IF EXISTS(SELECT 1 FROM public.blocked_leagues WHERE championship_id=p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF p_descriptor->'context'->>'account_id' IS DISTINCT FROM p_account OR (p_descriptor->>'handler') !~ '^(get_|read_|fm_worker_finances$)' THEN RAISE EXCEPTION 'Invalid descriptor'; END IF;
 IF a.excluded_leagues ? (p_descriptor->'context'->>'championship_id') THEN RETURN false; END IF;
 IF NOT EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k) AND
 (SELECT count(*) FROM worker_jobs WHERE account_id=p_account)>=10000 THEN RAISE EXCEPTION 'Worker job limit'; END IF;
 INSERT INTO worker_jobs(account_id,resource_key,descriptor,generation,interval_seconds,priority,base_priority)
 VALUES(p_account,k,p_descriptor,a.generation,p_interval,greatest(p_priority,CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END),CASE WHEN p_interval<=60 THEN 4 WHEN p_interval<=300 THEN 3 ELSE 1 END)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET
 due_at=CASE WHEN worker_jobs.owner IS NULL AND excluded.priority>=5 THEN least(worker_jobs.due_at,now())
  -- A newly observed roster/transfer can shorten an existing hourly summary
  -- cadence. Apply that cadence from its last completion instead of keeping
  -- the old hourly due date. Rediscovery at the same cadence is inert, and
  -- failed or running work retains its retry/lease schedule.
  WHEN worker_jobs.owner IS NULL AND worker_jobs.last_error IS NULL
   AND worker_jobs.checked_at IS NOT NULL AND excluded.interval_seconds<worker_jobs.interval_seconds
  THEN least(worker_jobs.due_at,worker_jobs.checked_at+make_interval(secs=>excluded.interval_seconds))
  ELSE worker_jobs.due_at END,
 requested_at=CASE WHEN excluded.priority>=5 THEN now() ELSE worker_jobs.requested_at END,priority=greatest(worker_jobs.priority,excluded.priority),base_priority=greatest(worker_jobs.base_priority,excluded.base_priority),native_interval_seconds=least(worker_jobs.native_interval_seconds,excluded.native_interval_seconds),interval_seconds=greatest(least(worker_jobs.native_interval_seconds,excluded.native_interval_seconds),(SELECT base_interval FROM worker_schedule_policy WHERE id=1));
 RETURN true;
END $$;

CREATE OR REPLACE FUNCTION public.worker_enqueue_batch(p_account text,p_owner text,p_generation bigint,p_descriptors jsonb)
RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;item jsonb;d jsonb;seconds integer;accepted integer:=0;
BEGIN
 IF jsonb_typeof(p_descriptors) IS DISTINCT FROM 'array' THEN RAISE EXCEPTION 'Invalid discovery batch'; END IF;
 IF jsonb_array_length(p_descriptors)>128 OR octet_length(p_descriptors::text)>1048576 THEN RAISE EXCEPTION 'Discovery batch limit'; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' OR a.generation<>p_generation
 OR NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 FOR item IN SELECT value FROM jsonb_array_elements(p_descriptors) LOOP
  d:=item-'interval_seconds';seconds:=coalesce((item->>'interval_seconds')::integer,300);
  IF jsonb_typeof(d) IS DISTINCT FROM 'object' OR d->'context'->>'account_id' IS DISTINCT FROM p_account
   OR coalesce(d->>'resource_key','') !~ '^[a-f0-9]{64}$'
   OR coalesce(d->>'handler','') !~ '^(get_|read_|fm_worker_finances$)' OR seconds NOT BETWEEN 15 AND 86400
  THEN RAISE EXCEPTION 'Invalid discovery descriptor'; END IF;
  IF a.excluded_leagues ? (d->'context'->>'championship_id')
   OR EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=d->'context'->>'championship_id')
   OR NOT worker_finance_context_matches(d,a.verified_leagues->(d->'context'->>'championship_id')) THEN CONTINUE; END IF;
  -- Routine rediscovery must not rewrite thousands of unchanged durable jobs.
  IF EXISTS(SELECT 1 FROM worker_jobs j WHERE j.account_id=p_account AND j.resource_key=d->>'resource_key'
   AND j.generation=p_generation AND j.descriptor=d AND j.native_interval_seconds<=seconds
   AND j.base_priority>=CASE WHEN seconds<=60 THEN 4 WHEN seconds<=300 THEN 3 ELSE 1 END) THEN
   accepted:=accepted+1;
  ELSIF worker_enqueue(p_account,d,seconds,0) THEN accepted:=accepted+1;
  END IF;
  -- Account-only endpoints used to inherit browser league scope / named empty
  -- arguments. Retire duplicate jobs only after the canonical replacement is
  -- durably registered. Factual snapshots and source times are preserved.
  IF d->>'handler' IN ('get_active_championships','get_notifications','get_notification_unread')
   AND d->'args'='[]'::jsonb AND coalesce(d->'context'->>'championship_id','')=''
   AND EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=d->>'resource_key') THEN
   DELETE FROM worker_jobs WHERE account_id=p_account AND descriptor->>'handler'=d->>'handler'
    AND resource_key<>d->>'resource_key' AND owner IS NULL;
  END IF;
 END LOOP;
 DELETE FROM worker_jobs old WHERE old.account_id=p_account AND old.owner IS NULL
 AND old.descriptor->>'handler' IN ('get_active_championships','get_notifications','get_notification_unread')
 AND old.resource_key<>public.worker_account_descriptor(p_account,old.descriptor->>'handler')->>'resource_key'
 AND EXISTS(SELECT 1 FROM worker_jobs current WHERE current.account_id=p_account
  AND current.resource_key=public.worker_account_descriptor(p_account,old.descriptor->>'handler')->>'resource_key');
 -- Card history now comes from summary publication and existing DB readers.
 DELETE FROM worker_jobs WHERE account_id=p_account AND descriptor->>'handler'='get_player_card_history' AND owner IS NULL;
 RETURN accepted;
END $$;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Reference-safe bounded cleanup, independent of source acquisition and heartbeat.
BEGIN;
CREATE TABLE public.worker_cleanup_status (
 id integer PRIMARY KEY CHECK(id=1), last_success_at timestamptz NOT NULL,
 chunks_deleted bigint NOT NULL DEFAULT 0, checkpoints_deleted bigint NOT NULL DEFAULT 0,
 last_chunks integer NOT NULL DEFAULT 0, last_checkpoints integer NOT NULL DEFAULT 0
);
ALTER TABLE public.worker_cleanup_status ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.worker_cleanup_status FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE ON public.worker_cleanup_status TO service_role;
CREATE FUNCTION public.worker_cleanup_batch(p_limit integer DEFAULT 500) RETURNS jsonb
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE chunks integer; checkpoints integer;
BEGIN
 IF p_limit<1 OR p_limit>1000 THEN RAISE EXCEPTION 'Invalid cleanup batch size'; END IF;
 -- Current snapshots always win. The grace window protects uploads not yet published.
 WITH candidates AS (
 SELECT c.ctid FROM worker_chunks c WHERE c.created_at<now()-interval '1 hour'
 AND NOT EXISTS(SELECT 1 FROM worker_snapshots s WHERE s.account_id=c.account_id
 AND s.resource_key=c.resource_key AND s.version=c.version)
 ORDER BY c.created_at LIMIT p_limit FOR UPDATE OF c SKIP LOCKED
 ) DELETE FROM worker_chunks c USING candidates d WHERE c.ctid=d.ctid;
 GET DIAGNOSTICS chunks=ROW_COUNT;
 -- Keep every checkpoint belonging to the current run, even for long retries.
 WITH candidates AS (
 SELECT c.ctid FROM worker_checkpoints c WHERE c.created_at<now()-interval '1 hour'
 AND NOT EXISTS(SELECT 1 FROM worker_jobs j WHERE j.account_id=c.account_id
 AND j.resource_key=c.resource_key AND j.run_id=c.run_id)
 LIMIT p_limit FOR UPDATE OF c SKIP LOCKED
 ) DELETE FROM worker_checkpoints c USING candidates d WHERE c.ctid=d.ctid;
 GET DIAGNOSTICS checkpoints=ROW_COUNT;
 DELETE FROM worker_health WHERE heartbeat<now()-interval '1 day';
 INSERT INTO worker_cleanup_status(id,last_success_at,chunks_deleted,checkpoints_deleted,last_chunks,last_checkpoints)
 VALUES(1,now(),chunks,checkpoints,chunks,checkpoints)
 ON CONFLICT(id) DO UPDATE SET last_success_at=excluded.last_success_at,
 chunks_deleted=worker_cleanup_status.chunks_deleted+excluded.chunks_deleted,
 checkpoints_deleted=worker_cleanup_status.checkpoints_deleted+excluded.checkpoints_deleted,
 last_chunks=excluded.last_chunks,last_checkpoints=excluded.last_checkpoints;
 RETURN jsonb_build_object('chunks',chunks,'checkpoints',checkpoints);
END $$;
CREATE OR REPLACE FUNCTION public.worker_cleanup() RETURNS void
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 PERFORM worker_cleanup_batch(500);
END $$;
REVOKE ALL ON FUNCTION public.worker_cleanup_batch(integer) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_cleanup_batch(integer) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Lossless membership normalization; all observation times retained.
BEGIN;
SET LOCAL lock_timeout='5s';
LOCK TABLE public.player_membership_observations IN ACCESS EXCLUSIVE MODE;
ALTER TABLE public.player_membership_observations RENAME TO player_membership_legacy;
CREATE TABLE public.membership_entities (
 id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
 player_id text NOT NULL CHECK(length(player_id) BETWEEN 1 AND 256),
 competition_id text NOT NULL CHECK(length(competition_id) BETWEEN 1 AND 256),
 season text NOT NULL CHECK(length(season) BETWEEN 1 AND 256),
 real_club_id text CHECK(real_club_id IS NULL OR length(real_club_id) BETWEEN 1 AND 256),
 UNIQUE NULLS NOT DISTINCT(player_id,competition_id,season,real_club_id)
);
CREATE INDEX membership_entity_context ON public.membership_entities(competition_id,season,player_id);
CREATE TABLE public.membership_states (
 id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
 entity_id bigint NOT NULL REFERENCES public.membership_entities(id),
 effective_at timestamptz CHECK(effective_at IS NULL OR isfinite(effective_at)),
 source text NOT NULL CHECK(length(source) BETWEEN 1 AND 128),
 UNIQUE NULLS NOT DISTINCT(entity_id,effective_at,source),UNIQUE(id,entity_id)
);
CREATE TABLE public.membership_times (
 entity_id bigint NOT NULL REFERENCES public.membership_entities(id),
 observed_at timestamptz NOT NULL CHECK(isfinite(observed_at)),
 state_id bigint NOT NULL,
 PRIMARY KEY(entity_id,observed_at),
 FOREIGN KEY(state_id,entity_id) REFERENCES public.membership_states(id,entity_id)
);
CREATE VIEW public.player_membership_observations WITH(security_invoker=true) AS
 SELECT e.player_id,e.competition_id,e.season,e.real_club_id,t.observed_at,s.effective_at,s.source
 FROM public.membership_times t JOIN public.membership_entities e ON e.id=t.entity_id
 JOIN public.membership_states s ON s.id=t.state_id;
INSERT INTO public.membership_entities(player_id,competition_id,season,real_club_id)
 SELECT DISTINCT player_id,competition_id,season,real_club_id FROM public.player_membership_legacy;
INSERT INTO public.membership_states(entity_id,effective_at,source)
 SELECT DISTINCT e.id,o.effective_at,o.source FROM public.player_membership_legacy o
 JOIN public.membership_entities e ON e.player_id=o.player_id AND e.competition_id=o.competition_id
 AND e.season=o.season AND e.real_club_id IS NOT DISTINCT FROM o.real_club_id;
INSERT INTO public.membership_times(entity_id,observed_at,state_id)
 SELECT e.id,o.observed_at,s.id FROM public.player_membership_legacy o
 JOIN public.membership_entities e ON e.player_id=o.player_id AND e.competition_id=o.competition_id
 AND e.season=o.season AND e.real_club_id IS NOT DISTINCT FROM o.real_club_id
 JOIN public.membership_states s ON s.entity_id=e.id AND s.effective_at IS NOT DISTINCT FROM o.effective_at AND s.source=o.source;
DO $$ BEGIN
 IF EXISTS((SELECT * FROM public.player_membership_legacy EXCEPT ALL SELECT * FROM public.player_membership_observations)
 UNION ALL (SELECT * FROM public.player_membership_observations EXCEPT ALL SELECT * FROM public.player_membership_legacy)) THEN
 RAISE EXCEPTION 'Membership reconstruction mismatch; migration rolled back'; END IF;
END $$;
-- The locked transaction proved bidirectional row equality before releasing space.
DROP TABLE public.player_membership_legacy;
-- Keep the launch season's opaque source identifier until a second season is admitted.
CREATE OR REPLACE FUNCTION public.record_season(value text) RETURNS text
LANGUAGE sql IMMUTABLE PARALLEL SAFE SET search_path=pg_catalog AS $$
  SELECT CASE WHEN coalesce(btrim(value),'') IN ('','unknown') THEN '2025-2026' ELSE value END
$$;
REVOKE ALL ON FUNCTION public.record_season(text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.record_season(text) TO service_role;

CREATE FUNCTION public.membership_write(p_payload jsonb,p_ignore boolean DEFAULT true) RETURNS boolean
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;r public.player_membership_observations;e bigint;s bigint;
BEGIN
 IF p_payload IS NULL OR jsonb_typeof(p_payload) NOT IN ('array','object') THEN RAISE EXCEPTION 'Invalid membership payload'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
 IF jsonb_typeof(row_data)<>'object' OR EXISTS(SELECT 1 FROM jsonb_object_keys(row_data) k WHERE k<>ALL(ARRAY['player_id','competition_id','season','real_club_id','observed_at','effective_at','source'])) THEN RAISE EXCEPTION 'Invalid membership fields'; END IF;
 r:=jsonb_populate_record(NULL::public.player_membership_observations,row_data);
 r.season := public.record_season(r.season);
 -- A transaction-scoped identity lock serializes concurrent first inserts and corrections.
 PERFORM pg_advisory_xact_lock(hashtextextended(jsonb_build_array(r.player_id,r.competition_id,r.season,r.real_club_id)::text,0));
 SELECT id INTO e FROM membership_entities WHERE player_id=r.player_id AND competition_id=r.competition_id AND season=r.season AND real_club_id IS NOT DISTINCT FROM r.real_club_id;
 IF e IS NULL THEN INSERT INTO membership_entities(player_id,competition_id,season,real_club_id) VALUES(r.player_id,r.competition_id,r.season,r.real_club_id) RETURNING id INTO e; END IF;
 SELECT id INTO s FROM membership_states WHERE entity_id=e AND effective_at IS NOT DISTINCT FROM r.effective_at AND source=r.source;
 IF s IS NULL THEN INSERT INTO membership_states(entity_id,effective_at,source) VALUES(e,r.effective_at,r.source) RETURNING id INTO s; END IF;
 IF p_ignore THEN INSERT INTO membership_times VALUES(e,r.observed_at,s) ON CONFLICT DO NOTHING;
 ELSE INSERT INTO membership_times VALUES(e,r.observed_at,s) ON CONFLICT(entity_id,observed_at) DO UPDATE SET state_id=excluded.state_id; END IF;
 END LOOP;
 RETURN true;
END $$;
DO $$ DECLARE t text; BEGIN
 FOREACH t IN ARRAY ARRAY['membership_entities','membership_states','membership_times'] LOOP
 EXECUTE format('ALTER TABLE public.%I ENABLE ROW LEVEL SECURITY',t);
 EXECUTE format('REVOKE ALL ON public.%I FROM PUBLIC,anon,authenticated',t);
 EXECUTE format('GRANT SELECT,INSERT,UPDATE ON public.%I TO service_role',t);
 END LOOP;
END $$;
GRANT USAGE,SELECT ON SEQUENCE public.membership_entities_id_seq,public.membership_states_id_seq TO service_role;
REVOKE ALL ON public.player_membership_observations FROM PUBLIC,anon,authenticated;
GRANT SELECT ON public.player_membership_observations TO service_role;
REVOKE ALL ON FUNCTION public.membership_write(jsonb,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.membership_write(jsonb,boolean) TO service_role;
CREATE OR REPLACE FUNCTION public.worker_write_fact(p_account text,p_key text,p_owner text,p_generation bigint,
 p_table text,p_payload jsonb,p_conflict text,p_ignore boolean,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;cols text;conflicts text;updates text;clause text;field text;head text;j worker_jobs;
BEGIN
 PERFORM 1 FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN false; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key;
 IF p_table<>ALL(ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history',
 'market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations',
 'market_observations','player_match_observations','league_rule_snapshots','player_round_history_checks',
 'rival_finance_evidence','complete_history_baselines','league_context_observations','player_membership_observations']) THEN RAISE EXCEPTION 'Invalid fact table'; END IF;
 -- Match PostgREST's default merge identity for mutable source catalogs.
 IF p_conflict IS NULL AND p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
  p_conflict:='id';
 END IF;
 IF p_observed IS NULL OR p_observed>now()+interval '60 seconds' THEN RAISE EXCEPTION 'Invalid source time'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
  IF jsonb_typeof(row_data)<>'object' OR octet_length(row_data::text)>1048576 THEN RAISE EXCEPTION 'Invalid fact row'; END IF;
  IF row_data ? 'account_id' AND row_data->>'account_id' IS DISTINCT FROM p_account THEN RAISE EXCEPTION 'Foreign fact account'; END IF;
  IF row_data ? 'championship_id' AND row_data->>'championship_id' IS DISTINCT FROM j.descriptor->'context'->>'championship_id'
    AND j.descriptor->>'handler'<>'get_active_championships' THEN RAISE EXCEPTION 'Foreign fact league'; END IF;
  FOR field IN SELECT jsonb_object_keys(row_data) LOOP
   IF field ~* '(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)' OR NOT EXISTS(
    SELECT 1 FROM pg_attribute WHERE attrelid=('public.'||p_table)::regclass AND attname=field AND attnum>0 AND NOT attisdropped)
    THEN RAISE EXCEPTION 'Invalid fact field'; END IF;
  END LOOP;
  IF p_table='player_membership_observations' THEN
   PERFORM membership_write(row_data,coalesce(p_ignore,false)); CONTINUE;
  END IF;
  IF p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
   head:=NULL;
   IF coalesce(row_data->>'id','')='' THEN RAISE EXCEPTION 'Missing fact identity'; END IF;
   INSERT INTO worker_fact_heads(table_name,entity_id,observed_at) VALUES(p_table,row_data->>'id',p_observed)
   ON CONFLICT(table_name,entity_id) DO UPDATE SET observed_at=excluded.observed_at
   WHERE worker_fact_heads.observed_at<=excluded.observed_at RETURNING entity_id INTO head;
   IF head IS NULL THEN CONTINUE; END IF;
  END IF;
  SELECT string_agg(format('%I',key),',' ORDER BY key),string_agg(format('%I=excluded.%I',key,key),',' ORDER BY key)
  INTO cols,updates FROM jsonb_object_keys(row_data) AS key;
  clause:='';
  IF p_conflict IS NOT NULL THEN
   IF p_conflict !~ '^[a-z_]+(,[a-z_]+)*$' THEN RAISE EXCEPTION 'Invalid fact conflict'; END IF;
   SELECT string_agg(format('%I',v),',') INTO conflicts FROM unnest(string_to_array(p_conflict,',')) AS v;
   clause:=format(' ON CONFLICT (%s) DO %s',conflicts,CASE WHEN p_ignore THEN 'NOTHING' ELSE 'UPDATE SET '||updates END);
  END IF;
  EXECUTE format('INSERT INTO public.%I (%s) SELECT %s FROM jsonb_populate_record(NULL::public.%I,$1)%s',p_table,cols,cols,p_table,clause) USING row_data;
 END LOOP;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.clause_write_fact(p_id text,p_owner text,
 p_table text,p_payload jsonb,p_conflict text,p_ignore boolean,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;cols text;conflicts text;updates text;clause text;field text;head text;j clause_jobs;p_account text;
BEGIN
 IF NOT clause_guard(p_id,p_owner) THEN RETURN false; END IF;
 SELECT * INTO j FROM clause_jobs WHERE id=p_id; p_account:=j.account_id;
 IF p_table<>ALL(ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history',
 'market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations',
 'market_observations','player_match_observations','league_rule_snapshots','player_round_history_checks',
 'rival_finance_evidence','complete_history_baselines','league_context_observations','player_membership_observations']) THEN RAISE EXCEPTION 'Invalid fact table'; END IF;
 -- Match PostgREST's default merge identity for mutable source catalogs.
 IF p_conflict IS NULL AND p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
  p_conflict:='id';
 END IF;
 IF p_observed IS NULL OR p_observed>now()+interval '60 seconds' THEN RAISE EXCEPTION 'Invalid source time'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
  IF jsonb_typeof(row_data)<>'object' OR octet_length(row_data::text)>1048576 THEN RAISE EXCEPTION 'Invalid fact row'; END IF;
  IF row_data ? 'account_id' AND row_data->>'account_id' IS DISTINCT FROM p_account THEN RAISE EXCEPTION 'Foreign fact account'; END IF;
  IF row_data ? 'championship_id' AND row_data->>'championship_id' IS DISTINCT FROM j.context->>'championship_id'
     THEN RAISE EXCEPTION 'Foreign fact league'; END IF;
  FOR field IN SELECT jsonb_object_keys(row_data) LOOP
   IF field ~* '(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)' OR NOT EXISTS(
    SELECT 1 FROM pg_attribute WHERE attrelid=('public.'||p_table)::regclass AND attname=field AND attnum>0 AND NOT attisdropped)
    THEN RAISE EXCEPTION 'Invalid fact field'; END IF;
  END LOOP;
  IF p_table='player_membership_observations' THEN
   PERFORM membership_write(row_data,coalesce(p_ignore,false)); CONTINUE;
  END IF;
  IF p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
   head:=NULL;
   IF coalesce(row_data->>'id','')='' THEN RAISE EXCEPTION 'Missing fact identity'; END IF;
   INSERT INTO worker_fact_heads(table_name,entity_id,observed_at) VALUES(p_table,row_data->>'id',p_observed)
   ON CONFLICT(table_name,entity_id) DO UPDATE SET observed_at=excluded.observed_at
   WHERE worker_fact_heads.observed_at<=excluded.observed_at RETURNING entity_id INTO head;
   IF head IS NULL THEN CONTINUE; END IF;
  END IF;
  SELECT string_agg(format('%I',key),',' ORDER BY key),string_agg(format('%I=excluded.%I',key,key),',' ORDER BY key)
  INTO cols,updates FROM jsonb_object_keys(row_data) AS key;
  clause:='';
  IF p_conflict IS NOT NULL THEN
   IF p_conflict !~ '^[a-z_]+(,[a-z_]+)*$' THEN RAISE EXCEPTION 'Invalid fact conflict'; END IF;
   SELECT string_agg(format('%I',v),',') INTO conflicts FROM unnest(string_to_array(p_conflict,',')) AS v;
   clause:=format(' ON CONFLICT (%s) DO %s',conflicts,CASE WHEN p_ignore THEN 'NOTHING' ELSE 'UPDATE SET '||updates END);
  END IF;
  EXECUTE format('INSERT INTO public.%I (%s) SELECT %s FROM jsonb_populate_record(NULL::public.%I,$1)%s',p_table,cols,cols,p_table,clause) USING row_data;
 END LOOP;
 RETURN true;
END $$;
ANALYZE public.membership_entities;
ANALYZE public.membership_states;
ANALYZE public.membership_times;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Normalize repeated historical facts: price; first/last confirmations.
BEGIN;
SET LOCAL lock_timeout='5s';
SET LOCAL statement_timeout='120s';
SET LOCAL transaction_timeout='150s';
LOCK TABLE public.player_history IN ACCESS EXCLUSIVE MODE;
ALTER TABLE public.player_history RENAME TO player_history_legacy;
-- Bulk history scans use sequential reads and typed comparisons, not JSON conversion.
SET LOCAL enable_indexscan=off;
SET LOCAL enable_bitmapscan=off;
SET LOCAL work_mem='64MB';
SET LOCAL max_parallel_workers_per_gather=0;
CREATE TEMP TABLE price_retained ON COMMIT DROP AS
 SELECT (original).* FROM (
 SELECT o AS original,(observed_at IS NULL OR NOT isfinite(observed_at) OR player_id IS NULL OR championship_id IS NULL) AS uncertain,
 ROW(value,change,points,avg_points,avg_last_five,matches) AS fact,
 lag(ROW(value,change,points,avg_points,avg_last_five,matches)) OVER w AS preceding,
 lead(ROW(value,change,points,avg_points,avg_last_five,matches)) OVER w AS following
 FROM public.player_history_legacy o
 WINDOW w AS (PARTITION BY player_id,championship_id,competition_id,season ORDER BY observed_at,recorded_at,id)
 ) periods WHERE uncertain OR fact IS DISTINCT FROM preceding OR fact IS DISTINCT FROM following;
ANALYZE price_retained;
SET LOCAL enable_indexscan=DEFAULT;
SET LOCAL enable_bitmapscan=DEFAULT;
SET LOCAL work_mem=DEFAULT;
SET LOCAL max_parallel_workers_per_gather=DEFAULT;

CREATE TABLE public.price_history_entities(entity_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,player_id text REFERENCES public.players(id) ON DELETE CASCADE,championship_id text REFERENCES public.championships(id) ON DELETE CASCADE,competition_id text NOT NULL DEFAULT 'unknown',season text NOT NULL DEFAULT 'unknown',UNIQUE NULLS NOT DISTINCT(player_id,championship_id,competition_id,season));
CREATE INDEX price_history_scope ON public.price_history_entities(championship_id,competition_id,season,player_id);
CREATE TABLE public.price_history_states(state_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,entity_id bigint NOT NULL REFERENCES public.price_history_entities ON DELETE CASCADE,signature text NOT NULL,value bigint NOT NULL,change bigint,points integer,avg_points numeric,avg_last_five numeric,matches integer,UNIQUE(state_id,entity_id));
CREATE INDEX price_history_state_lookup ON public.price_history_states(entity_id,signature);
ALTER SEQUENCE public.player_history_id_seq OWNED BY NONE;
CREATE TABLE public.price_history_times(id bigint PRIMARY KEY DEFAULT nextval('public.player_history_id_seq'),entity_id bigint NOT NULL REFERENCES public.price_history_entities ON DELETE CASCADE,state_id bigint NOT NULL,observed_at timestamptz,recorded_at timestamptz DEFAULT now(),source_unique boolean NOT NULL,FOREIGN KEY(state_id,entity_id) REFERENCES public.price_history_states(state_id,entity_id) ON DELETE CASCADE);
ALTER SEQUENCE public.player_history_id_seq OWNED BY public.price_history_times.id;
CREATE UNIQUE INDEX price_history_source_time ON public.price_history_times(entity_id,observed_at) WHERE source_unique;
CREATE INDEX price_history_observed ON public.price_history_times(entity_id,observed_at,recorded_at,id);
CREATE INDEX price_history_recorded_page ON public.price_history_times(entity_id,recorded_at,id);
INSERT INTO public.price_history_entities(player_id,championship_id,competition_id,season) SELECT DISTINCT player_id,championship_id,competition_id,season FROM public.player_history_legacy;
ANALYZE public.price_history_entities;
INSERT INTO public.price_history_states(entity_id,signature,value,change,points,avg_points,avg_last_five,matches) SELECT DISTINCT e.entity_id,md5(jsonb_build_array(o.value,o.change,o.points,o.avg_points,o.avg_last_five,o.matches)::text),o.value,o.change,o.points,o.avg_points,o.avg_last_five,o.matches FROM price_retained o JOIN public.price_history_entities e ON e.player_id IS NOT DISTINCT FROM o.player_id AND e.championship_id IS NOT DISTINCT FROM o.championship_id AND e.competition_id IS NOT DISTINCT FROM o.competition_id AND e.season IS NOT DISTINCT FROM o.season AND md5(jsonb_build_array(e.player_id,e.championship_id,e.competition_id,e.season)::text)=md5(jsonb_build_array(o.player_id,o.championship_id,o.competition_id,o.season)::text);
ANALYZE public.price_history_states;
INSERT INTO public.price_history_times(entity_id,state_id,id,observed_at,recorded_at,source_unique) SELECT e.entity_id,s.state_id,o.id,o.observed_at,o.recorded_at,o.player_id IS NOT NULL AND o.championship_id IS NOT NULL FROM price_retained o JOIN public.price_history_entities e ON e.player_id IS NOT DISTINCT FROM o.player_id AND e.championship_id IS NOT DISTINCT FROM o.championship_id AND e.competition_id IS NOT DISTINCT FROM o.competition_id AND e.season IS NOT DISTINCT FROM o.season AND md5(jsonb_build_array(e.player_id,e.championship_id,e.competition_id,e.season)::text)=md5(jsonb_build_array(o.player_id,o.championship_id,o.competition_id,o.season)::text) JOIN public.price_history_states s ON s.entity_id=e.entity_id AND s.signature=md5(jsonb_build_array(o.value,o.change,o.points,o.avg_points,o.avg_last_five,o.matches)::text) AND s.value IS NOT DISTINCT FROM o.value AND s.change IS NOT DISTINCT FROM o.change AND s.points IS NOT DISTINCT FROM o.points AND s.avg_points IS NOT DISTINCT FROM o.avg_points AND s.avg_last_five IS NOT DISTINCT FROM o.avg_last_five AND s.matches IS NOT DISTINCT FROM o.matches;
DO $$ DECLARE columns text; BEGIN
 SELECT string_agg(CASE WHEN attname=ANY(ARRAY['player_id','championship_id','competition_id','season']) THEN 'e.' WHEN attname=ANY(ARRAY['value','change','points','avg_points','avg_last_five','matches']) THEN 's.' ELSE 't.' END||quote_ident(attname),',' ORDER BY attnum) INTO columns
 FROM pg_attribute WHERE attrelid='public.player_history_legacy'::regclass AND attnum>0 AND NOT attisdropped;
 EXECUTE 'CREATE VIEW public.player_history WITH(security_invoker=true) AS SELECT '||columns||' FROM public.price_history_times t JOIN public.price_history_entities e USING(entity_id) JOIN public.price_history_states s ON s.state_id=t.state_id';
 IF EXISTS((SELECT to_jsonb(o) FROM price_retained o EXCEPT ALL SELECT to_jsonb(v) FROM public.player_history v)
 UNION ALL (SELECT to_jsonb(v) FROM public.player_history v EXCEPT ALL SELECT to_jsonb(o) FROM price_retained o)) THEN RAISE EXCEPTION 'player_history reconstruction mismatch'; END IF;
END $$;
CREATE FUNCTION public.price_history_write(p_payload jsonb,p_conflict text DEFAULT NULL,p_ignore boolean DEFAULT false) RETURNS boolean
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE item jsonb;r public.player_history; previous jsonb; e bigint;s bigint; fields text[];
BEGIN
 IF p_payload IS NULL OR jsonb_typeof(p_payload) NOT IN ('array','object') THEN RAISE EXCEPTION 'Invalid history payload'; END IF;
 fields:=CASE WHEN p_conflict IS NULL THEN NULL ELSE string_to_array(p_conflict,',') END;
 IF fields IS NOT NULL AND fields IS DISTINCT FROM ARRAY['player_id','championship_id','competition_id','season','observed_at'] AND fields IS DISTINCT FROM ARRAY['id'] THEN RAISE EXCEPTION 'Unsupported history conflict'; END IF;
 FOR item IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
 IF jsonb_typeof(item)<>'object' OR EXISTS(SELECT 1 FROM jsonb_object_keys(item) k WHERE k<>ALL(ARRAY['player_id','championship_id','competition_id','season','value','change','points','avg_points','avg_last_five','matches','id','observed_at','recorded_at'])) THEN RAISE EXCEPTION 'Invalid history fields'; END IF;
 r:=jsonb_populate_record(NULL::public.player_history,jsonb_build_object('competition_id','unknown','season','unknown','change',0,'points',0,'matches',0,'recorded_at',now())||item);
 r.season := public.record_season(r.season);
 IF EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=r.championship_id) THEN CONTINUE; END IF;
 IF r.competition_id IS NULL OR r.season IS NULL OR r.value IS NULL THEN RAISE EXCEPTION 'Missing history value' USING ERRCODE='23502'; END IF;
 PERFORM pg_advisory_xact_lock(hashtextextended('price'||jsonb_build_array(r.player_id,r.championship_id,r.competition_id,r.season)::text,0));
 previous:=NULL;
 IF fields IS NOT NULL THEN
 IF fields=ARRAY['id'] THEN SELECT to_jsonb(v) INTO previous FROM public.player_history v WHERE v.id=r.id; ELSE
SELECT to_jsonb(v) INTO previous FROM public.player_history v WHERE v.player_id=r.player_id AND v.championship_id=r.championship_id AND v.competition_id=r.competition_id AND v.season=r.season AND v.observed_at=r.observed_at;
 END IF;
 END IF;
 IF previous IS NOT NULL THEN
 IF p_ignore THEN CONTINUE; END IF;
 r:=jsonb_populate_record(NULL::public.player_history,previous||item);
 END IF;
 IF r.id IS NULL AND NOT(item ? 'id') THEN r.id:=nextval('public.player_history_id_seq'); END IF;
 IF r.competition_id IS NULL OR r.season IS NULL OR r.value IS NULL OR r.id IS NULL THEN RAISE EXCEPTION 'Missing history value' USING ERRCODE='23502'; END IF;
SELECT entity_id INTO e FROM price_history_entities e WHERE e.player_id IS NOT DISTINCT FROM r.player_id AND e.championship_id IS NOT DISTINCT FROM r.championship_id AND e.competition_id IS NOT DISTINCT FROM r.competition_id AND e.season IS NOT DISTINCT FROM r.season;
IF e IS NULL THEN INSERT INTO price_history_entities(player_id,championship_id,competition_id,season) VALUES(r.player_id,r.championship_id,r.competition_id,r.season) RETURNING entity_id INTO e; END IF;
SELECT state_id INTO s FROM price_history_states s WHERE s.entity_id=e AND s.signature=md5(jsonb_build_array(r.value,r.change,r.points,r.avg_points,r.avg_last_five,r.matches)::text) AND s.value IS NOT DISTINCT FROM r.value AND s.change IS NOT DISTINCT FROM r.change AND s.points IS NOT DISTINCT FROM r.points AND s.avg_points IS NOT DISTINCT FROM r.avg_points AND s.avg_last_five IS NOT DISTINCT FROM r.avg_last_five AND s.matches IS NOT DISTINCT FROM r.matches;
IF s IS NULL THEN INSERT INTO price_history_states(entity_id,signature,value,change,points,avg_points,avg_last_five,matches) VALUES(e,md5(jsonb_build_array(r.value,r.change,r.points,r.avg_points,r.avg_last_five,r.matches)::text),r.value,r.change,r.points,r.avg_points,r.avg_last_five,r.matches) RETURNING state_id INTO s; END IF;
IF previous IS NOT NULL THEN DELETE FROM price_history_times WHERE id=(previous->>'id')::bigint; END IF;
INSERT INTO price_history_times(id,entity_id,state_id,observed_at,recorded_at,source_unique) VALUES(r.id,e,s,r.observed_at,r.recorded_at,r.player_id IS NOT NULL AND r.championship_id IS NOT NULL);

-- Keep both endpoints of consecutive identical states, never merge A/B/A.
DELETE FROM price_history_times t USING (
 SELECT id,state_id,lag(state_id) OVER w AS preceding,lead(state_id) OVER w AS following,
 observed_at IS NOT NULL AND isfinite(observed_at) AND source_unique AS eligible FROM price_history_times WHERE entity_id=e
 WINDOW w AS (ORDER BY observed_at,recorded_at,id)
) interior WHERE t.entity_id=e AND t.id=interior.id AND interior.eligible
 AND interior.state_id=interior.preceding AND interior.state_id=interior.following;
END LOOP; RETURN true; END $$;
REVOKE ALL ON FUNCTION public.price_history_write(jsonb,text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.price_history_write(jsonb,text,boolean) TO service_role;
ALTER TABLE public.price_history_entities ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.price_history_entities FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.price_history_entities TO service_role;
ALTER TABLE public.price_history_states ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.price_history_states FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.price_history_states TO service_role;
ALTER TABLE public.price_history_times ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.price_history_times FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.price_history_times TO service_role;
GRANT USAGE,SELECT ON SEQUENCE public.price_history_entities_entity_id_seq TO service_role;
GRANT USAGE,SELECT ON SEQUENCE public.price_history_states_state_id_seq TO service_role;
REVOKE ALL ON public.player_history FROM PUBLIC,anon,authenticated;
GRANT SELECT ON public.player_history TO service_role;
DROP TABLE public.player_history_legacy;
CREATE OR REPLACE FUNCTION public.worker_write_fact(p_account text,p_key text,p_owner text,p_generation bigint,
 p_table text,p_payload jsonb,p_conflict text,p_ignore boolean,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;cols text;conflicts text;updates text;clause text;field text;head text;j worker_jobs;
BEGIN
 PERFORM 1 FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN false; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key;
 IF p_table<>ALL(ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history',
 'market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations',
 'market_observations','player_match_observations','league_rule_snapshots','player_round_history_checks',
 'rival_finance_evidence','complete_history_baselines','league_context_observations','player_membership_observations']) THEN RAISE EXCEPTION 'Invalid fact table'; END IF;
 -- Match PostgREST's default merge identity for mutable source catalogs.
 IF p_conflict IS NULL AND p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
  p_conflict:='id';
 END IF;
 IF p_observed IS NULL OR p_observed>now()+interval '60 seconds' THEN RAISE EXCEPTION 'Invalid source time'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
  IF jsonb_typeof(row_data)<>'object' OR octet_length(row_data::text)>1048576 THEN RAISE EXCEPTION 'Invalid fact row'; END IF;
  IF row_data ? 'account_id' AND row_data->>'account_id' IS DISTINCT FROM p_account THEN RAISE EXCEPTION 'Foreign fact account'; END IF;
  IF row_data ? 'championship_id' AND row_data->>'championship_id' IS DISTINCT FROM j.descriptor->'context'->>'championship_id'
    AND j.descriptor->>'handler'<>'get_active_championships' THEN RAISE EXCEPTION 'Foreign fact league'; END IF;
  FOR field IN SELECT jsonb_object_keys(row_data) LOOP
   IF field ~* '(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)' OR NOT EXISTS(
    SELECT 1 FROM pg_attribute WHERE attrelid=('public.'||p_table)::regclass AND attname=field AND attnum>0 AND NOT attisdropped)
    THEN RAISE EXCEPTION 'Invalid fact field'; END IF;
  END LOOP;
  IF p_table='player_history' AND to_regprocedure('public.price_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM price_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_match_observations' AND to_regprocedure('public.match_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM match_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='rival_finance_evidence' AND to_regprocedure('public.finance_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM finance_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_membership_observations' THEN
   PERFORM membership_write(row_data,coalesce(p_ignore,false)); CONTINUE;
  END IF;
  IF p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
   head:=NULL;
   IF coalesce(row_data->>'id','')='' THEN RAISE EXCEPTION 'Missing fact identity'; END IF;
   INSERT INTO worker_fact_heads(table_name,entity_id,observed_at) VALUES(p_table,row_data->>'id',p_observed)
   ON CONFLICT(table_name,entity_id) DO UPDATE SET observed_at=excluded.observed_at
   WHERE worker_fact_heads.observed_at<=excluded.observed_at RETURNING entity_id INTO head;
   IF head IS NULL THEN CONTINUE; END IF;
  END IF;
  SELECT string_agg(format('%I',key),',' ORDER BY key),string_agg(format('%I=excluded.%I',key,key),',' ORDER BY key)
  INTO cols,updates FROM jsonb_object_keys(row_data) AS key;
  clause:='';
  IF p_conflict IS NOT NULL THEN
   IF p_conflict !~ '^[a-z_]+(,[a-z_]+)*$' THEN RAISE EXCEPTION 'Invalid fact conflict'; END IF;
   SELECT string_agg(format('%I',v),',') INTO conflicts FROM unnest(string_to_array(p_conflict,',')) AS v;
   clause:=format(' ON CONFLICT (%s) DO %s',conflicts,CASE WHEN p_ignore THEN 'NOTHING' ELSE 'UPDATE SET '||updates END);
  END IF;
  EXECUTE format('INSERT INTO public.%I (%s) SELECT %s FROM jsonb_populate_record(NULL::public.%I,$1)%s',p_table,cols,cols,p_table,clause) USING row_data;
 END LOOP;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.clause_write_fact(p_id text,p_owner text,
 p_table text,p_payload jsonb,p_conflict text,p_ignore boolean,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;cols text;conflicts text;updates text;clause text;field text;head text;j clause_jobs;p_account text;
BEGIN
 IF NOT clause_guard(p_id,p_owner) THEN RETURN false; END IF;
 SELECT * INTO j FROM clause_jobs WHERE id=p_id; p_account:=j.account_id;
 IF p_table<>ALL(ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history',
 'market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations',
 'market_observations','player_match_observations','league_rule_snapshots','player_round_history_checks',
 'rival_finance_evidence','complete_history_baselines','league_context_observations','player_membership_observations']) THEN RAISE EXCEPTION 'Invalid fact table'; END IF;
 -- Match PostgREST's default merge identity for mutable source catalogs.
 IF p_conflict IS NULL AND p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
  p_conflict:='id';
 END IF;
 IF p_observed IS NULL OR p_observed>now()+interval '60 seconds' THEN RAISE EXCEPTION 'Invalid source time'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
  IF jsonb_typeof(row_data)<>'object' OR octet_length(row_data::text)>1048576 THEN RAISE EXCEPTION 'Invalid fact row'; END IF;
  IF row_data ? 'account_id' AND row_data->>'account_id' IS DISTINCT FROM p_account THEN RAISE EXCEPTION 'Foreign fact account'; END IF;
  IF row_data ? 'championship_id' AND row_data->>'championship_id' IS DISTINCT FROM j.context->>'championship_id'
     THEN RAISE EXCEPTION 'Foreign fact league'; END IF;
  FOR field IN SELECT jsonb_object_keys(row_data) LOOP
   IF field ~* '(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)' OR NOT EXISTS(
    SELECT 1 FROM pg_attribute WHERE attrelid=('public.'||p_table)::regclass AND attname=field AND attnum>0 AND NOT attisdropped)
    THEN RAISE EXCEPTION 'Invalid fact field'; END IF;
  END LOOP;
  IF p_table='player_history' AND to_regprocedure('public.price_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM price_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_match_observations' AND to_regprocedure('public.match_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM match_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='rival_finance_evidence' AND to_regprocedure('public.finance_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM finance_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_membership_observations' THEN
   PERFORM membership_write(row_data,coalesce(p_ignore,false)); CONTINUE;
  END IF;
  IF p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
   head:=NULL;
   IF coalesce(row_data->>'id','')='' THEN RAISE EXCEPTION 'Missing fact identity'; END IF;
   INSERT INTO worker_fact_heads(table_name,entity_id,observed_at) VALUES(p_table,row_data->>'id',p_observed)
   ON CONFLICT(table_name,entity_id) DO UPDATE SET observed_at=excluded.observed_at
   WHERE worker_fact_heads.observed_at<=excluded.observed_at RETURNING entity_id INTO head;
   IF head IS NULL THEN CONTINUE; END IF;
  END IF;
  SELECT string_agg(format('%I',key),',' ORDER BY key),string_agg(format('%I=excluded.%I',key,key),',' ORDER BY key)
  INTO cols,updates FROM jsonb_object_keys(row_data) AS key;
  clause:='';
  IF p_conflict IS NOT NULL THEN
   IF p_conflict !~ '^[a-z_]+(,[a-z_]+)*$' THEN RAISE EXCEPTION 'Invalid fact conflict'; END IF;
   SELECT string_agg(format('%I',v),',') INTO conflicts FROM unnest(string_to_array(p_conflict,',')) AS v;
   clause:=format(' ON CONFLICT (%s) DO %s',conflicts,CASE WHEN p_ignore THEN 'NOTHING' ELSE 'UPDATE SET '||updates END);
  END IF;
  EXECUTE format('INSERT INTO public.%I (%s) SELECT %s FROM jsonb_populate_record(NULL::public.%I,$1)%s',p_table,cols,cols,p_table,clause) USING row_data;
 END LOOP;
 RETURN true;
END $$;
ANALYZE public.price_history_entities;
ANALYZE public.price_history_states;
ANALYZE public.price_history_times;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Normalize repeated historical facts: match; first/last confirmations.
BEGIN;
SET LOCAL lock_timeout='5s';
SET LOCAL statement_timeout='120s';
SET LOCAL transaction_timeout='150s';
LOCK TABLE public.player_match_observations IN ACCESS EXCLUSIVE MODE;
ALTER TABLE public.player_match_observations RENAME TO player_match_observations_legacy;
-- Bulk history scans use sequential reads and typed comparisons, not JSON conversion.
SET LOCAL enable_indexscan=off;
SET LOCAL enable_bitmapscan=off;
SET LOCAL work_mem='64MB';
SET LOCAL max_parallel_workers_per_gather=0;
CREATE TEMP TABLE match_retained ON COMMIT DROP AS
 SELECT (original).* FROM (
 SELECT o AS original,(observed_at IS NULL OR NOT isfinite(observed_at)) AS uncertain,
 ROW(points,score_status,is_home,minutes_raw,start_raw,participation,round_id,match_id,source_round_number,occurred_at,round_start_at) AS fact,
 lag(ROW(points,score_status,is_home,minutes_raw,start_raw,participation,round_id,match_id,source_round_number,occurred_at,round_start_at)) OVER w AS preceding,
 lead(ROW(points,score_status,is_home,minutes_raw,start_raw,participation,round_id,match_id,source_round_number,occurred_at,round_start_at)) OVER w AS following
 FROM public.player_match_observations_legacy o
 WINDOW w AS (PARTITION BY player_id,championship_id,competition_id,season,scoring_version,round,source_round_key ORDER BY observed_at)
 ) periods WHERE uncertain OR fact IS DISTINCT FROM preceding OR fact IS DISTINCT FROM following;
ANALYZE match_retained;
SET LOCAL enable_indexscan=DEFAULT;
SET LOCAL enable_bitmapscan=DEFAULT;
SET LOCAL work_mem=DEFAULT;
SET LOCAL max_parallel_workers_per_gather=DEFAULT;

CREATE TABLE public.match_history_entities(entity_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,player_id text NOT NULL,championship_id text NOT NULL,competition_id text NOT NULL DEFAULT 'unknown',season text NOT NULL,scoring_version text NOT NULL,round numeric NOT NULL,source_round_key text NOT NULL DEFAULT '',UNIQUE NULLS NOT DISTINCT(player_id,championship_id,competition_id,season,scoring_version,round,source_round_key));
CREATE INDEX match_history_scope ON public.match_history_entities(championship_id,competition_id,season,player_id);
CREATE TABLE public.match_history_states(state_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,entity_id bigint NOT NULL REFERENCES public.match_history_entities ON DELETE CASCADE,signature text NOT NULL,points numeric,score_status text NOT NULL,is_home boolean,minutes_raw numeric,start_raw boolean,participation boolean,round_id text,match_id text,source_round_number numeric,occurred_at timestamptz,round_start_at timestamptz,UNIQUE(state_id,entity_id));
CREATE INDEX match_history_state_lookup ON public.match_history_states(entity_id,signature);
CREATE TABLE public.match_history_times(entity_id bigint NOT NULL REFERENCES public.match_history_entities ON DELETE CASCADE,state_id bigint NOT NULL,observed_at timestamptz NOT NULL,PRIMARY KEY(entity_id,observed_at),FOREIGN KEY(state_id,entity_id) REFERENCES public.match_history_states(state_id,entity_id) ON DELETE CASCADE);
INSERT INTO public.match_history_entities(player_id,championship_id,competition_id,season,scoring_version,round,source_round_key) SELECT DISTINCT player_id,championship_id,competition_id,season,scoring_version,round,source_round_key FROM public.player_match_observations_legacy;
ANALYZE public.match_history_entities;
INSERT INTO public.match_history_states(entity_id,signature,points,score_status,is_home,minutes_raw,start_raw,participation,round_id,match_id,source_round_number,occurred_at,round_start_at) SELECT DISTINCT e.entity_id,md5(jsonb_build_array(o.points,o.score_status,o.is_home,o.minutes_raw,o.start_raw,o.participation,o.round_id,o.match_id,o.source_round_number,o.occurred_at,o.round_start_at)::text),o.points,o.score_status,o.is_home,o.minutes_raw,o.start_raw,o.participation,o.round_id,o.match_id,o.source_round_number,o.occurred_at,o.round_start_at FROM match_retained o JOIN public.match_history_entities e ON e.player_id=o.player_id AND e.championship_id=o.championship_id AND e.competition_id=o.competition_id AND e.season=o.season AND md5(jsonb_build_array(e.player_id,e.championship_id,e.competition_id,e.season)::text)=md5(jsonb_build_array(o.player_id,o.championship_id,o.competition_id,o.season)::text) AND e.scoring_version=o.scoring_version AND e.round=o.round AND e.source_round_key=o.source_round_key;
ANALYZE public.match_history_states;
INSERT INTO public.match_history_times(entity_id,state_id,observed_at) SELECT e.entity_id,s.state_id,o.observed_at FROM match_retained o JOIN public.match_history_entities e ON e.player_id=o.player_id AND e.championship_id=o.championship_id AND e.competition_id=o.competition_id AND e.season=o.season AND md5(jsonb_build_array(e.player_id,e.championship_id,e.competition_id,e.season)::text)=md5(jsonb_build_array(o.player_id,o.championship_id,o.competition_id,o.season)::text) AND e.scoring_version=o.scoring_version AND e.round=o.round AND e.source_round_key=o.source_round_key JOIN public.match_history_states s ON s.entity_id=e.entity_id AND s.signature=md5(jsonb_build_array(o.points,o.score_status,o.is_home,o.minutes_raw,o.start_raw,o.participation,o.round_id,o.match_id,o.source_round_number,o.occurred_at,o.round_start_at)::text) AND s.points IS NOT DISTINCT FROM o.points AND s.score_status IS NOT DISTINCT FROM o.score_status AND s.is_home IS NOT DISTINCT FROM o.is_home AND s.minutes_raw IS NOT DISTINCT FROM o.minutes_raw AND s.start_raw IS NOT DISTINCT FROM o.start_raw AND s.participation IS NOT DISTINCT FROM o.participation AND s.round_id IS NOT DISTINCT FROM o.round_id AND s.match_id IS NOT DISTINCT FROM o.match_id AND s.source_round_number IS NOT DISTINCT FROM o.source_round_number AND s.occurred_at IS NOT DISTINCT FROM o.occurred_at AND s.round_start_at IS NOT DISTINCT FROM o.round_start_at;
DO $$ DECLARE columns text; BEGIN
 SELECT string_agg(CASE WHEN attname=ANY(ARRAY['player_id','championship_id','competition_id','season','scoring_version','round','source_round_key']) THEN 'e.' WHEN attname=ANY(ARRAY['points','score_status','is_home','minutes_raw','start_raw','participation','round_id','match_id','source_round_number','occurred_at','round_start_at']) THEN 's.' ELSE 't.' END||quote_ident(attname),',' ORDER BY attnum) INTO columns
 FROM pg_attribute WHERE attrelid='public.player_match_observations_legacy'::regclass AND attnum>0 AND NOT attisdropped;
 EXECUTE 'CREATE VIEW public.player_match_observations WITH(security_invoker=true) AS SELECT '||columns||' FROM public.match_history_times t JOIN public.match_history_entities e USING(entity_id) JOIN public.match_history_states s ON s.state_id=t.state_id';
 IF EXISTS((SELECT to_jsonb(o) FROM match_retained o EXCEPT ALL SELECT to_jsonb(v) FROM public.player_match_observations v)
 UNION ALL (SELECT to_jsonb(v) FROM public.player_match_observations v EXCEPT ALL SELECT to_jsonb(o) FROM match_retained o)) THEN RAISE EXCEPTION 'player_match_observations reconstruction mismatch'; END IF;
END $$;
CREATE FUNCTION public.match_history_write(p_payload jsonb,p_conflict text DEFAULT NULL,p_ignore boolean DEFAULT false) RETURNS boolean
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE item jsonb;r public.player_match_observations; previous jsonb; e bigint;s bigint; fields text[];
BEGIN
 IF p_payload IS NULL OR jsonb_typeof(p_payload) NOT IN ('array','object') THEN RAISE EXCEPTION 'Invalid history payload'; END IF;
 fields:=CASE WHEN p_conflict IS NULL THEN NULL ELSE string_to_array(p_conflict,',') END;
 IF fields IS NOT NULL AND fields IS DISTINCT FROM ARRAY['player_id','championship_id','competition_id','season','scoring_version','round','source_round_key','observed_at']  THEN RAISE EXCEPTION 'Unsupported history conflict'; END IF;
 FOR item IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
 IF jsonb_typeof(item)<>'object' OR EXISTS(SELECT 1 FROM jsonb_object_keys(item) k WHERE k<>ALL(ARRAY['player_id','championship_id','competition_id','season','scoring_version','round','source_round_key','points','score_status','is_home','minutes_raw','start_raw','participation','round_id','match_id','source_round_number','occurred_at','round_start_at','observed_at'])) THEN RAISE EXCEPTION 'Invalid history fields'; END IF;
 r:=jsonb_populate_record(NULL::public.player_match_observations,jsonb_build_object('competition_id','unknown','source_round_key','')||item);
 r.season := public.record_season(r.season);
 IF EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=r.championship_id) THEN CONTINUE; END IF;
 IF r.player_id IS NULL OR r.championship_id IS NULL OR r.competition_id IS NULL OR r.season IS NULL OR r.scoring_version IS NULL OR r.round IS NULL OR r.source_round_key IS NULL OR r.score_status IS NULL OR r.observed_at IS NULL THEN RAISE EXCEPTION 'Missing history value' USING ERRCODE='23502'; END IF;
 PERFORM pg_advisory_xact_lock(hashtextextended('match'||jsonb_build_array(r.player_id,r.championship_id,r.competition_id,r.season,r.scoring_version,r.round,r.source_round_key)::text,0));
 previous:=NULL;
 IF fields IS NOT NULL THEN
SELECT to_jsonb(v) INTO previous FROM public.player_match_observations v WHERE v.player_id=r.player_id AND v.championship_id=r.championship_id AND v.competition_id=r.competition_id AND v.season=r.season AND v.scoring_version=r.scoring_version AND v.round=r.round AND v.source_round_key=r.source_round_key AND v.observed_at=r.observed_at;
 END IF;
 IF previous IS NOT NULL THEN
 IF p_ignore THEN CONTINUE; END IF;
 r:=jsonb_populate_record(NULL::public.player_match_observations,previous||item);
 END IF;
 IF r.player_id IS NULL OR r.championship_id IS NULL OR r.competition_id IS NULL OR r.season IS NULL OR r.scoring_version IS NULL OR r.round IS NULL OR r.source_round_key IS NULL OR r.score_status IS NULL OR r.observed_at IS NULL THEN RAISE EXCEPTION 'Missing history value' USING ERRCODE='23502'; END IF;
SELECT entity_id INTO e FROM match_history_entities e WHERE e.player_id IS NOT DISTINCT FROM r.player_id AND e.championship_id IS NOT DISTINCT FROM r.championship_id AND e.competition_id IS NOT DISTINCT FROM r.competition_id AND e.season IS NOT DISTINCT FROM r.season AND e.scoring_version IS NOT DISTINCT FROM r.scoring_version AND e.round IS NOT DISTINCT FROM r.round AND e.source_round_key IS NOT DISTINCT FROM r.source_round_key;
IF e IS NULL THEN INSERT INTO match_history_entities(player_id,championship_id,competition_id,season,scoring_version,round,source_round_key) VALUES(r.player_id,r.championship_id,r.competition_id,r.season,r.scoring_version,r.round,r.source_round_key) RETURNING entity_id INTO e; END IF;
SELECT state_id INTO s FROM match_history_states s WHERE s.entity_id=e AND s.signature=md5(jsonb_build_array(r.points,r.score_status,r.is_home,r.minutes_raw,r.start_raw,r.participation,r.round_id,r.match_id,r.source_round_number,r.occurred_at,r.round_start_at)::text) AND s.points IS NOT DISTINCT FROM r.points AND s.score_status IS NOT DISTINCT FROM r.score_status AND s.is_home IS NOT DISTINCT FROM r.is_home AND s.minutes_raw IS NOT DISTINCT FROM r.minutes_raw AND s.start_raw IS NOT DISTINCT FROM r.start_raw AND s.participation IS NOT DISTINCT FROM r.participation AND s.round_id IS NOT DISTINCT FROM r.round_id AND s.match_id IS NOT DISTINCT FROM r.match_id AND s.source_round_number IS NOT DISTINCT FROM r.source_round_number AND s.occurred_at IS NOT DISTINCT FROM r.occurred_at AND s.round_start_at IS NOT DISTINCT FROM r.round_start_at;
IF s IS NULL THEN INSERT INTO match_history_states(entity_id,signature,points,score_status,is_home,minutes_raw,start_raw,participation,round_id,match_id,source_round_number,occurred_at,round_start_at) VALUES(e,md5(jsonb_build_array(r.points,r.score_status,r.is_home,r.minutes_raw,r.start_raw,r.participation,r.round_id,r.match_id,r.source_round_number,r.occurred_at,r.round_start_at)::text),r.points,r.score_status,r.is_home,r.minutes_raw,r.start_raw,r.participation,r.round_id,r.match_id,r.source_round_number,r.occurred_at,r.round_start_at) RETURNING state_id INTO s; END IF;
IF previous IS NOT NULL THEN UPDATE match_history_times SET state_id=s WHERE entity_id=e AND observed_at=r.observed_at; ELSE INSERT INTO match_history_times VALUES(e,s,r.observed_at); END IF;

-- Keep both endpoints of consecutive identical states, never merge A/B/A.
DELETE FROM match_history_times t USING (
 SELECT observed_at,state_id,lag(state_id) OVER w AS preceding,lead(state_id) OVER w AS following,
 observed_at IS NOT NULL AND isfinite(observed_at) AS eligible FROM match_history_times WHERE entity_id=e
 WINDOW w AS (ORDER BY observed_at)
) interior WHERE t.entity_id=e AND t.observed_at=interior.observed_at AND interior.eligible
 AND interior.state_id=interior.preceding AND interior.state_id=interior.following;
END LOOP; RETURN true; END $$;
REVOKE ALL ON FUNCTION public.match_history_write(jsonb,text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.match_history_write(jsonb,text,boolean) TO service_role;
ALTER TABLE public.match_history_entities ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.match_history_entities FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.match_history_entities TO service_role;
ALTER TABLE public.match_history_states ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.match_history_states FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.match_history_states TO service_role;
ALTER TABLE public.match_history_times ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.match_history_times FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.match_history_times TO service_role;
GRANT USAGE,SELECT ON SEQUENCE public.match_history_entities_entity_id_seq TO service_role;
GRANT USAGE,SELECT ON SEQUENCE public.match_history_states_state_id_seq TO service_role;
REVOKE ALL ON public.player_match_observations FROM PUBLIC,anon,authenticated;
GRANT SELECT ON public.player_match_observations TO service_role;
CREATE OR REPLACE VIEW public.player_round_points_latest WITH(security_invoker=true) AS
 SELECT e.championship_id,e.player_id,e.season,e.scoring_version,e.round,s.points,
 s.score_status,t.observed_at,s.occurred_at,s.round_start_at,e.competition_id,e.source_round_key,
 s.round_id,s.match_id,s.source_round_number
 FROM public.match_history_entities e
 JOIN LATERAL (SELECT observed_at,state_id FROM public.match_history_times WHERE entity_id=e.entity_id ORDER BY observed_at DESC LIMIT 1) t ON true
 JOIN public.match_history_states s ON s.state_id=t.state_id;
DROP TABLE public.player_match_observations_legacy;
CREATE OR REPLACE FUNCTION public.worker_write_fact(p_account text,p_key text,p_owner text,p_generation bigint,
 p_table text,p_payload jsonb,p_conflict text,p_ignore boolean,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;cols text;conflicts text;updates text;clause text;field text;head text;j worker_jobs;
BEGIN
 PERFORM 1 FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN false; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key;
 IF p_table<>ALL(ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history',
 'market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations',
 'market_observations','player_match_observations','league_rule_snapshots','player_round_history_checks',
 'rival_finance_evidence','complete_history_baselines','league_context_observations','player_membership_observations']) THEN RAISE EXCEPTION 'Invalid fact table'; END IF;
 -- Match PostgREST's default merge identity for mutable source catalogs.
 IF p_conflict IS NULL AND p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
  p_conflict:='id';
 END IF;
 IF p_observed IS NULL OR p_observed>now()+interval '60 seconds' THEN RAISE EXCEPTION 'Invalid source time'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
  IF jsonb_typeof(row_data)<>'object' OR octet_length(row_data::text)>1048576 THEN RAISE EXCEPTION 'Invalid fact row'; END IF;
  IF row_data ? 'account_id' AND row_data->>'account_id' IS DISTINCT FROM p_account THEN RAISE EXCEPTION 'Foreign fact account'; END IF;
  IF row_data ? 'championship_id' AND row_data->>'championship_id' IS DISTINCT FROM j.descriptor->'context'->>'championship_id'
    AND j.descriptor->>'handler'<>'get_active_championships' THEN RAISE EXCEPTION 'Foreign fact league'; END IF;
  FOR field IN SELECT jsonb_object_keys(row_data) LOOP
   IF field ~* '(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)' OR NOT EXISTS(
    SELECT 1 FROM pg_attribute WHERE attrelid=('public.'||p_table)::regclass AND attname=field AND attnum>0 AND NOT attisdropped)
    THEN RAISE EXCEPTION 'Invalid fact field'; END IF;
  END LOOP;
  IF p_table='player_history' AND to_regprocedure('public.price_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM price_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_match_observations' AND to_regprocedure('public.match_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM match_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='rival_finance_evidence' AND to_regprocedure('public.finance_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM finance_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_membership_observations' THEN
   PERFORM membership_write(row_data,coalesce(p_ignore,false)); CONTINUE;
  END IF;
  IF p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
   head:=NULL;
   IF coalesce(row_data->>'id','')='' THEN RAISE EXCEPTION 'Missing fact identity'; END IF;
   INSERT INTO worker_fact_heads(table_name,entity_id,observed_at) VALUES(p_table,row_data->>'id',p_observed)
   ON CONFLICT(table_name,entity_id) DO UPDATE SET observed_at=excluded.observed_at
   WHERE worker_fact_heads.observed_at<=excluded.observed_at RETURNING entity_id INTO head;
   IF head IS NULL THEN CONTINUE; END IF;
  END IF;
  SELECT string_agg(format('%I',key),',' ORDER BY key),string_agg(format('%I=excluded.%I',key,key),',' ORDER BY key)
  INTO cols,updates FROM jsonb_object_keys(row_data) AS key;
  clause:='';
  IF p_conflict IS NOT NULL THEN
   IF p_conflict !~ '^[a-z_]+(,[a-z_]+)*$' THEN RAISE EXCEPTION 'Invalid fact conflict'; END IF;
   SELECT string_agg(format('%I',v),',') INTO conflicts FROM unnest(string_to_array(p_conflict,',')) AS v;
   clause:=format(' ON CONFLICT (%s) DO %s',conflicts,CASE WHEN p_ignore THEN 'NOTHING' ELSE 'UPDATE SET '||updates END);
  END IF;
  EXECUTE format('INSERT INTO public.%I (%s) SELECT %s FROM jsonb_populate_record(NULL::public.%I,$1)%s',p_table,cols,cols,p_table,clause) USING row_data;
 END LOOP;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.clause_write_fact(p_id text,p_owner text,
 p_table text,p_payload jsonb,p_conflict text,p_ignore boolean,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;cols text;conflicts text;updates text;clause text;field text;head text;j clause_jobs;p_account text;
BEGIN
 IF NOT clause_guard(p_id,p_owner) THEN RETURN false; END IF;
 SELECT * INTO j FROM clause_jobs WHERE id=p_id; p_account:=j.account_id;
 IF p_table<>ALL(ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history',
 'market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations',
 'market_observations','player_match_observations','league_rule_snapshots','player_round_history_checks',
 'rival_finance_evidence','complete_history_baselines','league_context_observations','player_membership_observations']) THEN RAISE EXCEPTION 'Invalid fact table'; END IF;
 -- Match PostgREST's default merge identity for mutable source catalogs.
 IF p_conflict IS NULL AND p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
  p_conflict:='id';
 END IF;
 IF p_observed IS NULL OR p_observed>now()+interval '60 seconds' THEN RAISE EXCEPTION 'Invalid source time'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
  IF jsonb_typeof(row_data)<>'object' OR octet_length(row_data::text)>1048576 THEN RAISE EXCEPTION 'Invalid fact row'; END IF;
  IF row_data ? 'account_id' AND row_data->>'account_id' IS DISTINCT FROM p_account THEN RAISE EXCEPTION 'Foreign fact account'; END IF;
  IF row_data ? 'championship_id' AND row_data->>'championship_id' IS DISTINCT FROM j.context->>'championship_id'
     THEN RAISE EXCEPTION 'Foreign fact league'; END IF;
  FOR field IN SELECT jsonb_object_keys(row_data) LOOP
   IF field ~* '(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)' OR NOT EXISTS(
    SELECT 1 FROM pg_attribute WHERE attrelid=('public.'||p_table)::regclass AND attname=field AND attnum>0 AND NOT attisdropped)
    THEN RAISE EXCEPTION 'Invalid fact field'; END IF;
  END LOOP;
  IF p_table='player_history' AND to_regprocedure('public.price_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM price_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_match_observations' AND to_regprocedure('public.match_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM match_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='rival_finance_evidence' AND to_regprocedure('public.finance_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM finance_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_membership_observations' THEN
   PERFORM membership_write(row_data,coalesce(p_ignore,false)); CONTINUE;
  END IF;
  IF p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
   head:=NULL;
   IF coalesce(row_data->>'id','')='' THEN RAISE EXCEPTION 'Missing fact identity'; END IF;
   INSERT INTO worker_fact_heads(table_name,entity_id,observed_at) VALUES(p_table,row_data->>'id',p_observed)
   ON CONFLICT(table_name,entity_id) DO UPDATE SET observed_at=excluded.observed_at
   WHERE worker_fact_heads.observed_at<=excluded.observed_at RETURNING entity_id INTO head;
   IF head IS NULL THEN CONTINUE; END IF;
  END IF;
  SELECT string_agg(format('%I',key),',' ORDER BY key),string_agg(format('%I=excluded.%I',key,key),',' ORDER BY key)
  INTO cols,updates FROM jsonb_object_keys(row_data) AS key;
  clause:='';
  IF p_conflict IS NOT NULL THEN
   IF p_conflict !~ '^[a-z_]+(,[a-z_]+)*$' THEN RAISE EXCEPTION 'Invalid fact conflict'; END IF;
   SELECT string_agg(format('%I',v),',') INTO conflicts FROM unnest(string_to_array(p_conflict,',')) AS v;
   clause:=format(' ON CONFLICT (%s) DO %s',conflicts,CASE WHEN p_ignore THEN 'NOTHING' ELSE 'UPDATE SET '||updates END);
  END IF;
  EXECUTE format('INSERT INTO public.%I (%s) SELECT %s FROM jsonb_populate_record(NULL::public.%I,$1)%s',p_table,cols,cols,p_table,clause) USING row_data;
 END LOOP;
 RETURN true;
END $$;
ANALYZE public.match_history_entities;
ANALYZE public.match_history_states;
ANALYZE public.match_history_times;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Normalize repeated historical facts: finance; first/last confirmations.
BEGIN;
SET LOCAL lock_timeout='5s';
SET LOCAL statement_timeout='120s';
SET LOCAL transaction_timeout='150s';
LOCK TABLE public.rival_finance_evidence IN ACCESS EXCLUSIVE MODE;
ALTER TABLE public.rival_finance_evidence RENAME TO rival_finance_evidence_legacy;
-- Bulk history scans use sequential reads and typed comparisons, not JSON conversion.
SET LOCAL enable_indexscan=off;
SET LOCAL enable_bitmapscan=off;
SET LOCAL work_mem='64MB';
SET LOCAL max_parallel_workers_per_gather=0;
CREATE TEMP TABLE finance_retained ON COMMIT DROP AS
 SELECT (original).* FROM (
 SELECT o AS original,(observed_at IS NULL OR NOT isfinite(observed_at)) AS uncertain,
 ROW(payload) AS fact,
 lag(ROW(payload)) OVER w AS preceding,
 lead(ROW(payload)) OVER w AS following
 FROM public.rival_finance_evidence_legacy o
 WINDOW w AS (PARTITION BY account_id,championship_id,competition_id,season,evidence_type,source_id ORDER BY observed_at)
 ) periods WHERE uncertain OR fact IS DISTINCT FROM preceding OR fact IS DISTINCT FROM following;
ANALYZE finance_retained;
SET LOCAL enable_indexscan=DEFAULT;
SET LOCAL enable_bitmapscan=DEFAULT;
SET LOCAL work_mem=DEFAULT;
SET LOCAL max_parallel_workers_per_gather=DEFAULT;

CREATE TABLE public.finance_history_entities(entity_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,account_id text NOT NULL CHECK(length(btrim(account_id))>0),championship_id text NOT NULL CHECK(length(btrim(championship_id))>0),competition_id text NOT NULL DEFAULT 'unknown',season text NOT NULL CHECK(length(btrim(season))>0),evidence_type text NOT NULL CHECK(evidence_type IN ('awards','rules','movements','team','coverage','eligibility','notifications')),source_id text NOT NULL CHECK(length(btrim(source_id))>0),UNIQUE NULLS NOT DISTINCT(account_id,championship_id,competition_id,season,evidence_type,source_id));
CREATE INDEX finance_history_scope ON public.finance_history_entities(championship_id,competition_id,season,account_id,evidence_type,source_id);
CREATE TABLE public.finance_history_states(state_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,entity_id bigint NOT NULL REFERENCES public.finance_history_entities ON DELETE CASCADE,signature text NOT NULL,payload jsonb NOT NULL CHECK(jsonb_typeof(payload)='object' AND octet_length(payload::text)<=1048576),UNIQUE(state_id,entity_id));
CREATE INDEX finance_history_state_lookup ON public.finance_history_states(entity_id,signature);
CREATE TABLE public.finance_history_times(entity_id bigint NOT NULL REFERENCES public.finance_history_entities ON DELETE CASCADE,state_id bigint NOT NULL,observed_at timestamptz NOT NULL CHECK(isfinite(observed_at)),PRIMARY KEY(entity_id,observed_at),FOREIGN KEY(state_id,entity_id) REFERENCES public.finance_history_states(state_id,entity_id) ON DELETE CASCADE);
INSERT INTO public.finance_history_entities(account_id,championship_id,competition_id,season,evidence_type,source_id) SELECT DISTINCT account_id,championship_id,competition_id,season,evidence_type,source_id FROM public.rival_finance_evidence_legacy;
ANALYZE public.finance_history_entities;
INSERT INTO public.finance_history_states(entity_id,signature,payload) SELECT DISTINCT e.entity_id,md5(jsonb_build_array(o.payload)::text),o.payload FROM finance_retained o JOIN public.finance_history_entities e ON e.account_id=o.account_id AND e.championship_id=o.championship_id AND e.competition_id=o.competition_id AND e.season=o.season AND e.evidence_type=o.evidence_type AND e.source_id=o.source_id;
ANALYZE public.finance_history_states;
INSERT INTO public.finance_history_times(entity_id,state_id,observed_at) SELECT e.entity_id,s.state_id,o.observed_at FROM finance_retained o JOIN public.finance_history_entities e ON e.account_id=o.account_id AND e.championship_id=o.championship_id AND e.competition_id=o.competition_id AND e.season=o.season AND e.evidence_type=o.evidence_type AND e.source_id=o.source_id JOIN public.finance_history_states s ON s.entity_id=e.entity_id AND s.signature=md5(jsonb_build_array(o.payload)::text) AND s.payload IS NOT DISTINCT FROM o.payload;
DO $$ DECLARE columns text; BEGIN
 SELECT string_agg(CASE WHEN attname=ANY(ARRAY['account_id','championship_id','competition_id','season','evidence_type','source_id']) THEN 'e.' WHEN attname=ANY(ARRAY['payload']) THEN 's.' ELSE 't.' END||quote_ident(attname),',' ORDER BY attnum) INTO columns
 FROM pg_attribute WHERE attrelid='public.rival_finance_evidence_legacy'::regclass AND attnum>0 AND NOT attisdropped;
 EXECUTE 'CREATE VIEW public.rival_finance_evidence WITH(security_invoker=true) AS SELECT '||columns||' FROM public.finance_history_times t JOIN public.finance_history_entities e USING(entity_id) JOIN public.finance_history_states s ON s.state_id=t.state_id';
 IF EXISTS((SELECT to_jsonb(o) FROM finance_retained o EXCEPT ALL SELECT to_jsonb(v) FROM public.rival_finance_evidence v)
 UNION ALL (SELECT to_jsonb(v) FROM public.rival_finance_evidence v EXCEPT ALL SELECT to_jsonb(o) FROM finance_retained o)) THEN RAISE EXCEPTION 'rival_finance_evidence reconstruction mismatch'; END IF;
END $$;
CREATE FUNCTION public.finance_history_write(p_payload jsonb,p_conflict text DEFAULT NULL,p_ignore boolean DEFAULT false) RETURNS boolean
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE item jsonb;r public.rival_finance_evidence; previous jsonb; e bigint;s bigint; fields text[];
BEGIN
 IF p_payload IS NULL OR jsonb_typeof(p_payload) NOT IN ('array','object') THEN RAISE EXCEPTION 'Invalid history payload'; END IF;
 fields:=CASE WHEN p_conflict IS NULL THEN NULL ELSE string_to_array(p_conflict,',') END;
 IF fields IS NOT NULL AND fields IS DISTINCT FROM ARRAY['account_id','championship_id','competition_id','season','evidence_type','source_id','observed_at']  THEN RAISE EXCEPTION 'Unsupported history conflict'; END IF;
 FOR item IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
 IF jsonb_typeof(item)<>'object' OR EXISTS(SELECT 1 FROM jsonb_object_keys(item) k WHERE k<>ALL(ARRAY['account_id','championship_id','competition_id','season','evidence_type','source_id','payload','observed_at'])) THEN RAISE EXCEPTION 'Invalid history fields'; END IF;
 r:=jsonb_populate_record(NULL::public.rival_finance_evidence,jsonb_build_object('competition_id','unknown')||item);
 r.season := public.record_season(r.season);
 IF EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=r.championship_id) THEN CONTINUE; END IF;
 IF r.account_id IS NULL OR r.championship_id IS NULL OR r.competition_id IS NULL OR r.season IS NULL OR r.evidence_type IS NULL OR r.source_id IS NULL OR r.payload IS NULL OR r.observed_at IS NULL THEN RAISE EXCEPTION 'Missing history value' USING ERRCODE='23502'; END IF;
 PERFORM pg_advisory_xact_lock(hashtextextended('finance'||jsonb_build_array(r.account_id,r.championship_id,r.competition_id,r.season,r.evidence_type,r.source_id)::text,0));
 previous:=NULL;
 IF fields IS NOT NULL THEN
SELECT to_jsonb(v) INTO previous FROM public.rival_finance_evidence v WHERE v.account_id=r.account_id AND v.championship_id=r.championship_id AND v.competition_id=r.competition_id AND v.season=r.season AND v.evidence_type=r.evidence_type AND v.source_id=r.source_id AND v.observed_at=r.observed_at;
 END IF;
 IF previous IS NOT NULL THEN
 IF p_ignore THEN CONTINUE; END IF;
 r:=jsonb_populate_record(NULL::public.rival_finance_evidence,previous||item);
 END IF;
 IF r.account_id IS NULL OR r.championship_id IS NULL OR r.competition_id IS NULL OR r.season IS NULL OR r.evidence_type IS NULL OR r.source_id IS NULL OR r.payload IS NULL OR r.observed_at IS NULL THEN RAISE EXCEPTION 'Missing history value' USING ERRCODE='23502'; END IF;
SELECT entity_id INTO e FROM finance_history_entities e WHERE e.account_id IS NOT DISTINCT FROM r.account_id AND e.championship_id IS NOT DISTINCT FROM r.championship_id AND e.competition_id IS NOT DISTINCT FROM r.competition_id AND e.season IS NOT DISTINCT FROM r.season AND e.evidence_type IS NOT DISTINCT FROM r.evidence_type AND e.source_id IS NOT DISTINCT FROM r.source_id;
IF e IS NULL THEN INSERT INTO finance_history_entities(account_id,championship_id,competition_id,season,evidence_type,source_id) VALUES(r.account_id,r.championship_id,r.competition_id,r.season,r.evidence_type,r.source_id) RETURNING entity_id INTO e; END IF;
SELECT state_id INTO s FROM finance_history_states s WHERE s.entity_id=e AND s.signature=md5(jsonb_build_array(r.payload)::text) AND s.payload IS NOT DISTINCT FROM r.payload;
IF s IS NULL THEN INSERT INTO finance_history_states(entity_id,signature,payload) VALUES(e,md5(jsonb_build_array(r.payload)::text),r.payload) RETURNING state_id INTO s; END IF;
IF previous IS NOT NULL THEN UPDATE finance_history_times SET state_id=s WHERE entity_id=e AND observed_at=r.observed_at; ELSE INSERT INTO finance_history_times VALUES(e,s,r.observed_at); END IF;

-- Keep both endpoints of consecutive identical states, never merge A/B/A.
DELETE FROM finance_history_times t USING (
 SELECT observed_at,state_id,lag(state_id) OVER w AS preceding,lead(state_id) OVER w AS following,
 observed_at IS NOT NULL AND isfinite(observed_at) AS eligible FROM finance_history_times WHERE entity_id=e
 WINDOW w AS (ORDER BY observed_at)
) interior WHERE t.entity_id=e AND t.observed_at=interior.observed_at AND interior.eligible
 AND interior.state_id=interior.preceding AND interior.state_id=interior.following;
END LOOP; RETURN true; END $$;
REVOKE ALL ON FUNCTION public.finance_history_write(jsonb,text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.finance_history_write(jsonb,text,boolean) TO service_role;
ALTER TABLE public.finance_history_entities ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.finance_history_entities FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.finance_history_entities TO service_role;
ALTER TABLE public.finance_history_states ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.finance_history_states FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.finance_history_states TO service_role;
ALTER TABLE public.finance_history_times ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.finance_history_times FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.finance_history_times TO service_role;
GRANT USAGE,SELECT ON SEQUENCE public.finance_history_entities_entity_id_seq TO service_role;
GRANT USAGE,SELECT ON SEQUENCE public.finance_history_states_state_id_seq TO service_role;
REVOKE ALL ON public.rival_finance_evidence FROM PUBLIC,anon,authenticated;
GRANT SELECT ON public.rival_finance_evidence TO service_role;
CREATE OR REPLACE VIEW public.rival_finance_evidence_latest WITH(security_invoker=true) AS
 SELECT e.account_id,e.championship_id,e.season,e.evidence_type,e.source_id,t.observed_at,s.payload,e.competition_id
 FROM public.finance_history_entities e
 JOIN LATERAL (SELECT observed_at,state_id FROM public.finance_history_times WHERE entity_id=e.entity_id ORDER BY observed_at DESC LIMIT 1) t ON true
 JOIN public.finance_history_states s ON s.state_id=t.state_id;
DROP TABLE public.rival_finance_evidence_legacy;
CREATE OR REPLACE FUNCTION public.worker_write_fact(p_account text,p_key text,p_owner text,p_generation bigint,
 p_table text,p_payload jsonb,p_conflict text,p_ignore boolean,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;cols text;conflicts text;updates text;clause text;field text;head text;j worker_jobs;
BEGIN
 PERFORM 1 FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN false; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=p_account AND resource_key=p_key;
 IF p_table<>ALL(ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history',
 'market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations',
 'market_observations','player_match_observations','league_rule_snapshots','player_round_history_checks',
 'rival_finance_evidence','complete_history_baselines','league_context_observations','player_membership_observations']) THEN RAISE EXCEPTION 'Invalid fact table'; END IF;
 -- Match PostgREST's default merge identity for mutable source catalogs.
 IF p_conflict IS NULL AND p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
  p_conflict:='id';
 END IF;
 IF p_observed IS NULL OR p_observed>now()+interval '60 seconds' THEN RAISE EXCEPTION 'Invalid source time'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
  IF jsonb_typeof(row_data)<>'object' OR octet_length(row_data::text)>1048576 THEN RAISE EXCEPTION 'Invalid fact row'; END IF;
  IF row_data ? 'account_id' AND row_data->>'account_id' IS DISTINCT FROM p_account THEN RAISE EXCEPTION 'Foreign fact account'; END IF;
  IF row_data ? 'championship_id' AND row_data->>'championship_id' IS DISTINCT FROM j.descriptor->'context'->>'championship_id'
    AND j.descriptor->>'handler'<>'get_active_championships' THEN RAISE EXCEPTION 'Foreign fact league'; END IF;
  FOR field IN SELECT jsonb_object_keys(row_data) LOOP
   IF field ~* '(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)' OR NOT EXISTS(
    SELECT 1 FROM pg_attribute WHERE attrelid=('public.'||p_table)::regclass AND attname=field AND attnum>0 AND NOT attisdropped)
    THEN RAISE EXCEPTION 'Invalid fact field'; END IF;
  END LOOP;
  IF p_table='player_history' AND to_regprocedure('public.price_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM price_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_match_observations' AND to_regprocedure('public.match_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM match_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='rival_finance_evidence' AND to_regprocedure('public.finance_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM finance_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_membership_observations' THEN
   PERFORM membership_write(row_data,coalesce(p_ignore,false)); CONTINUE;
  END IF;
  IF p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
   head:=NULL;
   IF coalesce(row_data->>'id','')='' THEN RAISE EXCEPTION 'Missing fact identity'; END IF;
   INSERT INTO worker_fact_heads(table_name,entity_id,observed_at) VALUES(p_table,row_data->>'id',p_observed)
   ON CONFLICT(table_name,entity_id) DO UPDATE SET observed_at=excluded.observed_at
   WHERE worker_fact_heads.observed_at<=excluded.observed_at RETURNING entity_id INTO head;
   IF head IS NULL THEN CONTINUE; END IF;
  END IF;
  SELECT string_agg(format('%I',key),',' ORDER BY key),string_agg(format('%I=excluded.%I',key,key),',' ORDER BY key)
  INTO cols,updates FROM jsonb_object_keys(row_data) AS key;
  clause:='';
  IF p_conflict IS NOT NULL THEN
   IF p_conflict !~ '^[a-z_]+(,[a-z_]+)*$' THEN RAISE EXCEPTION 'Invalid fact conflict'; END IF;
   SELECT string_agg(format('%I',v),',') INTO conflicts FROM unnest(string_to_array(p_conflict,',')) AS v;
   clause:=format(' ON CONFLICT (%s) DO %s',conflicts,CASE WHEN p_ignore THEN 'NOTHING' ELSE 'UPDATE SET '||updates END);
  END IF;
  EXECUTE format('INSERT INTO public.%I (%s) SELECT %s FROM jsonb_populate_record(NULL::public.%I,$1)%s',p_table,cols,cols,p_table,clause) USING row_data;
 END LOOP;
 RETURN true;
END $$;
CREATE OR REPLACE FUNCTION public.clause_write_fact(p_id text,p_owner text,
 p_table text,p_payload jsonb,p_conflict text,p_ignore boolean,p_observed timestamptz)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE row_data jsonb;cols text;conflicts text;updates text;clause text;field text;head text;j clause_jobs;p_account text;
BEGIN
 IF NOT clause_guard(p_id,p_owner) THEN RETURN false; END IF;
 SELECT * INTO j FROM clause_jobs WHERE id=p_id; p_account:=j.account_id;
 IF p_table<>ALL(ARRAY['championships','real_clubs','players','user_teams','user_team_history','player_history',
 'market_transactions','round_dream_team','player_daily_snapshots','auction_observations','bid_observations',
 'market_observations','player_match_observations','league_rule_snapshots','player_round_history_checks',
 'rival_finance_evidence','complete_history_baselines','league_context_observations','player_membership_observations']) THEN RAISE EXCEPTION 'Invalid fact table'; END IF;
 -- Match PostgREST's default merge identity for mutable source catalogs.
 IF p_conflict IS NULL AND p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
  p_conflict:='id';
 END IF;
 IF p_observed IS NULL OR p_observed>now()+interval '60 seconds' THEN RAISE EXCEPTION 'Invalid source time'; END IF;
 FOR row_data IN SELECT value FROM jsonb_array_elements(CASE WHEN jsonb_typeof(p_payload)='array' THEN p_payload ELSE jsonb_build_array(p_payload) END) LOOP
  IF jsonb_typeof(row_data)<>'object' OR octet_length(row_data::text)>1048576 THEN RAISE EXCEPTION 'Invalid fact row'; END IF;
  IF row_data ? 'account_id' AND row_data->>'account_id' IS DISTINCT FROM p_account THEN RAISE EXCEPTION 'Foreign fact account'; END IF;
  IF row_data ? 'championship_id' AND row_data->>'championship_id' IS DISTINCT FROM j.context->>'championship_id'
     THEN RAISE EXCEPTION 'Foreign fact league'; END IF;
  FOR field IN SELECT jsonb_object_keys(row_data) LOOP
   IF field ~* '(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)' OR NOT EXISTS(
    SELECT 1 FROM pg_attribute WHERE attrelid=('public.'||p_table)::regclass AND attname=field AND attnum>0 AND NOT attisdropped)
    THEN RAISE EXCEPTION 'Invalid fact field'; END IF;
  END LOOP;
  IF p_table='player_history' AND to_regprocedure('public.price_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM price_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_match_observations' AND to_regprocedure('public.match_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM match_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='rival_finance_evidence' AND to_regprocedure('public.finance_history_write(jsonb,text,boolean)') IS NOT NULL THEN PERFORM finance_history_write(row_data,p_conflict,p_ignore); CONTINUE; END IF;
  IF p_table='player_membership_observations' THEN
   PERFORM membership_write(row_data,coalesce(p_ignore,false)); CONTINUE;
  END IF;
  IF p_table=ANY(ARRAY['championships','real_clubs','players','user_teams']) THEN
   head:=NULL;
   IF coalesce(row_data->>'id','')='' THEN RAISE EXCEPTION 'Missing fact identity'; END IF;
   INSERT INTO worker_fact_heads(table_name,entity_id,observed_at) VALUES(p_table,row_data->>'id',p_observed)
   ON CONFLICT(table_name,entity_id) DO UPDATE SET observed_at=excluded.observed_at
   WHERE worker_fact_heads.observed_at<=excluded.observed_at RETURNING entity_id INTO head;
   IF head IS NULL THEN CONTINUE; END IF;
  END IF;
  SELECT string_agg(format('%I',key),',' ORDER BY key),string_agg(format('%I=excluded.%I',key,key),',' ORDER BY key)
  INTO cols,updates FROM jsonb_object_keys(row_data) AS key;
  clause:='';
  IF p_conflict IS NOT NULL THEN
   IF p_conflict !~ '^[a-z_]+(,[a-z_]+)*$' THEN RAISE EXCEPTION 'Invalid fact conflict'; END IF;
   SELECT string_agg(format('%I',v),',') INTO conflicts FROM unnest(string_to_array(p_conflict,',')) AS v;
   clause:=format(' ON CONFLICT (%s) DO %s',conflicts,CASE WHEN p_ignore THEN 'NOTHING' ELSE 'UPDATE SET '||updates END);
  END IF;
  EXECUTE format('INSERT INTO public.%I (%s) SELECT %s FROM jsonb_populate_record(NULL::public.%I,$1)%s',p_table,cols,cols,p_table,clause) USING row_data;
 END LOOP;
 RETURN true;
END $$;
ANALYZE public.finance_history_entities;
ANALYZE public.finance_history_states;
ANALYZE public.finance_history_times;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Internal worker reads receive current metadata for unchanged versions, without chunks.
CREATE OR REPLACE FUNCTION public.worker_read_cached(p_account text,p_versions jsonb DEFAULT '{}')
RETURNS jsonb LANGUAGE plpgsql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE result jsonb;
BEGIN
 result:=public.worker_read(p_account,p_versions);
 RETURN result || jsonb_build_object('unchanged',coalesce((
 SELECT jsonb_agg(jsonb_build_object('key',s.resource_key,'manifest',to_jsonb(s)-'descriptor'))
 FROM public.worker_snapshots s JOIN jsonb_each_text(p_versions) v ON v.key=s.resource_key AND v.value=s.version::text
 WHERE s.account_id=p_account),'[]'::jsonb));
END $$;
REVOKE ALL ON FUNCTION public.worker_read_cached(text,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_read_cached(text,jsonb) TO service_role;
-- Keep legacy checkpoint read/write API compatible; new writers receive a tiny acknowledgement.
CREATE OR REPLACE FUNCTION public.worker_checkpoint_ack(p_account text,p_key text,p_owner text,p_generation bigint,p_request text,p_response jsonb)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 IF p_response IS NULL THEN RAISE EXCEPTION 'Missing checkpoint payload'; END IF;
 RETURN public.worker_checkpoint(p_account,p_key,p_owner,p_generation,p_request,p_response) IS NOT NULL;
END $$;
REVOKE ALL ON FUNCTION public.worker_checkpoint_ack(text,text,text,bigint,text,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_checkpoint_ack(text,text,text,bigint,text,jsonb) TO service_role;
NOTIFY pgrst,'reload schema';

CREATE OR REPLACE VIEW public.rival_finance_evidence_versions WITH(security_invoker=true) AS
 SELECT e.account_id,e.championship_id,e.season,e.evidence_type,e.source_id,t.observed_at,e.competition_id,t.state_id
 FROM public.finance_history_entities e
 JOIN LATERAL (SELECT observed_at,state_id FROM public.finance_history_times WHERE entity_id=e.entity_id ORDER BY observed_at DESC LIMIT 1) t ON true;
REVOKE ALL ON public.rival_finance_evidence_versions FROM PUBLIC,anon,authenticated;
GRANT SELECT ON public.rival_finance_evidence_versions TO service_role;
NOTIFY pgrst,'reload schema';

-- Sampled operational metadata only; no request payloads or credentials.
BEGIN;
ALTER TABLE public.worker_jobs ADD COLUMN activity jsonb;
ALTER TABLE public.worker_jobs ADD COLUMN activity_at timestamptz;
ALTER TABLE public.worker_jobs ADD CONSTRAINT worker_jobs_activity_size CHECK
 (activity IS NULL OR (jsonb_typeof(activity)='object' AND octet_length(activity::text)<=2048));
CREATE INDEX worker_jobs_active_monitor ON public.worker_jobs(lease_until,owner) WHERE owner IS NOT NULL;

-- Keep the route list aligned with Python's explicit diagnostic allowlists.
CREATE FUNCTION public.worker_activity_valid(p_activity jsonb) RETURNS boolean
LANGUAGE plpgsql IMMUTABLE SECURITY INVOKER SET search_path='' AS $$
BEGIN
 IF NOT coalesce(jsonb_typeof(p_activity)='object' AND octet_length(p_activity::text)<=1536
 AND p_activity ?& ARRAY['phase','route','method','started_at','sequence','run_id']
 AND (p_activity-ARRAY['phase','route','method','started_at','sequence','run_id'])='{}'::jsonb
 AND jsonb_typeof(p_activity->'phase')='string'
 AND p_activity->>'phase' IN ('starting','processing','source_wait','source_request','database','publishing')
 AND ((p_activity->'route'='null'::jsonb AND p_activity->'method'='null'::jsonb)
  OR (jsonb_typeof(p_activity->'route')='string' AND p_activity->>'route'=ANY(ARRAY[
  '/1/championship/information',
  '/1/league/championshipteams',
  '/1/league/getdtconfig',
  '/1/league/information',
  '/1/league/matches',
  '/1/league/players',
  '/1/league/rounds',
  '/1/locker/pressroom',
  '/1/market/myplayers',
  '/1/market/players',
  '/1/market/rosterbids',
  '/1/match/list',
  '/1/notification/list',
  '/1/notification/unread',
  '/1/player/fullprofile',
  '/1/player/summary',
  '/1/ranking/round',
  '/1/user/information',
  '/1/userteam/availables',
  '/1/userteam/dreamteam',
  '/1/userteam/information',
  '/1/userteam/lineup',
  '/1/userteam/moneymovements',
  '/1/userteam/nightmareteam',
  '/1/userteam/roster',
  '/1/userteam/roundlineup',
  '/1/userteam/rounds',
  '/2/championship/teams',
  '/2/league/list',
  '/2/league/matches',
  '/2/locker/news',
  '/2/player/matches',
  '/2/user/activechampionships',
  '/5/league/championshipplayers',
  '/5/strategy/availables',
  'auction_observations',
  'bid_observations',
  'championships',
  'complete_history_baselines',
  'finance_history_states',
  'league_context_observations',
  'league_rule_snapshots',
  'market_observations',
  'market_transactions',
  'player_daily_snapshots',
  'player_history',
  'player_match_observations',
  'player_membership_observations',
  'player_round_dataset',
  'player_round_history_checks',
  'players',
  'real_clubs',
  'rival_finance_evidence',
  'rival_finance_evidence_latest',
  'rival_finance_evidence_versions',
  'round_dream_team',
  'rpc/clause_claim',
  'rpc/clause_cleanup',
  'rpc/clause_observe',
  'rpc/clause_retire_context',
  'rpc/worker_admin_monitor',
  'rpc/worker_checkpoint',
  'rpc/worker_checkpoint_ack',
  'rpc/worker_claim',
  'rpc/worker_cleanup_batch',
  'rpc/worker_enqueue_batch',
  'rpc/worker_guard',
  'rpc/worker_guard_activity',
  'rpc/worker_maintenance',
  'rpc/worker_prepare_source',
  'rpc/worker_publish',
  'rpc/worker_publish_child',
  'rpc/worker_read',
  'rpc/worker_read_cached',
  'rpc/worker_release',
  'rpc/worker_write_fact',
  'user_team_history',
  'user_teams',
  'worker_accounts',
  'worker_checkpoints',
  'worker_chunks',
  'worker_health',
  'worker_jobs',
  'worker_schedule_policy',
  'worker_snapshots'
 ])
   AND jsonb_typeof(p_activity->'method')='string' AND p_activity->>'method' IN ('GET','POST','PATCH','DELETE')))
 AND jsonb_typeof(p_activity->'started_at')='string'
 AND p_activity->>'started_at' ~ '^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}(\.[0-9]{1,6})?(Z|[+]00:00)$'
 AND jsonb_typeof(p_activity->'sequence')='number' AND p_activity->>'sequence' ~ '^[0-9]{1,15}$'
 AND jsonb_typeof(p_activity->'run_id')='string'
 AND p_activity->>'run_id' ~ '^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$',false) THEN RETURN false; END IF;
 PERFORM (p_activity->>'started_at')::timestamptz;
 RETURN true;
EXCEPTION WHEN invalid_datetime_format OR datetime_field_overflow THEN RETURN false;
END $$;

-- Existing clients keep worker_guard(). New clients piggyback activity on the
-- same lease-renewal requests; no second write or acquisition timer is added.
CREATE FUNCTION public.worker_guard_activity(p_account text,p_key text,p_owner text,p_generation bigint,
 p_checkpoint jsonb DEFAULT NULL,p_activity jsonb DEFAULT NULL)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 IF p_activity IS NOT NULL AND NOT public.worker_activity_valid(p_activity) THEN
  RAISE EXCEPTION 'Invalid worker activity';
 END IF;
 UPDATE worker_jobs j SET lease_until=now()+interval '60 seconds',checkpoint=coalesce(p_checkpoint,j.checkpoint),
 activity=CASE WHEN p_activity IS NOT NULL AND
  (j.activity IS NULL OR j.activity->>'owner' IS DISTINCT FROM p_owner
   OR j.activity->>'run_id' IS DISTINCT FROM j.run_id::text
   OR (p_activity->>'sequence')::bigint>=coalesce((j.activity->>'sequence')::bigint,-1))
  THEN p_activity||jsonb_build_object('owner',p_owner) ELSE j.activity END,
 activity_at=CASE WHEN p_activity IS NOT NULL AND
  (j.activity IS NULL OR j.activity->>'owner' IS DISTINCT FROM p_owner
   OR j.activity->>'run_id' IS DISTINCT FROM j.run_id::text
   OR (p_activity->>'sequence')::bigint>=coalesce((j.activity->>'sequence')::bigint,-1))
  THEN now() ELSE j.activity_at END
 FROM worker_accounts a WHERE j.account_id=p_account AND j.resource_key=p_key AND j.owner=p_owner
 AND j.lease_until>now() AND a.account_id=j.account_id AND a.enabled AND a.auth_status='active'
 AND a.generation=p_generation AND j.generation=p_generation
 AND (p_activity IS NULL OR p_activity->>'run_id'=j.run_id::text)
 AND NOT(a.excluded_leagues ? (j.descriptor->'context'->>'championship_id'))
 AND public.worker_finance_context_matches(j.descriptor,a.verified_leagues->(j.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=j.descriptor->'context'->>'championship_id')
 AND EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now());
 RETURN FOUND;
END $$;

-- Cross-account operational view. Only the trusted R server may execute this;
-- it independently verifies the signed-in administrator before every read.
CREATE FUNCTION public.worker_admin_monitor(p_account text) RETURNS jsonb
LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 WITH recent AS MATERIALIZED (
  SELECT h.*,l.lease_until AS leader_lease
  FROM worker_health h LEFT JOIN worker_leader l ON l.owner=h.id AND l.lease_until>now()
  WHERE h.heartbeat>now()-interval '180 seconds'
 ), running AS MATERIALIZED (
  SELECT j.account_id,j.resource_key,j.owner,j.run_id,j.started_at,j.lease_until,
   j.activity,j.activity_at,j.descriptor->>'handler' AS handler,split_part(j.owner,':',1) AS worker_id,
   CASE WHEN public.worker_activity_valid(j.activity-'owner')
    AND j.activity->>'owner'=j.owner AND j.activity->>'run_id'=j.run_id::text
    AND j.activity_at IS NOT NULL THEN true ELSE false END AS activity_valid
  FROM worker_jobs j JOIN recent h ON h.id=split_part(j.owner,':',1)
  WHERE j.owner IS NOT NULL AND j.lease_until>now() AND h.leader_lease>now()
 ), jobs AS MATERIALIZED (
  SELECT account_id,worker_id,started_at,resource_key,
   jsonb_build_object('job_id',left(resource_key,12),
    'worker_id',CASE WHEN worker_id ~ '^[0-9a-fA-F-]{8,64}$' THEN worker_id ELSE left(md5(worker_id),16) END,
    'lane',CASE WHEN split_part(owner,':',2) ~ '^[0-9]{1,2}$' THEN split_part(owner,':',2) ELSE '?' END,
    'account_ref',left(md5(account_id),12),
    'handler',CASE WHEN handler ~ '^(get_|read_|fm_worker_)[a-z_]{1,80}$'
      THEN handler ELSE 'unknown' END,
    'started_at',started_at,'lease_until',lease_until,
    'activity',CASE WHEN activity_valid THEN jsonb_build_object(
      'phase',activity->>'phase','route',activity->'route','method',activity->'method',
      'started_at',activity->>'started_at','reported_at',activity_at,
      'fresh',activity_at>now()-interval '30 seconds') ELSE NULL END) AS item
  FROM running ORDER BY (account_id=p_account) DESC,started_at,resource_key LIMIT 128
 ), workers AS MATERIALIZED (
  SELECT h.id,h.heartbeat,jsonb_build_object(
   'worker_id',CASE WHEN h.id ~ '^[0-9a-fA-F-]{8,64}$' THEN h.id ELSE left(md5(h.id),16) END,
   'status',CASE WHEN h.leader_lease>now() THEN 'leader' WHEN h.status='standby' THEN 'standby' ELSE 'recent' END,
   'heartbeat',h.heartbeat,'lease_until',h.leader_lease,'requests',h.requests,'jobs',h.jobs,
   'active_jobs',(SELECT count(*) FROM running j WHERE j.worker_id=h.id)) AS item
  FROM recent h ORDER BY (h.leader_lease>now()) DESC NULLS LAST,h.heartbeat DESC,h.id LIMIT 64
 )
 SELECT jsonb_build_object(
  'checked_at',now(),'heartbeat_timeout_seconds',180,'activity_sample_seconds',15,
  'summary',jsonb_build_object('live_workers',(SELECT count(*) FROM recent),
   'working_workers',(SELECT count(DISTINCT worker_id) FROM running),
   'active_jobs',(SELECT count(*) FROM running),
   'retained_workers',(SELECT count(*) FROM worker_health WHERE heartbeat<=now()-interval '180 seconds'),
   'expired_jobs',(SELECT count(*) FROM worker_jobs WHERE owner IS NOT NULL AND lease_until<=now())),
  'workers',coalesce((SELECT jsonb_agg(item ORDER BY heartbeat DESC,id) FROM workers),'[]'::jsonb),
  'current',jsonb_build_object('active_jobs',(SELECT count(*) FROM running WHERE account_id=p_account),
   'jobs',coalesce((SELECT jsonb_agg(item ORDER BY started_at,resource_key) FROM jobs WHERE account_id=p_account),'[]'::jsonb)),
  'others',jsonb_build_object('active_jobs',(SELECT count(*) FROM running WHERE account_id<>p_account),
   'jobs',coalesce((SELECT jsonb_agg(item ORDER BY started_at,resource_key) FROM jobs WHERE account_id<>p_account),'[]'::jsonb)),
  'limits',jsonb_build_object('workers_truncated',(SELECT count(*)>64 FROM recent),
   'jobs_truncated',(SELECT count(*)>128 FROM running)))
 WHERE p_account IS NOT NULL AND length(trim(p_account)) BETWEEN 1 AND 128;
$$;
REVOKE ALL ON FUNCTION public.worker_activity_valid(jsonb),
 public.worker_guard_activity(text,text,text,bigint,jsonb,jsonb),public.worker_admin_monitor(text)
 FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_activity_valid(jsonb),
 public.worker_guard_activity(text,text,text,bigint,jsonb,jsonb),public.worker_admin_monitor(text)
 TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

BEGIN;

ALTER TABLE public.worker_jobs ADD COLUMN league_refresh_at timestamptz;

CREATE FUNCTION public.worker_league_refresh(
 p_account text, p_league text, p_team text, p_players text[] DEFAULT '{}',
 p_core boolean DEFAULT true, p_observed_request timestamptz DEFAULT NULL
) RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts; requested timestamptz:=coalesce(p_observed_request,clock_timestamp()); affected integer;
BEGIN
 IF coalesce(p_league,'')='' OR coalesce(p_team,'')='' OR cardinality(p_players)>64
  OR requested>clock_timestamp() OR requested<now()-interval '1 hour' THEN RETURN 0; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active'
  OR NOT(a.verified_leagues ? p_league) OR a.excluded_leagues ? p_league
  OR EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=p_league) THEN RETURN 0; END IF;
 UPDATE worker_jobs j SET
  league_refresh_at=requested, requested_at=greatest(j.requested_at,requested),
  due_at=CASE WHEN j.owner IS NULL AND j.last_error IS NULL THEN least(j.due_at,now()) ELSE j.due_at END
 WHERE j.account_id=p_account AND j.generation=a.generation AND j.descriptor->'context'->>'championship_id'=p_league
  AND ((p_core AND (
   (j.descriptor->>'handler' IN ('get_championship_players','get_championship_pressroom')
    AND j.descriptor->'context'->>'user_team_id'='')
   OR (j.descriptor->>'handler' IN ('get_user_team_info','get_market_players','get_players_from_team','get_financial_snapshot')
    AND j.descriptor->'context'->>'user_team_id'=p_team)))
   OR (j.descriptor->>'handler'='get_player_summary' AND j.descriptor->'context'->>'user_team_id'=p_team
    AND j.descriptor->'context'->>'player_id'=ANY(p_players)))
  AND NOT EXISTS(SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) AS scope(field)
   WHERE a.verified_leagues->p_league->>field NOT IN ('','unknown')
    AND coalesce(j.descriptor->'context'->>field,'unknown') NOT IN ('','unknown',a.verified_leagues->p_league->>field))
  AND NOT public.worker_has_resolved_peer(p_account,j.descriptor)
  AND coalesce(j.league_refresh_at,'-infinity')<requested
  AND (p_observed_request IS NULL OR NOT EXISTS(
   SELECT 1 FROM worker_snapshots snap WHERE snap.account_id=j.account_id AND snap.resource_key=j.resource_key
    AND snap.observed_at>=requested AND snap.status IN ('ok','empty')))
  AND (NOT p_core OR cardinality(p_players)>0 OR p_observed_request IS NOT NULL
       OR coalesce(j.league_refresh_at,'-infinity')<=requested-interval '5 seconds');
 GET DIAGNOSTICS affected=ROW_COUNT;
 IF affected=0 AND p_core AND cardinality(p_players)=0 AND EXISTS(
  SELECT 1 FROM worker_jobs j WHERE j.account_id=p_account AND j.generation=a.generation
   AND j.descriptor->'context'->>'championship_id'=p_league AND j.descriptor->'context'->>'user_team_id'=p_team
   AND j.descriptor->>'handler'='get_user_team_info' AND j.league_refresh_at>requested-interval '5 seconds'
 ) THEN RETURN 1; END IF;
 RETURN affected;
END $$;

-- A run that started before the request publishes using its own source clock
-- and remains due for one follow-up. A completed post-request run consumes it.
CREATE FUNCTION public.worker_consume_league_refresh() RETURNS trigger
LANGUAGE plpgsql SECURITY INVOKER SET search_path='' AS $$
BEGIN
 IF OLD.started_at>=OLD.league_refresh_at THEN NEW.league_refresh_at:=NULL; END IF;
 RETURN NEW;
END $$;
CREATE TRIGGER worker_consume_league_refresh BEFORE UPDATE OF run_id ON public.worker_jobs
 FOR EACH ROW WHEN (OLD.league_refresh_at IS NOT NULL AND OLD.run_id IS DISTINCT FROM NEW.run_id)
 EXECUTE FUNCTION public.worker_consume_league_refresh();
REVOKE ALL ON FUNCTION public.worker_consume_league_refresh() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_consume_league_refresh() TO service_role;

CREATE OR REPLACE FUNCTION public.worker_claim(p_owner text,p_foreground boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE j worker_jobs;candidate worker_jobs;
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 FOR candidate IN
 WITH dispatched AS MATERIALIZED (
  SELECT account_id,descriptor->>'handler' handler,max(started_at) served_at FROM worker_jobs GROUP BY 1,2)
 SELECT q.* FROM worker_jobs q JOIN worker_accounts a USING(account_id)
 JOIN dispatched d ON d.account_id=q.account_id AND d.handler=q.descriptor->>'handler'
 WHERE a.enabled AND a.auth_status='active' AND q.generation=a.generation AND q.due_at<=now()
 AND (q.owner IS NULL OR q.lease_until<now())
 AND (NOT p_foreground OR q.descriptor->>'handler' NOT IN
   ('fm_worker_finances','get_acquisition_capacity','get_team_acquisition_capacity','get_financial_snapshot'))
 AND NOT(a.excluded_leagues ? (q.descriptor->'context'->>'championship_id'))
 AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues b WHERE b.championship_id=q.descriptor->'context'->>'championship_id')
 AND (q.checked_at IS NULL OR q.checked_at + make_interval(secs=>CASE WHEN
 (a.quiet_start<a.quiet_end AND extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start AND extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end)
 OR (a.quiet_start>a.quiet_end AND (extract(hour FROM now() AT TIME ZONE a.timezone)>=a.quiet_start OR extract(hour FROM now() AT TIME ZONE a.timezone)<a.quiet_end))
 THEN greatest(q.interval_seconds,3600) ELSE 0 END)<=now())
 -- The short lane prefers core observations, then helps other short reads. The other lane gives each due
 -- query family a turn, so a recurring minute job or 527 player jobs cannot
 -- indefinitely exclude catalogs, history or accounting. One-lane installs
 -- retain the same family fairness across core and background work.
 ORDER BY CASE WHEN q.league_refresh_at IS NOT NULL AND q.descriptor->>'handler'<>'get_financial_snapshot' THEN 0
               WHEN q.league_refresh_at IS NOT NULL THEN 1 ELSE 2 END,
 CASE WHEN p_foreground AND (public.worker_request_priority(q.descriptor->>'handler')>=9 OR q.descriptor->>'handler'='get_clause_transfer_summary') THEN 0 ELSE 1 END,
 d.served_at NULLS FIRST,a.last_dispatched NULLS FIRST,
 CASE WHEN p_foreground AND q.interval_seconds<=60 THEN 0 ELSE 1 END,q.due_at,q.account_id,q.resource_key
 LOOP
 IF NOT public.worker_finance_context_matches(candidate.descriptor,(SELECT verified_leagues->(candidate.descriptor->'context'->>'championship_id') FROM worker_accounts WHERE account_id=candidate.account_id))
 OR public.worker_has_resolved_peer(candidate.account_id,candidate.descriptor) THEN CONTINUE; END IF;
 SELECT * INTO j FROM worker_jobs WHERE account_id=candidate.account_id AND resource_key=candidate.resource_key
 AND generation=candidate.generation AND descriptor=candidate.descriptor AND due_at<=now() AND (owner IS NULL OR lease_until<now()) FOR UPDATE SKIP LOCKED;
 IF j.account_id IS NULL THEN CONTINUE; END IF;
 UPDATE worker_accounts SET last_dispatched=now() WHERE account_id=j.account_id;
 UPDATE worker_jobs SET owner=p_owner,started_at=now(),lease_until=now()+interval '60 seconds',attempts=attempts+1
 WHERE account_id=j.account_id AND resource_key=j.resource_key RETURNING * INTO j;
 RETURN to_jsonb(j);
 END LOOP;
 RETURN NULL;
END $$;

REVOKE ALL ON FUNCTION public.worker_league_refresh(text,text,text,text[],boolean,timestamptz) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_league_refresh(text,text,text,text[],boolean,timestamptz) TO service_role;
NOTIFY pgrst,'reload schema';

COMMIT;

BEGIN;
CREATE FUNCTION public.clause_reconcile_completed_bids(
 p_context jsonb,p_history_key text,p_history_version uuid,p_balance_key text,p_balance_version uuid,p_matches jsonb
) RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE history_at timestamptz; balance_at timestamptz; affected integer;
BEGIN
 IF jsonb_typeof(p_matches) IS DISTINCT FROM 'array' THEN RETURN 0; END IF;
 IF jsonb_array_length(p_matches) NOT BETWEEN 1 AND 64 THEN RETURN 0; END IF;
 SELECT observed_at INTO history_at FROM worker_snapshots
 WHERE account_id=p_context->>'account_id' AND resource_key=p_history_key AND version=p_history_version
  AND handler='get_championship_pressroom' AND status='ok' AND completeness<>'partial'
  AND context=p_context||'{"user_team_id":"","player_id":""}'::jsonb;
 SELECT observed_at INTO balance_at FROM worker_snapshots
 WHERE account_id=p_context->>'account_id' AND resource_key=p_balance_key AND version=p_balance_version
  AND handler='get_user_team_info' AND status='ok' AND completeness<>'partial'
  AND context=p_context||'{"player_id":""}'::jsonb;
 IF history_at IS NULL OR balance_at IS NULL OR greatest(history_at,balance_at)>now() THEN RETURN 0; END IF;
 PERFORM clause_team_lock(p_context);
 UPDATE clause_jobs j SET state='succeeded',reserved_amount=0,reserved_slot=0,
  result_code='market_purchase_confirmed',finished_at=now(),updated_at=now(),owner=NULL,lease_until=NULL
 FROM jsonb_to_recordset(p_matches) AS t(job_id text,player_id text,buyer_team_id text,seller_team_id text,price numeric,created timestamptz)
 WHERE j.id=t.job_id AND j.account_id=p_context->>'account_id' AND clause_same_team(j.context,p_context)
  AND j.kind='manual' AND j.mode='bid' AND j.state IN ('accepted','uncertain','dispatched')
  AND j.player_id=t.player_id AND t.buyer_team_id=p_context->>'user_team_id'
  AND coalesce(t.seller_team_id,'')=coalesce(j.original_owner,'') AND t.price=j.max_price
  AND t.created>=j.dispatched_at-interval '2 seconds' AND t.created<=history_at
  AND balance_at>greatest(t.created,j.dispatched_at);
 GET DIAGNOSTICS affected=ROW_COUNT;
 RETURN affected;
END $$;
REVOKE ALL ON FUNCTION public.clause_reconcile_completed_bids(jsonb,text,uuid,text,uuid,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.clause_reconcile_completed_bids(jsonb,text,uuid,text,uuid,jsonb) TO service_role;
CREATE OR REPLACE FUNCTION public.clause_reconcile_reservations(p_context jsonb,p_facts jsonb) RETURNS void
 LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 PERFORM clause_check_facts(p_context,p_facts);PERFORM clause_team_lock(p_context);
 UPDATE clause_jobs j SET state='succeeded',reserved_amount=0,reserved_slot=0,
  finished_at=coalesce(finished_at,now()),updated_at=now(),owner=NULL,lease_until=NULL
 WHERE j.account_id=p_context->>'account_id' AND clause_same_team(j.context,p_context)
 AND j.state IN ('accepted','uncertain','dispatched') AND j.dispatched_at IS NOT NULL
 AND (p_facts->>'financial_observed_at')::timestamptz>j.dispatched_at
 AND (CASE WHEN j.mode IN ('bid','offer','modify') THEN EXISTS(
  SELECT 1 FROM jsonb_array_elements(p_facts->'offers') o WHERE o->>'player_id'=j.player_id AND (o->>'price')::numeric=j.max_price)
  OR (j.mode='bid' AND EXISTS(SELECT 1 FROM jsonb_array_elements(coalesce(p_facts->'transactions','[]')) tx
   WHERE tx->>'player_id'=j.player_id AND tx->>'buyer_team_id'=p_context->>'user_team_id'
   AND coalesce(tx->>'seller_team_id','')=j.original_owner
   AND (j.original_owner='' OR tx->>'is_clause'='false')
   AND (tx->>'price')::numeric=j.max_price
   AND (tx->>'created')::timestamptz>=j.dispatched_at-interval '2 seconds'
   AND (tx->>'created')::timestamptz<(p_facts->>'financial_observed_at')::timestamptz))
 ELSE EXISTS(SELECT 1 FROM jsonb_array_elements(coalesce(p_facts->'transactions','[]')) tx
  WHERE tx->>'player_id'=j.player_id AND tx->>'buyer_team_id'=p_context->>'user_team_id'
  AND (tx->>'created')::timestamptz>=j.dispatched_at-interval '2 seconds'
  AND (tx->>'price')::numeric=coalesce(j.actual_price,j.max_price)) END);
 UPDATE clause_jobs j SET state='cancelled',result_code='another_buyer_confirmed',reserved_amount=0,reserved_slot=0,
  finished_at=now(),updated_at=now(),owner=NULL,lease_until=NULL
 WHERE j.account_id=p_context->>'account_id' AND clause_same_team(j.context,p_context)
 AND j.state IN ('scheduled','preparing','uncertain') AND EXISTS(
  SELECT 1 FROM jsonb_array_elements(coalesce(p_facts->'transactions','[]')) tx WHERE tx->>'player_id'=j.player_id
  AND coalesce(tx->>'buyer_team_id','')<>p_context->>'user_team_id'
  AND (tx->>'created')::timestamptz>j.created_at);
 PERFORM clause_forget_if_idle(p_context->>'account_id');
END $$;

-- Claim and dispatch a manually confirmed offer under the same lock as the
-- scheduled purchase lane. Futmondo decides ordinary bid eligibility.
CREATE OR REPLACE FUNCTION public.clause_dispatch_manual_offer(
 p_id text, p_context jsonb, p_mode text, p_player jsonb, p_price numeric,
 p_capacity jsonb DEFAULT NULL
) RETURNS text
LANGUAGE plpgsql SECURITY INVOKER SET search_path = public, pg_temp AS $$
DECLARE
 field text;
 held_amount numeric;
 held_slots integer;
 busy boolean;
 same_player boolean;
BEGIN
 FOREACH field IN ARRAY ARRAY['account_id','championship_id','user_team_id','competition_id','season','scoring_version','player_id'] LOOP
  IF coalesce(p_context->>field,'') IN ('','unknown') THEN RETURN 'clause_context_unverified'; END IF;
 END LOOP;
 IF p_id IS NULL OR p_id !~ '^[a-f0-9]{32}$' OR p_mode IS NULL OR p_mode NOT IN ('bid','offer')
 OR p_price IS NULL OR NOT (p_price>0 AND p_price<=1e16)
 OR p_context->>'player_id' IS DISTINCT FROM p_player->>'id' THEN RETURN 'clause_invalid_request'; END IF;

 PERFORM clause_team_lock(p_context);
 SELECT coalesce(sum(j.reserved_amount),0),coalesce(sum(j.reserved_slot),0),
  coalesce(bool_or(j.state IN ('preparing','dispatched','uncertain')),false),
  coalesce(bool_or(j.player_id=p_context->>'player_id'),false)
 INTO held_amount,held_slots,busy,same_player
 FROM clause_jobs j
 WHERE j.account_id=p_context->>'account_id' AND clause_same_team(j.context,p_context)
 AND j.state IN ('scheduled','preparing','dispatched','uncertain','accepted');
 IF busy OR same_player THEN RETURN 'clause_team_busy'; END IF;
 IF (SELECT count(*) FROM clause_jobs WHERE account_id=p_context->>'account_id'
     AND state IN ('scheduled','preparing','dispatched','uncertain','accepted'))>=256 THEN RETURN 'clause_queue_capacity'; END IF;
 IF held_amount>0 OR held_slots>0 THEN
  -- Only an existing local reservation needs a capacity comparison. The
  -- deadline belongs to the saved source observation and is never renewed.
  IF p_capacity->>'status' IS DISTINCT FROM 'ok' OR p_capacity->'roster'->>'status' IS DISTINCT FROM 'ok'
  OR NOT coalesce((p_capacity->>'valid_until')::numeric > extract(epoch from now()),false)
  OR p_capacity->'funds'->>'spendable_budget' IS NULL OR p_capacity->'funds'->>'api_bid_limit' IS NULL
  OR p_capacity->'roster'->>'effective_count' IS NULL OR p_capacity->'roster'->>'cap' IS NULL
  OR p_capacity->'outstanding'->>'count' IS NULL THEN RETURN 'clause_reservation_capacity_unavailable'; END IF;
  IF (p_capacity->'roster'->>'effective_count')::integer+(p_capacity->'outstanding'->>'count')::integer+held_slots
     >=(p_capacity->'roster'->>'cap')::integer THEN RETURN 'clause_offer_capacity'; END IF;
  IF p_price+held_amount>(p_capacity->'funds'->>'spendable_budget')::numeric
     OR p_price>(p_capacity->'funds'->>'api_bid_limit')::numeric THEN RETURN 'clause_offer_funds'; END IF;
 END IF;

 INSERT INTO clause_jobs(id,account_id,context,kind,mode,player_id,player_slug,player_name,
  original_owner,max_price,reserved_amount,reserved_slot,opens_at,due_at,expires_at,
  state,actual_price,attempts,dispatched_at,lease_until)
 VALUES(p_id,p_context->>'account_id',p_context,'manual',p_mode,p_player->>'id',
  left(coalesce(p_player->>'slug',''),256),left(coalesce(p_player->>'name','Player'),256),
  coalesce(p_player->>'owner_id',''),p_price,p_price,1,now(),now(),now()+interval '5 minutes',
  'dispatched',p_price,1,now(),now()+interval '60 seconds')
 ON CONFLICT (id) DO NOTHING;
 IF NOT FOUND THEN RETURN 'clause_request_conflict'; END IF;
 INSERT INTO clause_attempts(job_id,attempt) VALUES(p_id,1);
 RETURN 'dispatched';
END;
$$;

REVOKE ALL ON FUNCTION public.clause_dispatch_manual_offer(text,jsonb,text,jsonb,numeric,jsonb) FROM PUBLIC, anon, authenticated;
GRANT EXECUTE ON FUNCTION public.clause_dispatch_manual_offer(text,jsonb,text,jsonb,numeric,jsonb) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;
BEGIN;
SET LOCAL lock_timeout = '5s';
CREATE FUNCTION public.clause_reconcile_active_offers(
 p_context jsonb,p_market_key text,p_market_version uuid,p_balance_key text,p_balance_version uuid,p_matches jsonb
) RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE market_at timestamptz; balance_at timestamptz; affected integer;
BEGIN
 IF jsonb_typeof(p_matches) IS DISTINCT FROM 'array' THEN RETURN 0; END IF;
 IF jsonb_array_length(p_matches) NOT BETWEEN 1 AND 64 THEN RETURN 0; END IF;
 SELECT observed_at INTO market_at FROM worker_snapshots
 WHERE account_id=p_context->>'account_id' AND resource_key=p_market_key AND version=p_market_version
  AND handler='get_market_players' AND status='ok' AND completeness<>'partial'
  AND context=p_context||'{"player_id":""}'::jsonb;
 SELECT observed_at INTO balance_at FROM worker_snapshots
 WHERE account_id=p_context->>'account_id' AND resource_key=p_balance_key AND version=p_balance_version
  AND handler='get_user_team_info' AND status='ok' AND completeness<>'partial'
  AND context=p_context||'{"player_id":""}'::jsonb;
 IF market_at IS NULL OR balance_at IS NULL OR greatest(market_at,balance_at)>now() THEN RETURN 0; END IF;
 PERFORM clause_team_lock(p_context);
 UPDATE clause_jobs j SET state='succeeded',reserved_amount=0,reserved_slot=0,
  result_code='active_offer_confirmed',finished_at=now(),updated_at=now(),owner=NULL,lease_until=NULL
 FROM jsonb_to_recordset(p_matches) AS o(job_id text,player_id text,bid_id text,price numeric)
 WHERE j.id=o.job_id AND j.account_id=p_context->>'account_id' AND clause_same_team(j.context,p_context)
  AND j.kind='manual' AND j.mode IN ('bid','offer','modify') AND j.state IN ('accepted','uncertain','dispatched')
  AND j.player_id=o.player_id AND nullif(o.bid_id,'') IS NOT NULL AND o.price=j.max_price
  AND least(market_at,balance_at)>j.dispatched_at;
 GET DIAGNOSTICS affected=ROW_COUNT;
 RETURN affected;
END $$;
REVOKE ALL ON FUNCTION public.clause_reconcile_active_offers(jsonb,text,uuid,text,uuid,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.clause_reconcile_active_offers(jsonb,text,uuid,text,uuid,jsonb) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;
BEGIN;
CREATE TABLE IF NOT EXISTS public.lineup_schedule_plans (
 id text PRIMARY KEY CHECK (id ~ '^[a-f0-9]{32}$'),
 context jsonb NOT NULL,
 round_id text NOT NULL,
 kickoff timestamptz NOT NULL,
 baseline jsonb NOT NULL,
 stages jsonb NOT NULL CHECK (jsonb_typeof(stages) = 'array' AND octet_length(stages::text) <= 131072),
 doubtful boolean NOT NULL,
 encrypted_token text,
 credential_id text,
 stage_index integer NOT NULL DEFAULT 0,
 outcomes jsonb NOT NULL DEFAULT '[]',
 state text NOT NULL DEFAULT 'queued' CHECK (state IN ('queued','preparing','dispatched','uncertain','saved','cancelled','expired','failed')),
 code text NOT NULL DEFAULT '',
 due_at timestamptz NOT NULL DEFAULT now(),
 owner text,
 lease_until timestamptz,
 dispatched_at timestamptz,
 updated_at timestamptz NOT NULL DEFAULT now()
);
CREATE UNIQUE INDEX IF NOT EXISTS lineup_schedule_active_team ON public.lineup_schedule_plans
 ((context->>'account_id'), (context->>'championship_id'), (context->>'user_team_id'))
 WHERE state IN ('queued','preparing','dispatched','uncertain');
CREATE INDEX IF NOT EXISTS lineup_schedule_due ON public.lineup_schedule_plans (due_at)
 WHERE state IN ('queued','preparing','dispatched','uncertain');
CREATE INDEX IF NOT EXISTS lineup_schedule_team_history ON public.lineup_schedule_plans
 ((context->>'account_id'), (context->>'championship_id'), (context->>'user_team_id'), updated_at DESC);
CREATE INDEX IF NOT EXISTS lineup_schedule_retention ON public.lineup_schedule_plans (updated_at)
 WHERE state IN ('saved','cancelled','expired','failed');
CREATE TABLE IF NOT EXISTS public.lineup_schedule_manual (
 scope text PRIMARY KEY, request_id text NOT NULL, expires_at timestamptz NOT NULL
);
CREATE TABLE IF NOT EXISTS public.lineup_schedule_evidence (
 plan_id text NOT NULL REFERENCES public.lineup_schedule_plans(id) ON DELETE CASCADE,
 resource text NOT NULL CHECK(resource IN ('/1/userteam/lineup','/1/userteam/roster','/1/userteam/information',
   '/5/strategy/availables','/2/user/activechampionships','/2/league/list','/2/league/matches')),
 observed_at timestamptz NOT NULL,
 valid_until timestamptz NOT NULL CHECK (valid_until >= observed_at),
 payload jsonb NOT NULL CHECK (octet_length(payload::text) <= 8388608),
 PRIMARY KEY(plan_id,resource)
);
CREATE INDEX IF NOT EXISTS lineup_schedule_evidence_expiry ON public.lineup_schedule_evidence (valid_until);
ALTER TABLE public.lineup_schedule_plans ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.lineup_schedule_manual ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.lineup_schedule_evidence ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.lineup_schedule_plans, public.lineup_schedule_manual, public.lineup_schedule_evidence FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.lineup_schedule_plans, public.lineup_schedule_manual, public.lineup_schedule_evidence TO service_role;

CREATE OR REPLACE FUNCTION public.lineup_schedule_scope(p_context jsonb) RETURNS text
LANGUAGE sql IMMUTABLE SECURITY INVOKER SET search_path = '' AS $$
 SELECT jsonb_build_array(p_context->>'account_id',p_context->>'championship_id',p_context->>'user_team_id')::text
$$;

CREATE OR REPLACE FUNCTION public.lineup_schedule_read(p_context jsonb) RETURNS jsonb
LANGUAGE sql SECURITY INVOKER SET search_path = '' AS $$
 SELECT to_jsonb(p)-'encrypted_token'-'credential_id'-'owner'-'lease_until'-'baseline'
 FROM public.lineup_schedule_plans p
 WHERE context->>'account_id'=p_context->>'account_id' AND context->>'championship_id'=p_context->>'championship_id'
   AND context->>'user_team_id'=p_context->>'user_team_id'
 ORDER BY (state IN ('queued','preparing','dispatched','uncertain')) DESC,updated_at DESC LIMIT 1
$$;

CREATE OR REPLACE FUNCTION public.lineup_schedule_admit(p_id text,p_context jsonb,p_round text,p_kickoff timestamptz,
 p_baseline jsonb,p_stages jsonb,p_doubtful boolean,p_token text,p_credential text) RETURNS boolean
LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
DECLARE team_scope text := public.lineup_schedule_scope(p_context); stage jsonb; idx integer := 0;
  due timestamptz; previous_due timestamptz; field text; players text[] := '{}'; player text;
BEGIN
 PERFORM pg_advisory_xact_lock(hashtextextended(team_scope, 0));
 IF EXISTS (SELECT 1 FROM public.lineup_schedule_plans WHERE id=p_id AND context=p_context) THEN RETURN true; END IF;
 FOREACH field IN ARRAY ARRAY['account_id','championship_id','user_team_id','competition_id','season','scoring_version'] LOOP
  IF coalesce(p_context->>field,'') IN ('','unknown') OR length(p_context->>field)>256 THEN RETURN false; END IF;
 END LOOP;
 IF p_kickoff<=clock_timestamp() OR coalesce(p_round,'')='' OR p_token IS NULL OR p_credential IS NULL
    OR length(p_token)>8192 OR jsonb_typeof(p_stages) IS DISTINCT FROM 'array'
    OR jsonb_array_length(p_stages) NOT BETWEEN 2 AND 256
    OR EXISTS (SELECT 1 FROM public.lineup_schedule_manual WHERE lineup_schedule_manual.scope=team_scope AND expires_at>clock_timestamp())
    OR EXISTS (SELECT 1 FROM public.lineup_schedule_plans p WHERE p.context->>'account_id'=p_context->>'account_id'
       AND p.context->>'championship_id'=p_context->>'championship_id' AND p.context->>'user_team_id'=p_context->>'user_team_id'
       AND p.state IN ('queued','preparing','dispatched','uncertain')) THEN RETURN false; END IF;
 FOR stage IN SELECT value FROM jsonb_array_elements(p_stages) LOOP
  player := stage->>'player_id';
  due := (stage->>'due_at')::timestamptz;
  IF jsonb_typeof(stage#>'{lineup,starters}') IS DISTINCT FROM 'array'
     OR jsonb_array_length(stage#>'{lineup,starters}')<>11
     OR jsonb_typeof(stage#>'{lineup,bench}') IS DISTINCT FROM 'array'
     OR jsonb_array_length(stage#>'{lineup,bench}')<>4 OR coalesce(stage#>>'{lineup,strategy}','')=''
     OR (idx=0 AND (player IS DISTINCT FROM '' OR due IS NOT NULL))
     OR (idx>0 AND (coalesce(player,'')='' OR player=ANY(players) OR due IS NULL OR due>=p_kickoff OR due<previous_due)) THEN
      RETURN false;
  END IF;
  players := array_append(players,player); previous_due := due; idx := idx+1;
 END LOOP;
 INSERT INTO public.lineup_schedule_plans(id,context,round_id,kickoff,baseline,stages,doubtful,encrypted_token,credential_id)
 VALUES(p_id,p_context,p_round,p_kickoff,p_baseline,p_stages,p_doubtful,p_token,p_credential);
 RETURN true;
END $$;

CREATE OR REPLACE FUNCTION public.lineup_schedule_claim(p_owner text) RETURNS jsonb
LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
DECLARE job public.lineup_schedule_plans;
BEGIN
 IF NOT EXISTS (SELECT 1 FROM public.worker_leader WHERE id=1 AND owner=p_owner AND lease_until>clock_timestamp()) THEN RETURN NULL; END IF;
 SELECT * INTO job FROM public.lineup_schedule_plans p WHERE state IN ('queued','preparing','dispatched','uncertain')
  AND due_at<=statement_timestamp() AND (p.owner IS NULL OR p.lease_until<=statement_timestamp())
  ORDER BY due_at LIMIT 1 FOR UPDATE SKIP LOCKED;
 IF NOT FOUND THEN RETURN NULL; END IF;
 IF job.kickoff<=clock_timestamp() AND job.state IN ('queued','preparing') THEN
  UPDATE public.lineup_schedule_plans SET state='expired',code='kickoff',owner=NULL,lease_until=NULL,
   encrypted_token=NULL,credential_id=NULL,updated_at=clock_timestamp() WHERE id=job.id;
  RETURN NULL;
 END IF;
 UPDATE public.lineup_schedule_plans SET owner=p_owner,lease_until=clock_timestamp()+interval '100 seconds',
  state=CASE WHEN state IN ('dispatched','uncertain') THEN 'uncertain' ELSE 'preparing' END
  WHERE id=job.id RETURNING * INTO job;
 RETURN to_jsonb(job);
END $$;

CREATE OR REPLACE FUNCTION public.lineup_schedule_dispatch(p_id text,p_index integer,p_owner text,p_until timestamptz) RETURNS boolean
LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
BEGIN
 UPDATE public.lineup_schedule_plans p SET state='dispatched',dispatched_at=clock_timestamp(),updated_at=clock_timestamp()
 WHERE id=p_id AND stage_index=p_index AND state='preparing' AND owner=p_owner AND lease_until>clock_timestamp()
  AND clock_timestamp()<least(kickoff,p_until) AND EXISTS
   (SELECT 1 FROM public.worker_leader WHERE id=1 AND owner=p_owner AND lease_until>clock_timestamp());
 RETURN FOUND;
END $$;

CREATE OR REPLACE FUNCTION public.lineup_schedule_settle(p_id text,p_index integer,p_owner text,p_code text,p_due timestamptz DEFAULT NULL) RETURNS boolean
LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
DECLARE job public.lineup_schedule_plans; next_index integer; next_due timestamptz; next_state text;
BEGIN
 SELECT * INTO job FROM public.lineup_schedule_plans WHERE id=p_id AND stage_index=p_index AND owner=p_owner
  AND lease_until>clock_timestamp() FOR UPDATE;
 IF NOT FOUND THEN RETURN false; END IF;
 next_index := job.stage_index;
 IF p_code IN ('saved','unchanged') AND (job.state IN ('dispatched','uncertain') AND p_code='saved' OR job.state='preparing' AND p_code='unchanged') THEN
  next_index := next_index + 1;
  next_state := CASE WHEN next_index=jsonb_array_length(job.stages) THEN 'saved' ELSE 'queued' END;
  next_due := (job.stages->next_index->>'due_at')::timestamptz;
 ELSIF p_code IN ('waiting_for_ownership','source_unavailable') AND job.state='preparing' THEN
  next_state := CASE WHEN clock_timestamp()>=job.kickoff THEN 'expired' ELSE 'queued' END;
  next_due := least(job.kickoff,p_due);
 ELSIF p_code='uncertain' AND job.state IN ('dispatched','uncertain') THEN
  next_state := 'uncertain'; next_due := least(job.kickoff,p_due);
 ELSIF p_code IN ('readback_mismatch','rejected','readback_unverified','auth_unavailable') AND job.state IN ('dispatched','uncertain') THEN
  next_state := 'failed';
 ELSIF p_code IN ('round_changed','lineup_changed','context_changed','lineup_unavailable','auth_unavailable') AND job.state='preparing' THEN
  next_state := CASE WHEN p_code IN ('round_changed','lineup_changed','context_changed') THEN 'cancelled' ELSE 'failed' END;
 ELSE RETURN false;
 END IF;
 UPDATE public.lineup_schedule_plans SET stage_index=next_index,state=next_state,code=p_code,
  outcomes=CASE WHEN next_index>job.stage_index THEN outcomes||jsonb_build_array(jsonb_build_object('code',p_code,'at',clock_timestamp(),'dispatched_at',job.dispatched_at)) ELSE outcomes END,
  due_at=coalesce(next_due,clock_timestamp()),owner=NULL,lease_until=NULL,updated_at=clock_timestamp(),
  dispatched_at=CASE WHEN next_state IN ('uncertain','failed') THEN dispatched_at ELSE NULL END,
  encrypted_token=CASE WHEN next_state IN ('queued','uncertain') THEN encrypted_token ELSE NULL END,
  credential_id=CASE WHEN next_state IN ('queued','uncertain') THEN credential_id ELSE NULL END WHERE id=p_id;
 RETURN true;
END $$;

CREATE OR REPLACE FUNCTION public.lineup_schedule_manual_begin(p_context jsonb,p_request text,p_confirmed text DEFAULT NULL)
RETURNS text LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
DECLARE team_scope text:=public.lineup_schedule_scope(p_context); job public.lineup_schedule_plans;
BEGIN
 PERFORM pg_advisory_xact_lock(hashtextextended(team_scope,0));
 IF EXISTS(SELECT 1 FROM public.lineup_schedule_manual WHERE scope=team_scope AND request_id<>p_request AND expires_at>clock_timestamp()) THEN
  RETURN 'busy';
 END IF;
 SELECT * INTO job FROM public.lineup_schedule_plans p WHERE p.context->>'account_id'=p_context->>'account_id'
  AND p.context->>'championship_id'=p_context->>'championship_id' AND p.context->>'user_team_id'=p_context->>'user_team_id'
  AND p.state IN ('queued','preparing','dispatched','uncertain') FOR UPDATE;
 IF FOUND THEN
  IF job.state IN ('dispatched','uncertain') THEN RETURN 'busy'; END IF;
  IF job.id IS DISTINCT FROM p_confirmed THEN RETURN 'confirm:'||job.id; END IF;
  UPDATE public.lineup_schedule_plans SET state='cancelled',code='manual_save',owner=NULL,lease_until=NULL,
   encrypted_token=NULL,credential_id=NULL,updated_at=clock_timestamp() WHERE id=job.id;
 END IF;
 INSERT INTO public.lineup_schedule_manual VALUES(team_scope,p_request,clock_timestamp()+interval '120 seconds')
 ON CONFLICT(scope) DO UPDATE SET request_id=EXCLUDED.request_id,expires_at=EXCLUDED.expires_at;
 RETURN 'ready';
END $$;

CREATE OR REPLACE FUNCTION public.lineup_schedule_manual_end(p_context jsonb,p_request text) RETURNS void
LANGUAGE sql SECURITY INVOKER SET search_path = '' AS $$
 DELETE FROM public.lineup_schedule_manual WHERE scope=public.lineup_schedule_scope(p_context) AND request_id=p_request
$$;

CREATE OR REPLACE FUNCTION public.lineup_schedule_cancel(p_context jsonb,p_id text) RETURNS boolean
LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
BEGIN
 UPDATE public.lineup_schedule_plans SET state='cancelled',code='user_cancelled',owner=NULL,lease_until=NULL,
  encrypted_token=NULL,credential_id=NULL,updated_at=clock_timestamp()
 WHERE id=p_id AND context->>'account_id'=p_context->>'account_id' AND context->>'championship_id'=p_context->>'championship_id'
  AND context->>'user_team_id'=p_context->>'user_team_id' AND state IN ('queued','preparing');
 RETURN FOUND;
END $$;

CREATE OR REPLACE FUNCTION public.lineup_schedule_cleanup() RETURNS void
LANGUAGE sql SECURITY INVOKER SET search_path = '' AS $$
 DELETE FROM public.lineup_schedule_manual WHERE expires_at<clock_timestamp();
 DELETE FROM public.lineup_schedule_evidence WHERE valid_until<clock_timestamp()-interval '1 day';
 DELETE FROM public.lineup_schedule_plans WHERE state IN ('saved','cancelled','expired','failed') AND updated_at<clock_timestamp()-interval '90 days';
$$;

DO $$ DECLARE signature regprocedure;
BEGIN
 FOR signature IN SELECT p.oid::regprocedure FROM pg_proc p JOIN pg_namespace n ON n.oid=p.pronamespace
  WHERE n.nspname='public' AND left(p.proname,16)='lineup_schedule_'
 LOOP
  EXECUTE format('REVOKE ALL ON FUNCTION %s FROM PUBLIC,anon,authenticated',signature);
  EXECUTE format('GRANT EXECUTE ON FUNCTION %s TO service_role',signature);
 END LOOP;
END $$;
NOTIFY pgrst, 'reload schema';
COMMIT;

BEGIN;
CREATE OR REPLACE FUNCTION public.lineup_schedule_admit_plan(p_id text,p_context jsonb,p_round text,p_kickoff timestamptz,
 p_baseline jsonb,p_stages jsonb,p_doubtful boolean,p_token text,p_credential text,p_confirmed text DEFAULT NULL) RETURNS text
LANGUAGE plpgsql SECURITY INVOKER SET search_path = '' AS $$
DECLARE team_scope text := public.lineup_schedule_scope(p_context); stage jsonb; idx integer := 0;
  due timestamptz; first_due timestamptz; previous_due timestamptz; field text; players text[] := '{}'; player text;
  job public.lineup_schedule_plans;
BEGIN
 PERFORM pg_advisory_xact_lock(hashtextextended(team_scope, 0));
 IF EXISTS (SELECT 1 FROM public.lineup_schedule_plans WHERE id=p_id AND context=p_context) THEN RETURN 'ready'; END IF;
 FOREACH field IN ARRAY ARRAY['account_id','championship_id','user_team_id','competition_id','season','scoring_version'] LOOP
  IF coalesce(p_context->>field,'') IN ('','unknown') OR length(p_context->>field)>256 THEN RETURN 'invalid'; END IF;
 END LOOP;
 IF p_kickoff<=clock_timestamp() OR coalesce(p_round,'')='' OR p_token IS NULL OR p_credential IS NULL
    OR length(p_token)>8192 OR jsonb_typeof(p_stages) IS DISTINCT FROM 'array'
    OR jsonb_array_length(p_stages) NOT BETWEEN 1 AND 256 THEN RETURN 'invalid'; END IF;
 IF EXISTS (SELECT 1 FROM public.lineup_schedule_manual m WHERE m.scope=team_scope AND m.expires_at>clock_timestamp()) THEN
  RETURN 'busy';
 END IF;
 FOR stage IN SELECT value FROM jsonb_array_elements(p_stages) LOOP
  player := stage->>'player_id';
  due := (stage->>'due_at')::timestamptz;
  IF jsonb_typeof(stage#>'{lineup,starters}') IS DISTINCT FROM 'array'
     OR jsonb_array_length(stage#>'{lineup,starters}')<>11
     OR jsonb_typeof(stage#>'{lineup,bench}') IS DISTINCT FROM 'array'
     OR jsonb_array_length(stage#>'{lineup,bench}')<>4 OR coalesce(stage#>>'{lineup,strategy}','')=''
     OR player IS NULL
     OR (player='' AND (idx<>0 OR due IS NOT NULL OR jsonb_array_length(p_stages)<2))
     OR (player<>'' AND (player=ANY(players) OR due IS NULL OR due>=p_kickoff OR due<previous_due)) THEN
      RETURN 'invalid';
  END IF;
  IF idx=0 THEN first_due:=due; END IF;
  players := array_append(players,player); previous_due := due; idx := idx+1;
 END LOOP;
 SELECT * INTO job FROM public.lineup_schedule_plans p WHERE p.context->>'account_id'=p_context->>'account_id'
  AND p.context->>'championship_id'=p_context->>'championship_id' AND p.context->>'user_team_id'=p_context->>'user_team_id'
  AND p.state IN ('queued','preparing','dispatched','uncertain') FOR UPDATE;
 IF FOUND THEN
  IF job.state IN ('dispatched','uncertain') THEN RETURN 'busy'; END IF;
  IF job.id IS DISTINCT FROM p_confirmed THEN RETURN 'confirm:'||job.id; END IF;
  IF job.stage_index>0 AND p_baseline IS DISTINCT FROM (job.stages->(job.stage_index-1)->'lineup') THEN
    RETURN 'lineup_changed';
  END IF;
  UPDATE public.lineup_schedule_plans SET state='cancelled',code='replaced',owner=NULL,lease_until=NULL,
    encrypted_token=NULL,credential_id=NULL,updated_at=clock_timestamp() WHERE id=job.id;
 END IF;
 INSERT INTO public.lineup_schedule_plans(id,context,round_id,kickoff,baseline,stages,doubtful,encrypted_token,credential_id,due_at)
 VALUES(p_id,p_context,p_round,p_kickoff,p_baseline,p_stages,p_doubtful,p_token,p_credential,coalesce(first_due,clock_timestamp()));
 RETURN 'ready';
END $$;

REVOKE ALL ON FUNCTION public.lineup_schedule_admit_plan(text,jsonb,text,timestamptz,jsonb,jsonb,boolean,text,text,text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.lineup_schedule_admit_plan(text,jsonb,text,timestamptz,jsonb,jsonb,boolean,text,text,text) TO service_role;
NOTIFY pgrst, 'reload schema';
COMMIT;

BEGIN;
CREATE OR REPLACE FUNCTION public.clause_reconcile_completed_bids(
 p_context jsonb,p_history_key text,p_history_version uuid,p_balance_key text,p_balance_version uuid,p_matches jsonb
) RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE history_at timestamptz; balance_at timestamptz; affected integer;
BEGIN
 IF jsonb_typeof(p_matches) IS DISTINCT FROM 'array' THEN RETURN 0; END IF;
 IF jsonb_array_length(p_matches) NOT BETWEEN 1 AND 64 THEN RETURN 0; END IF;
 SELECT observed_at INTO history_at FROM worker_snapshots
 WHERE account_id=p_context->>'account_id' AND resource_key=p_history_key AND version=p_history_version
  AND handler='get_championship_pressroom' AND status='ok' AND completeness<>'partial'
  AND context=p_context||'{"user_team_id":"","player_id":""}'::jsonb;
 SELECT observed_at INTO balance_at FROM worker_snapshots
 WHERE account_id=p_context->>'account_id' AND resource_key=p_balance_key AND version=p_balance_version
  AND handler='get_user_team_info' AND status='ok' AND completeness<>'partial'
  AND context=p_context||'{"player_id":""}'::jsonb;
 IF history_at IS NULL OR balance_at IS NULL OR greatest(history_at,balance_at)>now() THEN RETURN 0; END IF;
 PERFORM clause_team_lock(p_context);
 UPDATE clause_jobs j SET state='succeeded',reserved_amount=0,reserved_slot=0,
  result_code=CASE WHEN j.mode='clause' THEN 'clause_purchase_confirmed' ELSE 'market_purchase_confirmed' END,finished_at=now(),updated_at=now(),owner=NULL,lease_until=NULL
 FROM jsonb_to_recordset(p_matches) AS t(job_id text,player_id text,buyer_team_id text,seller_team_id text,price numeric,created timestamptz,is_clause boolean)
 WHERE j.id=t.job_id AND j.account_id=p_context->>'account_id' AND clause_same_team(j.context,p_context)
  AND j.kind='manual' AND j.state IN ('accepted','uncertain','dispatched')
  AND (j.mode='bid' OR (j.mode='clause' AND coalesce(j.original_owner,'')<>''
   AND (t.is_clause IS TRUE OR (t.is_clause IS NULL AND j.state='accepted' AND j.result_code='api.general.ok'))))
  AND j.player_id=t.player_id AND t.buyer_team_id=p_context->>'user_team_id'
  AND coalesce(t.seller_team_id,'')=coalesce(j.original_owner,'') AND t.price=CASE WHEN j.mode='clause' THEN coalesce(j.actual_price,j.max_price) ELSE j.max_price END
  AND t.created>=j.dispatched_at-interval '2 seconds' AND t.created<=history_at
  AND balance_at>greatest(t.created,j.dispatched_at);
 GET DIAGNOSTICS affected=ROW_COUNT;
 RETURN affected;
END $$;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Use the latest scoped fixture calendar to slow a round between distant phases.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_enqueue_batch(p_account text,p_owner text,p_generation bigint,p_descriptors jsonb)
RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE a worker_accounts;item jsonb;d jsonb;seconds integer;accepted integer:=0;
 old_seconds integer;old_priority integer;round_id text;gap jsonb;ctx jsonb;
 at_epoch numeric:=extract(epoch FROM now());
BEGIN
 IF jsonb_typeof(p_descriptors) IS DISTINCT FROM 'array' THEN RAISE EXCEPTION 'Invalid discovery batch'; END IF;
 IF jsonb_array_length(p_descriptors)>128 OR octet_length(p_descriptors::text)>1048576 THEN RAISE EXCEPTION 'Discovery batch limit'; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF a.account_id IS NULL OR NOT a.enabled OR a.auth_status<>'active' OR a.generation<>p_generation
 OR NOT EXISTS(SELECT 1 FROM worker_leader WHERE owner=split_part(p_owner,':',1) AND lease_until>now()) THEN RETURN NULL; END IF;
 FOR item IN SELECT value FROM jsonb_array_elements(p_descriptors) LOOP
  d:=item-'interval_seconds';seconds:=coalesce((item->>'interval_seconds')::integer,300);
  IF jsonb_typeof(d) IS DISTINCT FROM 'object' OR d->'context'->>'account_id' IS DISTINCT FROM p_account
   OR coalesce(d->>'resource_key','') !~ '^[a-f0-9]{64}$'
   OR coalesce(d->>'handler','') !~ '^(get_|read_|fm_worker_finances$)' OR seconds NOT BETWEEN 15 AND 86400
  THEN RAISE EXCEPTION 'Invalid discovery descriptor'; END IF;
  IF a.excluded_leagues ? (d->'context'->>'championship_id')
   OR EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=d->'context'->>'championship_id')
   OR NOT worker_finance_context_matches(d,a.verified_leagues->(d->'context'->>'championship_id')) THEN CONTINUE; END IF;
  -- Reuse the existing primary-key lookup for unchanged discoveries.
  SELECT j.native_interval_seconds,j.base_priority INTO old_seconds,old_priority
  FROM worker_jobs j WHERE j.account_id=p_account AND j.resource_key=d->>'resource_key'
   AND j.generation=p_generation AND j.descriptor=d;
  IF old_seconds IS NOT NULL AND old_seconds<>seconds AND seconds IN (300,86400)
   AND d->>'handler' IN ('get_classification_round_ranking','get_round_dreamteam','get_round_lineup_snapshot') THEN
   ctx:=jsonb_build_object('account_id',p_account,'championship_id',d->'context'->>'championship_id',
    'competition_id',d->'context'->>'competition_id','season',d->'context'->>'season');
   round_id:=CASE WHEN d->>'handler'='get_round_dreamteam' THEN d->'args'->>'reference'
                  ELSE d->'args'->>'round_id' END;
   IF coalesce(ctx->>'competition_id','') NOT IN ('','unknown')
    AND coalesce(ctx->>'season','') NOT IN ('','unknown') AND coalesce(round_id,'')<>'' THEN
    -- Serialize rare transitions for this exact job before consulting the
    -- latest durable calendar. Caller order cannot select an older calendar.
    SELECT j.native_interval_seconds,j.base_priority INTO old_seconds,old_priority FROM worker_jobs j
     WHERE j.account_id=p_account AND j.resource_key=d->>'resource_key'
      AND j.generation=p_generation AND j.descriptor=d FOR UPDATE;
    SELECT e.payload->'split_gaps'->round_id INTO gap FROM rival_finance_evidence_latest e
      WHERE e.account_id=p_account AND e.championship_id=ctx->>'championship_id'
       AND e.competition_id=ctx->>'competition_id' AND e.season=ctx->>'season'
       AND e.evidence_type='eligibility'
       AND e.source_id='calendar:v1:'||encode(sha256(convert_to(e.competition_id,'UTF8')),'hex')
       AND e.payload->>'kind'='league_round_calendar' AND e.payload->>'completeness'='complete'
       AND e.payload->'scope' @> ctx AND e.payload->'scope'->>'league_id'=e.competition_id
       AND e.observed_at<=now();
    IF jsonb_typeof(gap->'slow_from')='number' AND jsonb_typeof(gap->'resume_at')='number' THEN
     IF at_epoch>=(gap->>'slow_from')::numeric AND at_epoch<(gap->>'resume_at')::numeric THEN
      seconds:=86400;
      UPDATE worker_jobs j SET native_interval_seconds=86400,interval_seconds=86400,
       due_at=CASE WHEN j.owner IS NULL AND j.last_error IS NULL AND j.checked_at IS NOT NULL
        AND j.priority<=j.base_priority THEN greatest(j.due_at,least(j.checked_at+interval '1 day',
         to_timestamp((gap->>'resume_at')::double precision))) ELSE j.due_at END
       WHERE j.account_id=p_account AND j.resource_key=d->>'resource_key' AND j.generation=p_generation
        AND j.descriptor=d AND j.native_interval_seconds<86400;
     END IF;
    END IF;
   END IF;
  END IF;
  IF old_seconds<=seconds AND old_priority>=(CASE WHEN seconds<=60 THEN 4 WHEN seconds<=300 THEN 3 ELSE 1 END) THEN
   accepted:=accepted+1;
  ELSIF worker_enqueue(p_account,d,seconds,0) THEN accepted:=accepted+1;
  END IF;
  -- Account-only endpoints used to inherit browser league scope / named empty
  -- arguments. Retire duplicate jobs only after the canonical replacement is
  -- durably registered. Factual snapshots and source times are preserved.
  IF d->>'handler' IN ('get_active_championships','get_notifications','get_notification_unread')
   AND d->'args'='[]'::jsonb AND coalesce(d->'context'->>'championship_id','')=''
   AND EXISTS(SELECT 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=d->>'resource_key') THEN
   DELETE FROM worker_jobs WHERE account_id=p_account AND descriptor->>'handler'=d->>'handler'
    AND resource_key<>d->>'resource_key' AND owner IS NULL;
  END IF;
 END LOOP;
 DELETE FROM worker_jobs old WHERE old.account_id=p_account AND old.owner IS NULL
 AND old.descriptor->>'handler' IN ('get_active_championships','get_notifications','get_notification_unread')
 AND old.resource_key<>public.worker_account_descriptor(p_account,old.descriptor->>'handler')->>'resource_key'
 AND EXISTS(SELECT 1 FROM worker_jobs current WHERE current.account_id=p_account
  AND current.resource_key=public.worker_account_descriptor(p_account,old.descriptor->>'handler')->>'resource_key');
 -- Card history now comes from summary publication and existing DB readers.
 DELETE FROM worker_jobs WHERE account_id=p_account AND descriptor->>'handler'='get_player_card_history' AND owner IS NULL;
 RETURN accepted;
END $$;
REVOKE ALL ON FUNCTION public.worker_enqueue_batch(text,text,bigint,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_enqueue_batch(text,text,bigint,jsonb) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- An external team-sheet job can wake for a fixture before ordinary factual sync.
BEGIN;
CREATE OR REPLACE FUNCTION public.worker_next_refresh_due(p_handler text,p_interval integer,p_valid_until timestamptz,p_started timestamptz,p_now timestamptz DEFAULT now())
RETURNS timestamptz LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 SELECT CASE WHEN p_handler='get_club_lineups' AND p_valid_until IS NOT NULL
   THEN greatest(p_now+interval '1 minute',least(ordinary_due,p_valid_until))
   ELSE ordinary_due END
 FROM (SELECT p_now+make_interval(secs=>greatest(p_interval,(SELECT base_interval FROM public.worker_schedule_policy WHERE id=1))) AS ordinary_due) schedule;
$$;
REVOKE ALL ON FUNCTION public.worker_next_refresh_due(text,integer,timestamptz,timestamptz,timestamptz) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_next_refresh_due(text,integer,timestamptz,timestamptz,timestamptz) TO service_role;
COMMIT;

-- An explicit, expiring request admits one external team-sheet lookup.
BEGIN;
CREATE TABLE public.worker_club_lineup_requests (
 account_id text NOT NULL REFERENCES public.worker_accounts(account_id) ON DELETE CASCADE,
 resource_key text NOT NULL,
 generation bigint NOT NULL,
 match_id text NOT NULL,
 round_id text NOT NULL,
 kickoff text NOT NULL,
 requested_at timestamptz NOT NULL DEFAULT now(),
 consumed_at timestamptz,
 PRIMARY KEY(account_id,resource_key)
);
ALTER TABLE public.worker_club_lineup_requests ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.worker_club_lineup_requests FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE ON public.worker_club_lineup_requests TO service_role;

CREATE FUNCTION public.worker_request_club_lineup(p_account text,p_descriptor jsonb,p_match text,p_round text,p_kickoff text)
RETURNS text LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE ctx jsonb:=p_descriptor->'context'; k text:=p_descriptor->>'resource_key'; a worker_accounts;
BEGIN
 IF p_descriptor->>'handler' IS DISTINCT FROM 'get_club_lineups' OR ctx->>'account_id' IS DISTINCT FROM p_account
 OR ctx->>'competition_id' IS DISTINCT FROM '504e4f584d8bec9a67000079'
 OR p_descriptor->'args' IS DISTINCT FROM jsonb_build_object('championship_id',ctx->>'championship_id','manual_only',true)
 OR coalesce(k,'') !~ '^[a-f0-9]{64}$' OR coalesce(p_match,'') !~ '^[[:alnum:]_-]{1,128}$'
 OR coalesce(p_round,'') !~ '^[[:alnum:]_-]{1,128}$' THEN RETURN 'unavailable'; END IF;
 IF p_kickoff IS NULL OR p_kickoff::timestamptz<=now() OR p_kickoff::timestamptz>now()+interval '90 minutes'
 THEN RETURN 'outside_window'; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT FOUND OR NOT a.enabled OR a.auth_status<>'active' OR NOT (a.verified_leagues ? (ctx->>'championship_id'))
 OR a.excluded_leagues ? (ctx->>'championship_id') OR EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=ctx->>'championship_id')
 OR NOT worker_finance_context_matches(p_descriptor,a.verified_leagues->(ctx->>'championship_id')) THEN RETURN 'unavailable'; END IF;
 -- Use the same job-then-request lock order as claim, publish and release.
 PERFORM 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k FOR UPDATE;
 INSERT INTO worker_club_lineup_requests AS r(account_id,resource_key,generation,match_id,round_id,kickoff)
 VALUES(p_account,k,a.generation,p_match,p_round,p_kickoff)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET generation=excluded.generation,match_id=excluded.match_id,
 round_id=excluded.round_id,kickoff=excluded.kickoff,requested_at=now(),consumed_at=NULL
 WHERE r.generation<>excluded.generation OR r.requested_at<now()-interval '3 minutes'
 OR (r.consumed_at IS NOT NULL AND r.match_id<>excluded.match_id);
 IF NOT FOUND THEN RETURN 'busy'; END IF;
 IF NOT worker_enqueue(p_account,p_descriptor,86400,10) THEN RAISE EXCEPTION 'Could not queue club check'; END IF;
 RETURN 'requested';
END $$;

CREATE FUNCTION public.worker_take_club_lineup(p_account text,p_key text,p_owner text,p_generation bigint)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE req jsonb;
BEGIN
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN NULL; END IF;
 UPDATE worker_club_lineup_requests SET consumed_at=now() WHERE account_id=p_account AND resource_key=p_key
 AND generation=p_generation AND consumed_at IS NULL AND requested_at>=now()-interval '3 minutes' AND kickoff::timestamptz>now()
 RETURNING jsonb_build_object('match_id',match_id,'round_id',round_id,'kickoff',kickoff) INTO req;
 RETURN req;
END $$;

CREATE FUNCTION public.worker_park_club_lineup() RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 IF NOT EXISTS(SELECT 1 FROM worker_club_lineup_requests r WHERE r.account_id=NEW.account_id AND r.resource_key=NEW.resource_key
    AND r.generation=NEW.generation AND r.consumed_at IS NULL AND r.requested_at>=now()-interval '3 minutes'
    AND r.kickoff::timestamptz>now()) THEN NEW.due_at:='infinity'; END IF;
 RETURN NEW;
END $$;
CREATE TRIGGER park_club_lineup BEFORE INSERT OR UPDATE OF due_at ON public.worker_jobs FOR EACH ROW
 WHEN (NEW.descriptor->>'handler'='get_club_lineups') EXECUTE FUNCTION public.worker_park_club_lineup();
UPDATE public.worker_jobs SET due_at='infinity' WHERE descriptor->>'handler'='get_club_lineups' AND due_at<>'infinity';
REVOKE ALL ON FUNCTION public.worker_request_club_lineup(text,jsonb,text,text,text),
 public.worker_take_club_lineup(text,text,text,bigint),public.worker_park_club_lineup() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_request_club_lineup(text,jsonb,text,text,text),
 public.worker_take_club_lineup(text,text,text,bigint),public.worker_park_club_lineup() TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Budget one initial check and one late retry for a user's real fixture across league views.
BEGIN;
CREATE TABLE public.worker_club_lineup_limits (
 account_id text NOT NULL REFERENCES public.worker_accounts(account_id) ON DELETE CASCADE,
 kickoff timestamptz NOT NULL,
 match_id text NOT NULL,
 checks smallint NOT NULL DEFAULT 0 CHECK(checks BETWEEN 0 AND 2),
 last_check timestamptz,
 reserved_until timestamptz,
 PRIMARY KEY(account_id,kickoff,match_id)
);
ALTER TABLE public.worker_club_lineup_limits ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.worker_club_lineup_limits FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.worker_club_lineup_limits TO service_role;
-- Carry forward known checks and unexpired requests during rollout.
LOCK TABLE public.worker_club_lineup_requests IN SHARE ROW EXCLUSIVE MODE;
INSERT INTO public.worker_club_lineup_limits(account_id,kickoff,match_id,checks,last_check,reserved_until)
 SELECT account_id,kickoff::timestamptz,match_id,least(2,count(consumed_at)),max(consumed_at),
 max(requested_at+interval '3 minutes') FILTER(WHERE consumed_at IS NULL)
 FROM public.worker_club_lineup_requests WHERE kickoff::timestamptz>now()
 GROUP BY account_id,kickoff::timestamptz,match_id;
CREATE OR REPLACE FUNCTION public.worker_request_club_lineup(p_account text,p_descriptor jsonb,p_match text,p_round text,p_kickoff text)
RETURNS text LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE ctx jsonb:=p_descriptor->'context'; k text:=p_descriptor->>'resource_key'; a worker_accounts; budget worker_club_lineup_limits;
BEGIN
 IF p_descriptor->>'handler' IS DISTINCT FROM 'get_club_lineups' OR ctx->>'account_id' IS DISTINCT FROM p_account
 OR ctx->>'competition_id' IS DISTINCT FROM '504e4f584d8bec9a67000079'
 OR p_descriptor->'args' IS DISTINCT FROM jsonb_build_object('championship_id',ctx->>'championship_id','manual_only',true)
 OR coalesce(k,'') !~ '^[a-f0-9]{64}$' OR coalesce(p_match,'') !~ '^[[:alnum:]_-]{1,128}$'
 OR coalesce(p_round,'') !~ '^[[:alnum:]_-]{1,128}$' THEN RETURN 'unavailable'; END IF;
 IF p_kickoff IS NULL OR p_kickoff::timestamptz<=now() OR p_kickoff::timestamptz>now()+interval '90 minutes'
 THEN RETURN 'outside_window'; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT FOUND OR NOT a.enabled OR a.auth_status<>'active' OR NOT (a.verified_leagues ? (ctx->>'championship_id'))
 OR a.excluded_leagues ? (ctx->>'championship_id') OR EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=ctx->>'championship_id')
 OR NOT worker_finance_context_matches(p_descriptor,a.verified_leagues->(ctx->>'championship_id')) THEN RETURN 'unavailable'; END IF;
 -- Use the same job-then-request lock order as claim, publish and release.
 PERFORM 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k FOR UPDATE;
 DELETE FROM worker_club_lineup_limits WHERE account_id=p_account AND kickoff<now()-interval '7 days';
 INSERT INTO worker_club_lineup_limits(account_id,kickoff,match_id)
 VALUES(p_account,p_kickoff::timestamptz,p_match) ON CONFLICT DO NOTHING;
 SELECT * INTO STRICT budget FROM worker_club_lineup_limits
 WHERE account_id=p_account AND kickoff=p_kickoff::timestamptz AND match_id=p_match FOR UPDATE;
 IF budget.checks>=2 THEN RETURN 'limit_reached'; END IF;
 IF budget.reserved_until>now() THEN RETURN 'busy'; END IF;
 IF budget.checks=1 AND now()<greatest(budget.last_check+interval '15 minutes',budget.kickoff-interval '30 minutes')
 THEN RETURN 'retry_at:'||ceil(extract(epoch from greatest(budget.last_check+interval '15 minutes',budget.kickoff-interval '30 minutes')))::bigint; END IF;
 INSERT INTO worker_club_lineup_requests AS r(account_id,resource_key,generation,match_id,round_id,kickoff)
 VALUES(p_account,k,a.generation,p_match,p_round,p_kickoff)
 ON CONFLICT(account_id,resource_key) DO UPDATE SET generation=excluded.generation,match_id=excluded.match_id,
 round_id=excluded.round_id,kickoff=excluded.kickoff,requested_at=now(),consumed_at=NULL
 WHERE r.generation<>excluded.generation OR r.requested_at<now()-interval '3 minutes'
 OR (r.consumed_at IS NOT NULL AND r.match_id<>excluded.match_id);
 IF NOT FOUND THEN RETURN 'busy'; END IF;
 UPDATE worker_club_lineup_limits SET reserved_until=now()+interval '3 minutes'
 WHERE account_id=p_account AND kickoff=p_kickoff::timestamptz AND match_id=p_match;
 IF NOT worker_enqueue(p_account,p_descriptor,86400,10) THEN RAISE EXCEPTION 'Could not queue club check'; END IF;
 RETURN 'requested';
END $$;

CREATE OR REPLACE FUNCTION public.worker_take_club_lineup(p_account text,p_key text,p_owner text,p_generation bigint)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE req jsonb; attempts integer; retry_at timestamptz;
BEGIN
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN NULL; END IF;
 UPDATE worker_club_lineup_requests SET consumed_at=now() WHERE account_id=p_account AND resource_key=p_key
 AND generation=p_generation AND consumed_at IS NULL AND requested_at>=now()-interval '3 minutes' AND kickoff::timestamptz>now()
 RETURNING jsonb_build_object('match_id',match_id,'round_id',round_id,'kickoff',kickoff) INTO req;
 IF req IS NULL THEN RETURN NULL; END IF;
 -- Count a single consumed permit, even if the worker later times out. Expired queued taps cost no attempt.
 UPDATE worker_club_lineup_limits SET checks=checks+1,last_check=now(),reserved_until=NULL
 WHERE account_id=p_account AND kickoff=(req->>'kickoff')::timestamptz AND match_id=req->>'match_id'
 AND checks<2 AND (checks=0 OR now()>=greatest(last_check+interval '15 minutes',kickoff-interval '30 minutes'))
 RETURNING checks,greatest(last_check+interval '15 minutes',kickoff-interval '30 minutes') INTO attempts,retry_at;
 IF NOT FOUND THEN RETURN NULL; END IF;
 RETURN req || jsonb_build_object('checks',attempts,'retry_at',extract(epoch from retry_at));
END $$;

-- Shared by every worker lane and fantasy account using this provider subscription.
CREATE TABLE public.striker_credit_reservations (
 id uuid PRIMARY KEY DEFAULT gen_random_uuid(),
 reserved_at timestamptz NOT NULL DEFAULT now(),
 endpoint text NOT NULL,
 credits integer NOT NULL CHECK(credits>=0)
);
ALTER TABLE public.striker_credit_reservations ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.striker_credit_reservations FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.striker_credit_reservations TO service_role;

CREATE FUNCTION public.worker_reserve_striker_call(p_endpoint text)
RETURNS uuid LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE cost integer; reservation uuid;
BEGIN
 cost:=CASE p_endpoint WHEN 'get_lineups' THEN 5 WHEN 'get_squad' THEN 2 WHEN 'list_games' THEN 2 END;
 IF cost IS NULL THEN RAISE EXCEPTION 'Unknown lineup provider read'; END IF;
 -- A short write lock makes the total and insert atomic across all accounts, even on an empty ledger.
 LOCK TABLE striker_credit_reservations IN SHARE ROW EXCLUSIVE MODE;
 DELETE FROM striker_credit_reservations WHERE reserved_at<=now()-interval '744 hours';
 IF (SELECT coalesce(sum(credits),0) FROM striker_credit_reservations)+cost>500 THEN RETURN NULL; END IF;
 INSERT INTO striker_credit_reservations(endpoint,credits) VALUES(p_endpoint,cost) RETURNING id INTO reservation;
 RETURN reservation;
END $$;

CREATE FUNCTION public.worker_settle_striker_call(p_id uuid,p_used integer)
RETURNS void LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
BEGIN
 IF p_used IS NULL OR p_used<0 THEN RAISE EXCEPTION 'Invalid provider credit count'; END IF;
 IF p_used=0 THEN DELETE FROM striker_credit_reservations WHERE id=p_id;
 ELSE UPDATE striker_credit_reservations SET credits=p_used WHERE id=p_id; END IF;
END $$;
REVOKE ALL ON FUNCTION public.worker_reserve_striker_call(text),public.worker_settle_striker_call(uuid,integer) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_reserve_striker_call(text),public.worker_settle_striker_call(uuid,integer) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- Existing fixture permits predate multi-league support and all refer to La Liga.
BEGIN;
ALTER TABLE public.worker_club_lineup_requests ADD COLUMN competition_id text NOT NULL DEFAULT '504e4f584d8bec9a67000079';
ALTER TABLE public.worker_club_lineup_limits ADD COLUMN competition_id text NOT NULL DEFAULT '504e4f584d8bec9a67000079';
ALTER TABLE public.worker_club_lineup_limits DROP CONSTRAINT worker_club_lineup_limits_pkey,
 ADD PRIMARY KEY(account_id,kickoff,match_id,competition_id);
ALTER TABLE public.worker_club_lineup_requests ALTER COLUMN competition_id DROP DEFAULT;
ALTER TABLE public.worker_club_lineup_limits ALTER COLUMN competition_id DROP DEFAULT;
CREATE OR REPLACE FUNCTION public.worker_request_club_lineup(p_account text,p_descriptor jsonb,p_match text,p_round text,p_kickoff text)
RETURNS text LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE ctx jsonb:=p_descriptor->'context'; k text:=p_descriptor->>'resource_key'; a worker_accounts; budget worker_club_lineup_limits;
BEGIN
 IF p_descriptor->>'handler' IS DISTINCT FROM 'get_club_lineups' OR ctx->>'account_id' IS DISTINCT FROM p_account
 OR coalesce(ctx->>'competition_id','') NOT IN ('504e4f584d8bec9a67000079','51c96d15e67621cf7000000d','51ad1f8f52c92e260f00000a')
 OR p_descriptor->'args' IS DISTINCT FROM jsonb_build_object('championship_id',ctx->>'championship_id','manual_only',true)
 OR coalesce(k,'') !~ '^[a-f0-9]{64}$' OR coalesce(p_match,'') !~ '^[[:alnum:]_-]{1,128}$'
 OR coalesce(p_round,'') !~ '^[[:alnum:]_-]{1,128}$' THEN RETURN 'unavailable'; END IF;
 IF p_kickoff IS NULL OR p_kickoff::timestamptz<=now() OR p_kickoff::timestamptz>now()+interval '90 minutes'
 THEN RETURN 'outside_window'; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT FOUND OR NOT a.enabled OR a.auth_status<>'active' OR NOT (a.verified_leagues ? (ctx->>'championship_id'))
 OR a.excluded_leagues ? (ctx->>'championship_id') OR EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=ctx->>'championship_id')
 OR a.verified_leagues->(ctx->>'championship_id')->>'competition_id' IS DISTINCT FROM ctx->>'competition_id'
 OR NOT worker_finance_context_matches(p_descriptor,a.verified_leagues->(ctx->>'championship_id')) THEN RETURN 'unavailable'; END IF;
 -- Use the same job-then-request lock order as claim, publish and release.
 PERFORM 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k FOR UPDATE;
 DELETE FROM worker_club_lineup_limits WHERE account_id=p_account AND kickoff<now()-interval '7 days';
 INSERT INTO worker_club_lineup_limits(account_id,kickoff,match_id,competition_id)
 VALUES(p_account,p_kickoff::timestamptz,p_match,ctx->>'competition_id') ON CONFLICT DO NOTHING;
 SELECT * INTO STRICT budget FROM worker_club_lineup_limits
 WHERE account_id=p_account AND kickoff=p_kickoff::timestamptz AND competition_id=ctx->>'competition_id' AND match_id=p_match FOR UPDATE;
 IF budget.checks>=2 THEN RETURN 'limit_reached'; END IF;
 IF budget.reserved_until>now() THEN RETURN 'busy'; END IF;
 IF budget.checks=1 AND now()<greatest(budget.last_check+interval '15 minutes',budget.kickoff-interval '30 minutes')
 THEN RETURN 'retry_at:'||ceil(extract(epoch from greatest(budget.last_check+interval '15 minutes',budget.kickoff-interval '30 minutes')))::bigint; END IF;
 INSERT INTO worker_club_lineup_requests AS r(account_id,resource_key,generation,match_id,round_id,kickoff,competition_id)
 VALUES(p_account,k,a.generation,p_match,p_round,p_kickoff,ctx->>'competition_id')
 ON CONFLICT(account_id,resource_key) DO UPDATE SET generation=excluded.generation,match_id=excluded.match_id,
 competition_id=excluded.competition_id,round_id=excluded.round_id,kickoff=excluded.kickoff,requested_at=now(),consumed_at=NULL
 WHERE r.generation<>excluded.generation OR r.requested_at<now()-interval '3 minutes'
 OR (r.consumed_at IS NOT NULL AND r.match_id<>excluded.match_id);
 IF NOT FOUND THEN RETURN 'busy'; END IF;
 UPDATE worker_club_lineup_limits SET reserved_until=now()+interval '3 minutes'
 WHERE account_id=p_account AND kickoff=p_kickoff::timestamptz AND competition_id=ctx->>'competition_id' AND match_id=p_match;
 IF NOT worker_enqueue(p_account,p_descriptor,86400,10) THEN RAISE EXCEPTION 'Could not queue club check'; END IF;
 RETURN 'requested';
END $$;

CREATE OR REPLACE FUNCTION public.worker_take_club_lineup(p_account text,p_key text,p_owner text,p_generation bigint)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE req jsonb; attempts integer; retry_at timestamptz;
BEGIN
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN NULL; END IF;
 UPDATE worker_club_lineup_requests SET consumed_at=now() WHERE account_id=p_account AND resource_key=p_key
 AND generation=p_generation AND consumed_at IS NULL AND requested_at>=now()-interval '3 minutes' AND kickoff::timestamptz>now()
 RETURNING jsonb_build_object('competition_id',competition_id,'match_id',match_id,'round_id',round_id,'kickoff',kickoff) INTO req;
 IF req IS NULL THEN RETURN NULL; END IF;
 -- Count a single consumed permit, even if the worker later times out. Expired queued taps cost no attempt.
 UPDATE worker_club_lineup_limits SET checks=checks+1,last_check=now(),reserved_until=NULL
 WHERE account_id=p_account AND kickoff=(req->>'kickoff')::timestamptz AND match_id=req->>'match_id' AND competition_id=req->>'competition_id'
 AND checks<2 AND (checks=0 OR now()>=greatest(last_check+interval '15 minutes',kickoff-interval '30 minutes'))
 RETURNING checks,greatest(last_check+interval '15 minutes',kickoff-interval '30 minutes') INTO attempts,retry_at;
 IF NOT FOUND THEN RETURN NULL; END IF;
 RETURN req || jsonb_build_object('checks',attempts,'retry_at',extract(epoch from retry_at));
END $$;

NOTIFY pgrst,'reload schema';
COMMIT;

-- One row per administrator-confirmed restart. Existing historical tables
-- keep their original identities and source timestamps.
CREATE TABLE IF NOT EXISTS public.league_play_periods (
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
CREATE OR REPLACE FUNCTION public.league_period_team_history_daily(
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

-- Public provider observations shared across accounts. No credentials or fantasy roster fields.
BEGIN;
CREATE TABLE public.striker_public_responses (
 league text NOT NULL, endpoint text NOT NULL, lookup text NOT NULL,
 reservation uuid UNIQUE, lease_until timestamptz, observed_at timestamptz,
 expires_at timestamptz NOT NULL DEFAULT now(), completeness text CHECK(completeness IN ('complete','pending')),
 payload jsonb CHECK(jsonb_typeof(payload)='object' AND octet_length(payload::text)<=1048576),
 PRIMARY KEY(league,endpoint,lookup)
);
CREATE INDEX striker_public_responses_expiry ON public.striker_public_responses(expires_at);
ALTER TABLE public.striker_public_responses ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.striker_public_responses FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE,DELETE ON public.striker_public_responses TO service_role;

CREATE FUNCTION public.worker_claim_striker_response(p_league text,p_endpoint text,p_lookup text,p_fetch boolean)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE saved striker_public_responses; permit uuid;
BEGIN
 IF coalesce(p_league,'') NOT IN ('soccer','laliga','seriea') OR NOT coalesce(CASE p_endpoint
   WHEN 'list_games' THEN p_lookup ~ '^[0-9]{4}-[0-9]{2}-[0-9]{2}$'
   WHEN 'get_lineups' THEN p_lookup ~ '^[1-9][0-9]{0,17}$'
   WHEN 'get_squad' THEN p_lookup ~ '^[1-9][0-9]{0,17}:[0-9]{4}$' ELSE false END,false)
 THEN RAISE EXCEPTION 'Invalid public lineup lookup'; END IF;
 SELECT * INTO saved FROM striker_public_responses WHERE league=p_league AND endpoint=p_endpoint AND lookup=p_lookup;
 IF saved.expires_at>now() AND saved.payload IS NOT NULL THEN
   RETURN jsonb_build_object('status','hit','data',saved.payload,'observed',extract(epoch from saved.observed_at),
     'expires',extract(epoch from saved.expires_at)); END IF;
 IF NOT coalesce(p_fetch,false) THEN RETURN '{"status":"unavailable"}'::jsonb; END IF;
 IF saved.lease_until>now() THEN RETURN '{"status":"busy"}'::jsonb; END IF;
 DELETE FROM striker_public_responses WHERE expires_at<now()-interval '7 days' AND (lease_until IS NULL OR lease_until<=now());
 INSERT INTO striker_public_responses(league,endpoint,lookup) VALUES(p_league,p_endpoint,p_lookup) ON CONFLICT DO NOTHING;
 SELECT * INTO STRICT saved FROM striker_public_responses WHERE league=p_league AND endpoint=p_endpoint AND lookup=p_lookup FOR UPDATE;
 IF saved.expires_at>now() AND saved.payload IS NOT NULL THEN
   RETURN jsonb_build_object('status','hit','data',saved.payload,'observed',extract(epoch from saved.observed_at),
     'expires',extract(epoch from saved.expires_at)); END IF;
 IF saved.lease_until>now() THEN RETURN '{"status":"busy"}'::jsonb; END IF;
 permit:=worker_reserve_striker_call(p_endpoint);
 IF permit IS NULL THEN RETURN '{"status":"monthly_limit"}'::jsonb; END IF;
 UPDATE striker_public_responses SET reservation=permit,lease_until=now()+interval '25 seconds',expires_at=now()
 WHERE league=p_league AND endpoint=p_endpoint AND lookup=p_lookup;
 RETURN jsonb_build_object('status','fetch','reservation',permit);
END $$;

CREATE FUNCTION public.worker_save_striker_response(p_reservation uuid,p_observed double precision,p_partial boolean,p_data jsonb)
RETURNS boolean LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE saved striker_public_responses; lifetime interval;
BEGIN
 SELECT * INTO saved FROM striker_public_responses WHERE reservation=p_reservation FOR UPDATE;
 IF NOT FOUND THEN RETURN false; END IF;
 IF saved.lease_until IS NULL THEN RETURN true; END IF;
 IF p_data IS NULL OR p_observed IS NULL OR p_partial IS NULL THEN RAISE EXCEPTION 'Missing public result'; END IF;
 lifetime:=CASE WHEN p_partial THEN interval '2 minutes' WHEN saved.endpoint='list_games' THEN interval '24 hours'
   WHEN saved.endpoint='get_squad' THEN interval '7 days' ELSE interval '3 hours' END;
 UPDATE striker_public_responses SET payload=p_data,observed_at=to_timestamp(p_observed),
   expires_at=CASE WHEN saved.endpoint='list_games' AND NOT p_partial THEN
     greatest(to_timestamp(p_observed)+lifetime,((saved.lookup::date+1)::timestamp AT TIME ZONE 'UTC'))
     ELSE to_timestamp(p_observed)+lifetime END,completeness=CASE WHEN p_partial THEN 'pending' ELSE 'complete' END,lease_until=NULL
 WHERE reservation=p_reservation;
 RETURN true;
END $$;
REVOKE ALL ON FUNCTION public.worker_claim_striker_response(text,text,text,boolean),public.worker_save_striker_response(uuid,double precision,boolean,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_claim_striker_response(text,text,text,boolean),public.worker_save_striker_response(uuid,double precision,boolean,jsonb) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

-- The Rivals button shares the existing core refresh and advances the
-- already configured league accounting job on its usual background lane.
CREATE OR REPLACE FUNCTION public.worker_rival_refresh(p_account text,p_league text,p_team text)
RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE requested timestamptz:=clock_timestamp(); job public.worker_jobs;
BEGIN
  PERFORM public.worker_league_refresh(p_account,p_league,p_team);
  SELECT j.* INTO job FROM worker_jobs j JOIN worker_accounts a USING(account_id)
  WHERE a.account_id=p_account AND j.account_id=a.account_id AND j.generation=a.generation
    AND a.enabled AND a.auth_status='active' AND a.verified_leagues ? p_league
    AND NOT a.excluded_leagues ? p_league AND coalesce(a.rate_limited_until,'-infinity')<=now()
    AND NOT EXISTS(SELECT 1 FROM public.blocked_leagues WHERE championship_id=p_league)
    AND j.descriptor->>'handler'='fm_worker_finances'
    AND j.descriptor->'context'->>'championship_id'=p_league AND j.descriptor->'context'->>'user_team_id'=p_team
    AND public.worker_finance_context_matches(j.descriptor,a.verified_leagues->p_league)
    -- Private rival budgets and movements routinely return source_rejected.
    -- The public accounting result still completes. Preserve actual backoff.
    AND (j.last_error IS NULL OR string_to_array(j.last_error,',') <@ ARRAY[
      'source_rejected_1_userteam_information','source_rejected_1_userteam_moneymovements'])
  FOR UPDATE OF j;
  IF NOT FOUND THEN RETURN 0; END IF;
  IF job.league_refresh_at IS NULL OR (job.owner IS NOT NULL AND job.started_at>=job.league_refresh_at
      AND job.league_refresh_at<requested-interval '5 seconds') THEN
    UPDATE worker_jobs SET requested_at=greatest(requested_at,requested),league_refresh_at=requested,
      due_at=CASE WHEN owner IS NULL THEN least(due_at,now()) ELSE due_at END
    WHERE account_id=p_account AND resource_key=job.resource_key;
  END IF;
  RETURN 1;
END $$;
REVOKE ALL ON FUNCTION public.worker_rival_refresh(text,text,text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_rival_refresh(text,text,text) TO service_role;
NOTIFY pgrst,'reload schema';
-- Explicit button requests only advance factual jobs already discovered by the worker.
CREATE FUNCTION public.worker_page_refresh(p_account text,p_league text,p_team text,p_page text,
  p_round text DEFAULT '',p_history boolean DEFAULT false)
RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE
  a record;
  handlers text[];
  requested timestamptz := clock_timestamp();
  eligible integer;
BEGIN
  SELECT enabled,auth_status,generation,verified_leagues,excluded_leagues,rate_limited_until
    INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
  IF NOT FOUND OR NOT a.enabled OR a.auth_status<>'active' OR coalesce(p_team,'')=''
    OR NOT (a.verified_leagues ? p_league) OR a.excluded_leagues ? p_league
    OR a.rate_limited_until>now() OR EXISTS (SELECT 1 FROM blocked_leagues WHERE championship_id=p_league)
  THEN RETURN 0; END IF;

  handlers := CASE p_page
    WHEN 'classification' THEN ARRAY['get_classification_round_catalog','get_classification_round_ranking','get_round_dreamteam'] ||
      CASE WHEN p_history THEN ARRAY['get_user_team_rounds','get_teams','fm_worker_finances'] ELSE '{}'::text[] END
    WHEN 'today' THEN ARRAY['get_market_players','get_user_team_info','get_championship_pressroom','get_team_acquisition_capacity']
    WHEN 'lineup' THEN ARRAY['get_worker_http_read','get_finished_rounds','get_lineup_match_details']
    WHEN 'yourteam' THEN ARRAY['get_players_from_team','get_my_market_players','get_roster_bids','get_user_team_info','get_championship_pressroom']
    WHEN 'players_in_championship' THEN ARRAY['get_championship_players','get_teams','get_user_team_info']
    WHEN 'plots' THEN ARRAY['get_classification_round_catalog','get_classification_round_ranking','get_user_team_rounds','get_teams','get_championship_players','get_championship_pressroom']
    WHEN 'round_mvps' THEN ARRAY['get_mvp_saved_catalog','get_championship_players']
    WHEN 'notifications' THEN ARRAY['get_notifications','get_notification_unread']
    WHEN 'admin' THEN ARRAY['get_user_team_info','get_active_championships']
    WHEN 'login' THEN ARRAY['get_user_team_info','get_players_from_team','get_finished_rounds','get_team_acquisition_capacity','get_championship_pressroom','get_notification_unread']
  END;
  IF handlers IS NULL THEN RETURN 0; END IF;

  WITH targets AS MATERIALIZED (
    SELECT j.account_id,j.resource_key,j.owner,j.started_at,j.league_refresh_at
    FROM worker_jobs j
    WHERE j.account_id=p_account AND j.generation=a.generation AND j.descriptor->>'handler'=ANY(handlers)
      AND (j.last_error IS NULL OR (j.descriptor->>'handler'='fm_worker_finances'
        AND string_to_array(j.last_error,',') <@ ARRAY['source_rejected_1_userteam_information','source_rejected_1_userteam_moneymovements']))
      AND CASE WHEN j.descriptor->>'handler' IN ('get_notifications','get_notification_unread','get_active_championships')
        THEN j.descriptor->'context'->>'championship_id'=''
        ELSE j.descriptor->'context'->>'championship_id'=p_league AND
          NOT EXISTS (SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) field
            WHERE a.verified_leagues->p_league->>field NOT IN ('','unknown')
            AND coalesce(j.descriptor->'context'->>field,'unknown') NOT IN ('','unknown',a.verified_leagues->p_league->>field))
        END
      AND (j.descriptor->>'handler'='get_user_team_rounds' OR j.descriptor->'context'->>'user_team_id' IN ('',p_team))
      AND CASE j.descriptor->>'handler'
        WHEN 'get_worker_http_read' THEN j.descriptor->'args'->'query'->>'userteamId'=p_team
          AND j.descriptor->'args'->'query'->>'championshipId'=p_league
          AND j.descriptor->'args'->>'route' IN ('/1/userteam/lineup','/1/userteam/roster','/1/userteam/information','/5/strategy/availables')
        WHEN 'get_classification_round_ranking' THEN CASE WHEN p_round<>'' THEN j.descriptor->'args'->>'round_id'=p_round ELSE j.native_interval_seconds<=300 END
        WHEN 'get_round_dreamteam' THEN CASE WHEN p_round<>'' THEN j.descriptor->'args'->>'reference'=p_round ELSE NOT p_history AND j.native_interval_seconds<=300 END
        ELSE true END
      AND worker_finance_context_matches(j.descriptor,a.verified_leagues->p_league)
      AND NOT worker_has_resolved_peer(p_account,j.descriptor)
    ORDER BY j.resource_key FOR UPDATE OF j
  ), queued AS (
    UPDATE worker_jobs j SET league_refresh_at=requested,requested_at=greatest(j.requested_at,requested),
      due_at=CASE WHEN t.owner IS NULL THEN least(j.due_at,now()) ELSE j.due_at END
    FROM targets t WHERE j.account_id=t.account_id AND j.resource_key=t.resource_key
      AND (t.league_refresh_at IS NULL OR (t.owner IS NOT NULL AND t.started_at>=t.league_refresh_at
        AND requested-t.league_refresh_at>=interval '5 seconds'))
  )
  SELECT count(*) INTO eligible FROM targets;
  RETURN eligible;
END $$;
REVOKE ALL ON FUNCTION public.worker_page_refresh(text,text,text,text,text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_page_refresh(text,text,text,text,text,boolean) TO service_role;
NOTIFY pgrst,'reload schema';

BEGIN;
CREATE TABLE IF NOT EXISTS public.lineup_match_details (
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

CREATE OR REPLACE FUNCTION public.keep_newer_match_detail() RETURNS trigger LANGUAGE plpgsql
SECURITY INVOKER SET search_path='' AS $$
BEGIN
 IF NEW.observed_at < OLD.observed_at THEN RETURN NULL; END IF;
 RETURN NEW;
END $$;
REVOKE ALL ON FUNCTION public.keep_newer_match_detail() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.keep_newer_match_detail() TO service_role;
CREATE OR REPLACE TRIGGER keep_newer_match_detail BEFORE UPDATE ON public.lineup_match_details
 FOR EACH ROW EXECUTE FUNCTION public.keep_newer_match_detail();
NOTIFY pgrst,'reload schema';
COMMIT;
BEGIN;
CREATE TABLE public.pick_leagues (
 league text PRIMARY KEY, default_count integer NOT NULL DEFAULT 1 CHECK (default_count > 0)
);
CREATE TABLE public.pick_members (
 league text REFERENCES public.pick_leagues, account text, label text NOT NULL,
 joined_at timestamptz NOT NULL DEFAULT clock_timestamp(), admin boolean NOT NULL DEFAULT false,
 PRIMARY KEY (league,account)
);
CREATE TABLE public.pick_rounds (
 league text REFERENCES public.pick_leagues, season text, round_id text, competition text NOT NULL,
 scoring text NOT NULL, number integer NOT NULL CHECK (number > 0), deadline timestamptz NOT NULL,
 clubs text[] NOT NULL, exclusions text[] NOT NULL, count_override integer CHECK (count_override > 0),
 required integer CHECK (required > 0), pool jsonb NOT NULL DEFAULT '{}', revision integer NOT NULL DEFAULT 1,
 source_at timestamptz, PRIMARY KEY (league,season,round_id)
);
CREATE TABLE public.pick_entries (
 league text, season text, round_id text, account text, players text[] NOT NULL,
 revision integer NOT NULL DEFAULT 1, saved_at timestamptz NOT NULL DEFAULT clock_timestamp(),
 PRIMARY KEY (league,season,round_id,account),
 FOREIGN KEY (league,season,round_id) REFERENCES public.pick_rounds,
 FOREIGN KEY (league,account) REFERENCES public.pick_members
);

ALTER TABLE public.pick_leagues ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.pick_members ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.pick_rounds ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.pick_entries ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.pick_leagues,public.pick_members,public.pick_rounds,public.pick_entries FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE ON public.pick_leagues,public.pick_members,public.pick_rounds,public.pick_entries TO service_role;

ALTER TABLE public.user_page_preferences DROP CONSTRAINT user_page_preferences_page_check;
ALTER TABLE public.user_page_preferences ADD CONSTRAINT user_page_preferences_page_check
 CHECK (page IN ('notifications','today','yourteam','lineup','players_in_championship','rivals','plots','classification','round_mvps','picks','admin'));

-- Actor and source-derived fields come exclusively from the authenticated R server.
CREATE FUNCTION public.pick_change(p_actor text,p_league text,p_season text,p_action text,p_data jsonb)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE
 membership jsonb; is_admin boolean; defaults integer; target text:=p_data->>'round_id';
 saved pick_rounds; club_ids text[]; blocked_ids text[]; selection text[]; eligible jsonb;
 requested integer; effective integer; cutoff timestamptz; version integer; actor_label text;
BEGIN
 SELECT verified_leagues->p_league INTO membership FROM worker_accounts WHERE account_id=p_actor FOR SHARE;
 IF membership IS NULL THEN RETURN jsonb_build_object('error','League membership is awaiting verification.'); END IF;
 IF p_action='visit' THEN
   INSERT INTO pick_leagues(league) VALUES(p_league) ON CONFLICT DO NOTHING;
 END IF;
 SELECT default_count INTO STRICT defaults FROM pick_leagues WHERE league=p_league FOR UPDATE;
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
   UPDATE pick_leagues SET default_count=(p_data->>'count')::integer WHERE league=p_league;
 ELSE
   IF coalesce(p_season,'unknown') IN ('','unknown') OR (coalesce(membership->>'season','unknown') NOT IN ('','unknown',p_season)) THEN
     RETURN jsonb_build_object('error','Season identity has changed or is unavailable.'); END IF;
   SELECT * INTO saved FROM pick_rounds WHERE league=p_league AND season=p_season AND round_id=target;
   IF p_action='entry' THEN
     IF saved.required IS NULL OR saved.deadline<=clock_timestamp() THEN RETURN jsonb_build_object('error','Entries are closed.'); END IF;
     selection:=ARRAY(SELECT jsonb_array_elements_text(p_data->'players'));
     IF cardinality(selection)<>saved.required OR (SELECT count(DISTINCT x) FROM unnest(selection) x)<>saved.required
        OR NOT saved.pool ?& selection THEN RETURN jsonb_build_object('error','Select the required number of distinct eligible players.'); END IF;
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
       eligible:=p_data->'pool';
       IF cardinality(club_ids)=0 OR jsonb_typeof(eligible) IS DISTINCT FROM 'object'
         OR (SELECT count(*) FROM jsonb_object_keys(eligible))<effective OR eligible ?| blocked_ids
         OR EXISTS (SELECT FROM jsonb_each(eligible) e WHERE (e.value->>'club') IS NULL OR NOT (e.value->>'club'=ANY(club_ids)))
         OR p_data->>'source_at' IS NULL THEN RETURN jsonb_build_object('error','The eligible pool is incomplete or too small.'); END IF;
     END IF;
     INSERT INTO pick_rounds(league,season,round_id,competition,scoring,number,deadline,clubs,exclusions,count_override,required,pool,source_at)
     VALUES(p_league,p_season,target,p_data->>'competition_id',p_data->>'scoring_version',(p_data->>'number')::integer,cutoff,
       club_ids,blocked_ids,requested,effective,eligible,(p_data->>'source_at')::timestamptz)
     ON CONFLICT (league,season,round_id) DO UPDATE SET clubs=EXCLUDED.clubs,exclusions=EXCLUDED.exclusions,
       count_override=EXCLUDED.count_override,required=EXCLUDED.required,pool=EXCLUDED.pool,deadline=EXCLUDED.deadline,
       competition=EXCLUDED.competition,scoring=EXCLUDED.scoring,number=EXCLUDED.number,
       source_at=EXCLUDED.source_at,revision=pick_rounds.revision+1;
   ELSE RAISE EXCEPTION 'Unknown pick action'; END IF;
 END IF;
 RETURN jsonb_build_object('ok',true);
END $$;

CREATE FUNCTION public.pick_read(p_actor text,p_league text,p_season text,p_round text DEFAULT NULL,p_home boolean DEFAULT false)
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
   'deadline',current_round.deadline,'locked',current_round.deadline<=cutoff,'admin',viewer.admin,
   'own',(SELECT jsonb_build_object('players',players,'revision',revision) FROM pick_entries
   WHERE league=p_league AND season=p_season AND round_id=current_round.round_id AND account=p_actor)) INTO result;
 IF p_home THEN RETURN result; END IF;
 RETURN result || jsonb_build_object(
   'default_count',(SELECT default_count FROM pick_leagues WHERE league=p_league),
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
REVOKE ALL ON FUNCTION public.pick_read(text,text,text,text,boolean),public.pick_change(text,text,text,text,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.pick_read(text,text,text,text,boolean),public.pick_change(text,text,text,text,jsonb) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

BEGIN;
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
COMMIT;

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

ALTER TABLE public.user_page_preferences DROP CONSTRAINT user_page_preferences_page_check;
ALTER TABLE public.user_page_preferences ADD CONSTRAINT user_page_preferences_page_check
 CHECK (page IN ('notifications','today','yourteam','lineup','players_in_championship','rivals','plots','classification','round_mvps','picks','league_transfers','admin'));

-- Explicit button requests only advance factual jobs already discovered by the worker.
CREATE OR REPLACE FUNCTION public.worker_page_refresh(p_account text,p_league text,p_team text,p_page text,
  p_round text DEFAULT '',p_history boolean DEFAULT false)
RETURNS integer LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE
  a record;
  handlers text[];
  requested timestamptz := clock_timestamp();
  eligible integer;
BEGIN
  SELECT enabled,auth_status,generation,verified_leagues,excluded_leagues,rate_limited_until
    INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
  IF NOT FOUND OR NOT a.enabled OR a.auth_status<>'active' OR coalesce(p_team,'')=''
    OR NOT (a.verified_leagues ? p_league) OR a.excluded_leagues ? p_league
    OR a.rate_limited_until>now() OR EXISTS (SELECT 1 FROM blocked_leagues WHERE championship_id=p_league)
  THEN RETURN 0; END IF;

  handlers := CASE p_page
    WHEN 'classification' THEN ARRAY['get_classification_round_catalog','get_classification_round_ranking','get_round_dreamteam'] ||
      CASE WHEN p_history THEN ARRAY['get_user_team_rounds','get_teams','fm_worker_finances'] ELSE '{}'::text[] END
    WHEN 'league_transfers' THEN ARRAY['get_championship_pressroom','get_teams']
    WHEN 'today' THEN ARRAY['get_market_players','get_user_team_info','get_championship_pressroom','get_team_acquisition_capacity']
    WHEN 'lineup' THEN ARRAY['get_worker_http_read','get_finished_rounds','get_lineup_match_details']
    WHEN 'yourteam' THEN ARRAY['get_players_from_team','get_my_market_players','get_roster_bids','get_user_team_info','get_championship_pressroom']
    WHEN 'players_in_championship' THEN ARRAY['get_championship_players','get_teams','get_user_team_info']
    WHEN 'plots' THEN ARRAY['get_classification_round_catalog','get_classification_round_ranking','get_user_team_rounds','get_teams','get_championship_players','get_championship_pressroom']
    WHEN 'round_mvps' THEN ARRAY['get_mvp_saved_catalog','get_championship_players']
    WHEN 'notifications' THEN ARRAY['get_notifications','get_notification_unread']
    WHEN 'admin' THEN ARRAY['get_user_team_info','get_active_championships']
    WHEN 'login' THEN ARRAY['get_user_team_info','get_players_from_team','get_finished_rounds','get_team_acquisition_capacity','get_championship_pressroom','get_notification_unread']
  END;
  IF handlers IS NULL THEN RETURN 0; END IF;

  WITH targets AS MATERIALIZED (
    SELECT j.account_id,j.resource_key,j.owner,j.started_at,j.league_refresh_at
    FROM worker_jobs j
    WHERE j.account_id=p_account AND j.generation=a.generation AND j.descriptor->>'handler'=ANY(handlers)
      AND (j.last_error IS NULL OR (j.descriptor->>'handler'='fm_worker_finances'
        AND string_to_array(j.last_error,',') <@ ARRAY['source_rejected_1_userteam_information','source_rejected_1_userteam_moneymovements']))
      AND CASE WHEN j.descriptor->>'handler' IN ('get_notifications','get_notification_unread','get_active_championships')
        THEN j.descriptor->'context'->>'championship_id'=''
        ELSE j.descriptor->'context'->>'championship_id'=p_league AND
          NOT EXISTS (SELECT 1 FROM unnest(ARRAY['competition_id','season','scoring_version']) field
            WHERE a.verified_leagues->p_league->>field NOT IN ('','unknown')
            AND coalesce(j.descriptor->'context'->>field,'unknown') NOT IN ('','unknown',a.verified_leagues->p_league->>field))
        END
      AND (j.descriptor->>'handler'='get_user_team_rounds' OR j.descriptor->'context'->>'user_team_id' IN ('',p_team))
      AND CASE j.descriptor->>'handler'
        WHEN 'get_worker_http_read' THEN j.descriptor->'args'->'query'->>'userteamId'=p_team
          AND j.descriptor->'args'->'query'->>'championshipId'=p_league
          AND j.descriptor->'args'->>'route' IN ('/1/userteam/lineup','/1/userteam/roster','/1/userteam/information','/5/strategy/availables')
        WHEN 'get_classification_round_ranking' THEN CASE WHEN p_round<>'' THEN j.descriptor->'args'->>'round_id'=p_round ELSE j.native_interval_seconds<=300 END
        WHEN 'get_round_dreamteam' THEN CASE WHEN p_round<>'' THEN j.descriptor->'args'->>'reference'=p_round ELSE NOT p_history AND j.native_interval_seconds<=300 END
        ELSE true END
      AND worker_finance_context_matches(j.descriptor,a.verified_leagues->p_league)
      AND NOT worker_has_resolved_peer(p_account,j.descriptor)
    ORDER BY j.resource_key FOR UPDATE OF j
  ), queued AS (
    UPDATE worker_jobs j SET league_refresh_at=requested,requested_at=greatest(j.requested_at,requested),
      due_at=CASE WHEN t.owner IS NULL THEN least(j.due_at,now()) ELSE j.due_at END
    FROM targets t WHERE j.account_id=t.account_id AND j.resource_key=t.resource_key
      AND (t.league_refresh_at IS NULL OR (t.owner IS NOT NULL AND t.started_at>=t.league_refresh_at
        AND requested-t.league_refresh_at>=interval '5 seconds'))
  )
  SELECT count(*) INTO eligible FROM targets;
  RETURN eligible;
END $$;
REVOKE ALL ON FUNCTION public.worker_page_refresh(text,text,text,text,text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.worker_page_refresh(text,text,text,text,text,boolean) TO service_role;
NOTIFY pgrst,'reload schema';

-- Keep the RPC text interface while storing the same UTC instant as the fixture budget.
BEGIN;
SET LOCAL lock_timeout = '5s';
LOCK TABLE public.worker_club_lineup_requests IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
 IF EXISTS (SELECT 1 FROM public.worker_club_lineup_requests
            WHERE kickoff !~* '[T ][0-9]{2}:[0-9]{2}.*(Z|[+-][0-9]{2}(:?[0-9]{2})?)$') THEN
   RAISE EXCEPTION 'Cannot convert a kickoff without a source UTC offset';
 END IF;
END $$;
ALTER TABLE public.worker_club_lineup_requests ALTER COLUMN kickoff TYPE timestamptz USING kickoff::timestamptz;

CREATE OR REPLACE FUNCTION public.worker_request_club_lineup(p_account text,p_descriptor jsonb,p_match text,p_round text,p_kickoff text)
RETURNS text LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE ctx jsonb:=p_descriptor->'context'; k text:=p_descriptor->>'resource_key'; a worker_accounts; budget worker_club_lineup_limits;
BEGIN
 IF p_descriptor->>'handler' IS DISTINCT FROM 'get_club_lineups' OR ctx->>'account_id' IS DISTINCT FROM p_account
 OR coalesce(ctx->>'competition_id','') NOT IN ('504e4f584d8bec9a67000079','51c96d15e67621cf7000000d','51ad1f8f52c92e260f00000a')
 OR p_descriptor->'args' IS DISTINCT FROM jsonb_build_object('championship_id',ctx->>'championship_id','manual_only',true)
 OR coalesce(k,'') !~ '^[a-f0-9]{64}$' OR coalesce(p_match,'') !~ '^[[:alnum:]_-]{1,128}$'
 OR coalesce(p_round,'') !~ '^[[:alnum:]_-]{1,128}$' THEN RETURN 'unavailable'; END IF;
 IF p_kickoff IS NULL OR p_kickoff !~* '[T ][0-9]{2}:[0-9]{2}.*(Z|[+-][0-9]{2}(:?[0-9]{2})?)$' THEN RETURN 'outside_window'; END IF;
 IF p_kickoff::timestamptz<=now() OR p_kickoff::timestamptz>now()+interval '90 minutes'
 THEN RETURN 'outside_window'; END IF;
 SELECT * INTO a FROM worker_accounts WHERE account_id=p_account FOR SHARE;
 IF NOT FOUND OR NOT a.enabled OR a.auth_status<>'active' OR NOT (a.verified_leagues ? (ctx->>'championship_id'))
 OR a.excluded_leagues ? (ctx->>'championship_id') OR EXISTS(SELECT 1 FROM blocked_leagues WHERE championship_id=ctx->>'championship_id')
 OR a.verified_leagues->(ctx->>'championship_id')->>'competition_id' IS DISTINCT FROM ctx->>'competition_id'
 OR NOT worker_finance_context_matches(p_descriptor,a.verified_leagues->(ctx->>'championship_id')) THEN RETURN 'unavailable'; END IF;
 -- Use the same job-then-request lock order as claim, publish and release.
 PERFORM 1 FROM worker_jobs WHERE account_id=p_account AND resource_key=k FOR UPDATE;
 DELETE FROM worker_club_lineup_limits WHERE account_id=p_account AND kickoff<now()-interval '7 days';
 INSERT INTO worker_club_lineup_limits(account_id,kickoff,match_id,competition_id)
 VALUES(p_account,p_kickoff::timestamptz,p_match,ctx->>'competition_id') ON CONFLICT DO NOTHING;
 SELECT * INTO STRICT budget FROM worker_club_lineup_limits
 WHERE account_id=p_account AND kickoff=p_kickoff::timestamptz AND competition_id=ctx->>'competition_id' AND match_id=p_match FOR UPDATE;
 IF budget.checks>=2 THEN RETURN 'limit_reached'; END IF;
 IF budget.reserved_until>now() THEN RETURN 'busy'; END IF;
 IF budget.checks=1 AND now()<greatest(budget.last_check+interval '15 minutes',budget.kickoff-interval '30 minutes')
 THEN RETURN 'retry_at:'||ceil(extract(epoch from greatest(budget.last_check+interval '15 minutes',budget.kickoff-interval '30 minutes')))::bigint; END IF;
 INSERT INTO worker_club_lineup_requests AS r(account_id,resource_key,generation,match_id,round_id,kickoff,competition_id)
 VALUES(p_account,k,a.generation,p_match,p_round,p_kickoff::timestamptz,ctx->>'competition_id')
 ON CONFLICT(account_id,resource_key) DO UPDATE SET generation=excluded.generation,match_id=excluded.match_id,
 competition_id=excluded.competition_id,round_id=excluded.round_id,kickoff=excluded.kickoff,requested_at=now(),consumed_at=NULL
 WHERE r.generation<>excluded.generation OR r.requested_at<now()-interval '3 minutes'
 OR (r.consumed_at IS NOT NULL AND r.match_id<>excluded.match_id);
 IF NOT FOUND THEN RETURN 'busy'; END IF;
 UPDATE worker_club_lineup_limits SET reserved_until=now()+interval '3 minutes'
 WHERE account_id=p_account AND kickoff=p_kickoff::timestamptz AND competition_id=ctx->>'competition_id' AND match_id=p_match;
 IF NOT worker_enqueue(p_account,p_descriptor,86400,10) THEN RAISE EXCEPTION 'Could not queue club check'; END IF;
 RETURN 'requested';
END $$;

CREATE OR REPLACE FUNCTION public.worker_take_club_lineup(p_account text,p_key text,p_owner text,p_generation bigint)
RETURNS jsonb LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE req jsonb; attempts integer; retry_at timestamptz;
BEGIN
 IF NOT worker_guard(p_account,p_key,p_owner,p_generation) THEN RETURN NULL; END IF;
 UPDATE worker_club_lineup_requests SET consumed_at=now() WHERE account_id=p_account AND resource_key=p_key
 AND generation=p_generation AND consumed_at IS NULL AND requested_at>=now()-interval '3 minutes' AND kickoff::timestamptz>now()
 RETURNING jsonb_build_object('competition_id',competition_id,'match_id',match_id,'round_id',round_id,'kickoff',
   to_char(kickoff AT TIME ZONE 'UTC', CASE WHEN date_trunc('milliseconds',kickoff)=kickoff
     THEN 'YYYY-MM-DD"T"HH24:MI:SS.MS"Z"' ELSE 'YYYY-MM-DD"T"HH24:MI:SS.US"Z"' END)) INTO req;
 IF req IS NULL THEN RETURN NULL; END IF;
 -- Count a single consumed permit, even if the worker later times out. Expired queued taps cost no attempt.
 UPDATE worker_club_lineup_limits SET checks=checks+1,last_check=now(),reserved_until=NULL
 WHERE account_id=p_account AND kickoff=(req->>'kickoff')::timestamptz AND match_id=req->>'match_id' AND competition_id=req->>'competition_id'
 AND checks<2 AND (checks=0 OR now()>=greatest(last_check+interval '15 minutes',kickoff-interval '30 minutes'))
 RETURNING checks,greatest(last_check+interval '15 minutes',kickoff-interval '30 minutes') INTO attempts,retry_at;
 IF NOT FOUND THEN RETURN NULL; END IF;
 RETURN req || jsonb_build_object('checks',attempts,'retry_at',extract(epoch from retry_at));
END $$;

NOTIFY pgrst,'reload schema';
COMMIT;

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

BEGIN;
ALTER TABLE public.player_round_history_checks ADD COLUMN reported_rounds jsonb;
CREATE TABLE public.duel_leagues (
 league text PRIMARY KEY REFERENCES public.pick_leagues, enabled boolean NOT NULL,
 changed_at timestamptz NOT NULL DEFAULT clock_timestamp()
);
CREATE TABLE public.duel_rounds (
 league text REFERENCES public.duel_leagues, season text, round_id text, number integer NOT NULL,
 competition text NOT NULL, scoring text NOT NULL, kickoff timestamptz NOT NULL,
 published_at timestamptz NOT NULL DEFAULT clock_timestamp(), finished boolean NOT NULL DEFAULT false,
 calendar_at timestamptz NOT NULL, closed_at timestamptz, recovery_at timestamptz, audit_requested_at timestamptz, teams jsonb NOT NULL, pairs jsonb NOT NULL, double_team text,
 PRIMARY KEY (league,season,round_id)
);
CREATE TABLE public.duel_squads (
 league text, season text, round_id text, team text, anchor_at timestamptz NOT NULL,
 anchor jsonb NOT NULL, squad jsonb, history_at timestamptz,
 PRIMARY KEY (league,season,round_id,team),
 FOREIGN KEY (league,season,round_id) REFERENCES public.duel_rounds
);
ALTER TABLE public.duel_leagues ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.duel_rounds ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.duel_squads ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.duel_leagues,public.duel_rounds,public.duel_squads FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE ON public.duel_leagues,public.duel_rounds,public.duel_squads TO service_role;
ALTER TABLE public.user_page_preferences DROP CONSTRAINT user_page_preferences_page_check;
ALTER TABLE public.user_page_preferences ADD CHECK (page IN ('notifications','today','yourteam','lineup','players_in_championship','rivals','plots','classification','round_mvps','picks','duels','league_transfers','admin'));

CREATE FUNCTION public.duel_enable(p_actor text,p_league text,p_enabled boolean,p_verified jsonb DEFAULT NULL) RETURNS jsonb
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE candidate jsonb; membership jsonb;
BEGIN
 SELECT a.verified_leagues->p_league INTO membership FROM pick_members m JOIN worker_accounts a ON a.account_id=m.account
 WHERE m.league=p_league AND m.account=p_actor AND m.admin AND a.verified_leagues ? p_league FOR SHARE OF m,a;
 IF NOT FOUND THEN RETURN '{"error":"permission"}'; END IF;
 INSERT INTO duel_leagues(league,enabled) VALUES(p_league,p_enabled) ON CONFLICT(league)
 DO UPDATE SET enabled=excluded.enabled,changed_at=clock_timestamp() WHERE duel_leagues.enabled<>excluded.enabled;
 IF p_enabled AND (p_verified->>'valid_until')::timestamptz>=clock_timestamp()
   AND NOT EXISTS(SELECT FROM unnest(ARRAY['competition_id','season','scoring_version']) k
   WHERE coalesce(p_verified->>k,'unknown') IN ('','unknown') OR
   coalesce(membership->>k,'unknown') NOT IN ('','unknown',p_verified->>k)) THEN
   FOR candidate IN SELECT value FROM jsonb_array_elements(p_verified->'rounds') LOOP
     PERFORM duel_publish(p_league,p_verified->>'season',p_verified->>'competition_id',p_verified->>'scoring_version',
       candidate->>'id',(candidate->>'number')::integer,(candidate->>'kickoff')::timestamptz,
       (p_verified->>'observed_at')::timestamptz,p_verified->'teams');
   END LOOP;
 END IF;
 RETURN '{"ok":true}';
END $$;

-- Serialize each draw with enable/disable and the season's double-duty history.
CREATE FUNCTION public.duel_publish(p_league text,p_season text,p_competition text,p_scoring text,
 p_round text,p_number integer,p_kickoff timestamptz,p_calendar_at timestamptz,p_teams jsonb)
RETURNS void LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE ids text[]; twice text; pairs jsonb:='[]'; n integer; i integer; instant timestamptz;
BEGIN
 PERFORM 1 FROM duel_leagues WHERE league=p_league AND enabled FOR UPDATE;
 instant:=clock_timestamp();
 IF NOT FOUND OR p_kickoff<=instant OR p_kickoff>instant+interval '24 hours'
   OR EXISTS(SELECT FROM duel_rounds WHERE (league,season,round_id)=(p_league,p_season,p_round)) THEN RETURN; END IF;
 SELECT array_agg(team ORDER BY random()) INTO ids FROM jsonb_object_keys(p_teams) team;
 n:=coalesce(cardinality(ids),0);
 IF n>=3 AND n%2=1 THEN
   SELECT t INTO twice FROM unnest(ids) t LEFT JOIN duel_rounds r
     ON r.league=p_league AND r.season=p_season AND r.double_team=t GROUP BY t ORDER BY count(r.round_id),random() LIMIT 1;
   ids:=array_remove(ids,twice);
   pairs:=jsonb_build_array(jsonb_build_array(twice,ids[1]),jsonb_build_array(twice,ids[2]));
   ids:=ids[3:cardinality(ids)];
 END IF;
 IF n>=2 THEN
   FOR i IN 1..cardinality(ids) BY 2 LOOP pairs:=pairs||jsonb_build_array(jsonb_build_array(ids[i],ids[i+1])); END LOOP;
 END IF;
 -- An empty schedule records the verified fewer-than-two decision for this round.
 INSERT INTO duel_rounds(league,season,round_id,number,competition,scoring,kickoff,calendar_at,teams,pairs,double_team)
 VALUES(p_league,p_season,p_round,p_number,p_competition,p_scoring,p_kickoff,p_calendar_at,p_teams,pairs,twice);
END $$;

CREATE INDEX duel_complete_history ON public.player_round_history_checks
 (championship_id,season,competition_id,scoring_version,player_id,checked_at DESC) WHERE reported_rounds IS NOT NULL;
CREATE INDEX duel_worker_inputs ON public.worker_snapshots
 ((context->>'championship_id'),(context->>'season'),handler,(context->>'user_team_id'),observed_at DESC)
 WHERE handler IN ('get_finished_rounds','get_teams','get_players_from_team','get_championship_pressroom')
 AND (status IN ('ok','empty') OR (handler='get_players_from_team' AND status='partial'));

-- One metadata query per worker heartbeat. No player history, chunks or secrets here.
CREATE FUNCTION public.duel_work() RETURNS SETOF jsonb LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 WITH eligible AS MATERIALIZED (
 SELECT DISTINCT ON (d.league,s.context->>'season',s.context->>'competition_id',s.context->>'scoring_version',s.handler,s.context->>'user_team_id')
 d.league,s.context->>'season' season,s.context->>'competition_id' competition,s.context->>'scoring_version' scoring,
 s.handler,s.context->>'user_team_id' team,s.account_id,s.resource_key,s.version,s.observed_at,s.valid_until,s.parts,s.json_bytes,s.sha256,s.completeness,s.status
 FROM duel_leagues d JOIN worker_snapshots s ON s.context->>'championship_id'=d.league
 JOIN worker_accounts a ON a.account_id=s.account_id AND a.enabled AND a.auth_status='active'
 AND a.verified_leagues ? d.league AND NOT a.excluded_leagues ? d.league
 WHERE (d.enabled OR EXISTS (SELECT FROM duel_rounds r WHERE r.league=d.league AND r.pairs<>'[]' AND (NOT r.finished OR
 EXISTS(SELECT FROM jsonb_object_keys(r.teams) t WHERE NOT EXISTS(SELECT FROM duel_squads q WHERE
 (q.league,q.season,q.round_id,q.team)=(r.league,r.season,r.round_id,t) AND q.squad IS NOT NULL)))))
 AND s.handler IN ('get_finished_rounds','get_teams','get_players_from_team','get_championship_pressroom')
 AND coalesce(s.descriptor->'args'->>'facts_only','false')='false'
 AND (s.handler<>'get_players_from_team' OR EXISTS(SELECT FROM duel_rounds r WHERE
   (r.league,r.season)=(d.league,s.context->>'season') AND r.pairs<>'[]' AND r.teams ? (s.context->>'user_team_id')
   AND NOT EXISTS(SELECT FROM duel_squads q WHERE (q.league,q.season,q.round_id,q.team)=
   (r.league,r.season,r.round_id,s.context->>'user_team_id') AND (q.squad IS NOT NULL OR r.kickoff>now()))))
 AND ((s.status IN ('ok','empty') AND s.completeness<>'partial') OR (s.handler='get_players_from_team' AND s.status='partial'))
 AND NOT EXISTS (SELECT FROM blocked_leagues b WHERE b.championship_id=d.league)
 AND NOT EXISTS (SELECT FROM unnest(ARRAY['competition_id','season','scoring_version']) k WHERE
 coalesce(s.context->>k,'unknown') IN ('','unknown') OR coalesce(a.verified_leagues->d.league->>k,'unknown') NOT IN ('','unknown',s.context->>k))
 ORDER BY d.league,s.context->>'season',s.context->>'competition_id',s.context->>'scoring_version',s.handler,s.context->>'user_team_id',s.observed_at DESC
 ), scopes AS (SELECT league,season,competition,scoring,jsonb_agg(to_jsonb(e)-ARRAY['league','season','competition','scoring']) sources
 FROM eligible e GROUP BY league,season,competition,scoring)
 SELECT to_jsonb(s)||jsonb_build_object('enabled',d.enabled,'rounds',coalesce((
 SELECT jsonb_object_agg(r.round_id,jsonb_build_object('kickoff',r.kickoff,'finished',r.finished,'calendar_at',r.calendar_at,
 'recovery_at',r.recovery_at,'pending',(SELECT jsonb_object_agg(t,jsonb_build_object('at',q.anchor_at,'players',q.anchor)) FROM jsonb_object_keys(r.teams) t
 LEFT JOIN duel_squads q ON (q.league,q.season,q.round_id,q.team)=(r.league,r.season,r.round_id,t)
 WHERE q.squad IS NULL AND (q.anchor_at IS NULL OR now()>=r.kickoff) AND r.pairs<>'[]'))) FROM duel_rounds r WHERE
 (r.league,r.season,r.competition,r.scoring)=(s.league,s.season,s.competition,s.scoring)), '{}'))
 FROM scopes s JOIN duel_leagues d USING(league)
$$;

CREATE FUNCTION public.duel_record(p_league text,p_season text,p_round text,p_kickoff timestamptz,
 p_calendar_at timestamptz,p_finished boolean,p_squads jsonb) RETURNS void
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE r duel_rounds; item record;
BEGIN
 SELECT * INTO STRICT r FROM duel_rounds WHERE (league,season,round_id)=(p_league,p_season,p_round) FOR UPDATE;
 IF p_calendar_at>=r.calendar_at THEN
   IF p_kickoff<>r.kickoff THEN
     UPDATE duel_squads SET squad=NULL,history_at=NULL WHERE (league,season,round_id)=(p_league,p_season,p_round);
   END IF;
   UPDATE duel_rounds SET kickoff=p_kickoff,finished=p_finished,calendar_at=p_calendar_at,
    closed_at=CASE WHEN p_finished THEN coalesce(r.closed_at,p_calendar_at) END
    WHERE (league,season,round_id)=(p_league,p_season,p_round)
    AND (kickoff,finished,calendar_at) IS DISTINCT FROM (p_kickoff,p_finished,p_calendar_at);
 ELSIF p_kickoff<>r.kickoff THEN RETURN;
 END IF;
 FOR item IN SELECT * FROM jsonb_each(p_squads) LOOP
   IF NOT r.teams ? item.key THEN RAISE EXCEPTION 'Invalid squad participant'; END IF;
   INSERT INTO duel_squads(league,season,round_id,team,anchor_at,anchor,squad,history_at)
   VALUES(p_league,p_season,p_round,item.key,(item.value->>'at')::timestamptz,item.value->'players',
    nullif(item.value->'squad','null'),(item.value->>'history_at')::timestamptz)
   ON CONFLICT(league,season,round_id,team) DO UPDATE SET anchor_at=excluded.anchor_at,anchor=excluded.anchor,
   squad=excluded.squad,history_at=excluded.history_at WHERE duel_squads.squad IS NULL AND
   (excluded.squad IS NOT NULL OR abs(extract(epoch FROM excluded.anchor_at-p_kickoff))<abs(extract(epoch FROM duel_squads.anchor_at-p_kickoff)));
 END LOOP;
END $$;

-- Bring forward existing factual jobs only for unresolved kickoff evidence.
CREATE FUNCTION public.duel_recover(p_league text,p_season text,p_round text,p_teams text[],p_audit boolean)
RETURNS void LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE r duel_rounds; observer text; audit boolean;
BEGIN
 SELECT * INTO r FROM duel_rounds WHERE (league,season,round_id)=(p_league,p_season,p_round)
 AND (recovery_at IS NULL OR recovery_at<now()-interval '5 minutes') FOR UPDATE;
 IF NOT FOUND OR NOT EXISTS(SELECT FROM unnest(p_teams) t WHERE r.teams ? t AND NOT EXISTS
  (SELECT FROM duel_squads q WHERE (q.league,q.season,q.round_id,q.team)=(p_league,p_season,p_round,t) AND q.squad IS NOT NULL))
 THEN RETURN; END IF;
 SELECT account_id INTO observer FROM worker_accounts a WHERE enabled AND auth_status='active'
 AND verified_leagues ? p_league AND NOT excluded_leagues ? p_league AND (rate_limited_until IS NULL OR rate_limited_until<=now())
 AND NOT EXISTS(SELECT FROM blocked_leagues WHERE championship_id=p_league)
 AND EXISTS(SELECT FROM worker_jobs j WHERE j.account_id=a.account_id AND j.generation=a.generation
  AND j.descriptor->'context' @> jsonb_build_object('championship_id',p_league,'season',p_season,'competition_id',r.competition,'scoring_version',r.scoring)
  AND j.descriptor->>'handler'='get_championship_pressroom') ORDER BY account_id LIMIT 1;
 IF observer IS NULL THEN RETURN; END IF;
 audit:=p_audit AND (r.audit_requested_at IS NULL OR r.audit_requested_at<now()-interval '1 hour');
 UPDATE worker_jobs j SET due_at=least(due_at,now()),
 last_audit_at=CASE WHEN audit AND descriptor->>'handler'='get_championship_pressroom' THEN NULL ELSE last_audit_at END
 FROM worker_accounts a WHERE j.account_id=observer AND a.account_id=j.account_id AND a.generation=j.generation AND j.owner IS NULL
 AND j.descriptor->'context' @> jsonb_build_object('championship_id',p_league,'season',p_season,'competition_id',r.competition,'scoring_version',r.scoring)
 AND ((j.descriptor->>'handler'='get_championship_pressroom' AND now()>=r.kickoff) OR
 (j.descriptor->>'handler'='get_players_from_team' AND j.descriptor->'context'->>'user_team_id'=ANY(p_teams)));
 UPDATE duel_rounds SET recovery_at=now(),audit_requested_at=CASE WHEN audit THEN now() ELSE audit_requested_at END
 WHERE (league,season,round_id)=(p_league,p_season,p_round);
END $$;

CREATE FUNCTION public.duel_read(p_actor text,p_league text,p_season text,p_round text DEFAULT NULL,p_standings boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE result jsonb;
BEGIN
 IF NOT EXISTS (SELECT FROM worker_accounts WHERE account_id=p_actor AND verified_leagues ? p_league) THEN
   RETURN '{"error":"permission"}'; END IF;
 WITH rounds AS MATERIALIZED (SELECT * FROM duel_rounds WHERE league=p_league AND season=p_season AND pairs<>'[]'),
 selected AS MATERIALIZED (SELECT r.* FROM rounds r WHERE p_standings OR r.round_id=coalesce(p_round,
   (SELECT round_id FROM rounds ORDER BY kickoff DESC LIMIT 1))),
 squads AS MATERIALIZED (SELECT s.round_id,s.team,s.squad FROM duel_squads s JOIN selected USING(league,season,round_id)
   WHERE s.squad IS NOT NULL),
 wanted AS MATERIALIZED (SELECT DISTINCT s.round_id,r.number,r.competition,r.scoring,r.closed_at,k.id FROM squads s
   JOIN selected r USING(round_id) CROSS JOIN LATERAL jsonb_object_keys(s.squad) k(id) WHERE r.finished),
 scores AS (SELECT w.round_id,w.id,
   CASE WHEN absent.confirmed THEN NULL ELSE v.points END points,
   CASE WHEN absent.confirmed THEN 'unscored'
     WHEN v.score_status IS DISTINCT FROM 'final' AND v.observed_at<w.closed_at THEN 'provisional'
     ELSE v.score_status END score_status FROM wanted w LEFT JOIN LATERAL (
   SELECT x.points,x.score_status,x.observed_at FROM player_round_points_latest x
   WHERE (x.championship_id,x.season,x.competition_id,x.scoring_version,x.round,x.player_id)=
    (p_league,p_season,w.competition,w.scoring,w.number,w.id)
   AND (x.round_id=w.round_id OR (nullif(x.round_id,'') IS NULL AND NOT EXISTS
    (SELECT FROM match_history_entities other WHERE (other.championship_id,other.season,other.competition_id,other.scoring_version,other.round,other.player_id)=
      (p_league,p_season,w.competition,w.scoring,w.number,w.id) AND other.source_round_key LIKE 'id:%' AND other.source_round_key<>'id:'||w.round_id)))
   ORDER BY x.observed_at DESC,(x.round_id=w.round_id) DESC NULLS LAST,x.source_round_key LIMIT 1) v ON true
   LEFT JOIN LATERAL (SELECT NOT (c.reported_rounds ?| ARRAY['id:'||w.round_id,'number:'||w.number]) confirmed
     FROM player_round_history_checks c WHERE (c.championship_id,c.season,c.competition_id,c.scoring_version,c.player_id)=
     (p_league,p_season,w.competition,w.scoring,w.id) AND c.reported_rounds IS NOT NULL
     AND c.checked_at>=w.closed_at AND (v.observed_at IS NULL OR c.checked_at>=v.observed_at)
     ORDER BY c.checked_at DESC LIMIT 1) absent ON true),
 ranked AS MATERIALIZED (
   SELECT s.round_id,s.team,v.points,v.score_status,
    row_number() OVER(PARTITION BY s.round_id,s.team ORDER BY v.points DESC NULLS LAST,k.id) slot
   FROM squads s CROSS JOIN LATERAL jsonb_object_keys(s.squad) k(id)
   LEFT JOIN scores v ON (v.round_id,v.id)=(s.round_id,k.id) WHERE p_standings),
 ready AS (SELECT s.round_id,s.team FROM squads s JOIN selected r USING(round_id) WHERE p_standings AND r.finished
   AND NOT EXISTS (SELECT FROM ranked x WHERE (x.round_id,x.team)=(s.round_id,s.team) AND
   (x.score_status='provisional' OR (x.points IS NULL AND x.score_status IS DISTINCT FROM 'unscored')))),
 opponents AS (SELECT r.round_id,p.v->>i team,p.v->>(1-i) rival,r.teams->>(p.v->>i) label,r.number
   FROM selected r CROSS JOIN LATERAL jsonb_array_elements(r.pairs) p(v) CROSS JOIN generate_series(0,1) i WHERE p_standings),
 paired_scores AS (SELECT p.round_id,p.team,p.rival,
   sum(CASE WHEN l.points>r.points THEN 1 WHEN l.points=r.points THEN 0.5 ELSE 0 END) total
   FROM opponents p JOIN ranked l ON (l.round_id,l.team)=(p.round_id,p.team)
   JOIN ranked r ON (r.round_id,r.team,r.slot)=(p.round_id,p.rival,l.slot)
   WHERE l.points IS NOT NULL AND r.points IS NOT NULL GROUP BY p.round_id,p.team,p.rival),
 subtotals AS (SELECT p.*,CASE WHEN a.team IS NOT NULL AND b.team IS NOT NULL THEN coalesce(d.total,0) END total
   FROM opponents p LEFT JOIN ready a ON (a.round_id,a.team)=(p.round_id,p.team)
   LEFT JOIN ready b ON (b.round_id,b.team)=(p.round_id,p.rival)
   LEFT JOIN paired_scores d ON (d.round_id,d.team,d.rival)=(p.round_id,p.team,p.rival)),
 daily AS (SELECT round_id,number,team,label,CASE WHEN count(total)=count(*) THEN avg(total) END points
   FROM subtotals GROUP BY round_id,number,team,label),
 season_totals AS (SELECT team,(array_agg(label ORDER BY number DESC))[1] name,count(points) played,sum(points) points
   FROM daily GROUP BY team),
 standings AS (SELECT *,CASE WHEN points IS NOT NULL THEN rank() OVER(ORDER BY points DESC NULLS LAST) END rank FROM season_totals)
 SELECT jsonb_build_object('admin',EXISTS(SELECT FROM pick_members WHERE league=p_league AND account=p_actor AND admin),
 'enabled',coalesce((SELECT enabled FROM duel_leagues WHERE league=p_league),false),
 'rounds',(SELECT jsonb_agg(jsonb_build_object('id',round_id,'number',number) ORDER BY kickoff DESC) FROM rounds WHERE p_round IS DISTINCT FROM ''),
 'standings',(SELECT jsonb_agg(to_jsonb(t) ORDER BY t.rank,t.name) FROM standings t),
 'details',(SELECT jsonb_agg(jsonb_build_object('id',r.round_id,'number',r.number,'kickoff',r.kickoff,
 'teams',r.teams,'pairs',r.pairs,'finished',r.finished,'double',r.double_team,
 'squads',(SELECT jsonb_object_agg(s.team,s.squad) FROM squads s WHERE s.round_id=r.round_id),
 'scores',(SELECT jsonb_object_agg(x.id,jsonb_build_object('points',x.points,'status',x.score_status))
 FROM scores x WHERE x.round_id=r.round_id)) ORDER BY r.kickoff DESC) FROM selected r WHERE NOT p_standings)) INTO result;
 RETURN result;
END $$;
REVOKE ALL ON FUNCTION public.duel_enable(text,text,boolean,jsonb),public.duel_recover(text,text,text,text[],boolean),public.duel_work(),
 public.duel_publish(text,text,text,text,text,integer,timestamptz,timestamptz,jsonb),
 public.duel_record(text,text,text,timestamptz,timestamptz,boolean,jsonb),
 public.duel_read(text,text,text,text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.duel_enable(text,text,boolean,jsonb),public.duel_recover(text,text,text,text[],boolean),public.duel_work(),
 public.duel_publish(text,text,text,text,text,integer,timestamptz,timestamptz,jsonb),
 public.duel_record(text,text,text,timestamptz,timestamptz,boolean,jsonb),
 public.duel_read(text,text,text,text,boolean) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

BEGIN;
CREATE TABLE public.stat_leagues (
 league text PRIMARY KEY REFERENCES public.pick_leagues, enabled boolean NOT NULL DEFAULT false,
 required integer NOT NULL DEFAULT 4 CHECK (required>0)
);
CREATE TABLE public.stat_rounds (
 league text REFERENCES public.stat_leagues, season text, round_id text, competition text NOT NULL, scoring text NOT NULL,
 number integer NOT NULL, category integer NOT NULL CHECK (category BETWEEN 0 AND 3),
 required integer NOT NULL CHECK (required>0), kickoff timestamptz NOT NULL, pool jsonb NOT NULL,
 fixtures text[] NOT NULL CHECK (cardinality(fixtures)>0), catalog_at timestamptz NOT NULL,
 calendar_at timestamptz NOT NULL, PRIMARY KEY(league,season,round_id)
);
CREATE TABLE public.stat_picks (
 league text, season text, round_id text, account text, player text, saved_at timestamptz NOT NULL DEFAULT clock_timestamp(),
 PRIMARY KEY(league,season,round_id,account,player),
 FOREIGN KEY(league,season,round_id) REFERENCES public.stat_rounds,
 FOREIGN KEY(league,account) REFERENCES public.pick_members(league,account)
);
CREATE TABLE public.stat_matches (
 league text, season text, round_id text, match_id text, observed_at timestamptz NOT NULL, source_at timestamptz,
 kickoff timestamptz NOT NULL, complete boolean NOT NULL, final boolean NOT NULL, players jsonb NOT NULL,
 PRIMARY KEY(league,season,round_id,match_id), FOREIGN KEY(league,season,round_id) REFERENCES public.stat_rounds
);
ALTER TABLE public.stat_leagues ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.stat_rounds ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.stat_picks ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.stat_matches ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.stat_leagues,public.stat_rounds,public.stat_picks,public.stat_matches FROM PUBLIC,anon,authenticated;
GRANT SELECT, INSERT, UPDATE ON public.stat_leagues,public.stat_rounds,public.stat_matches TO service_role;
GRANT SELECT, INSERT ON public.stat_picks TO service_role;

ALTER TABLE public.user_page_preferences DROP CONSTRAINT user_page_preferences_page_check;
ALTER TABLE public.user_page_preferences ADD CHECK (page IN ('notifications','today','yourteam','lineup','players_in_championship','rivals','plots','classification','round_mvps','picks','duels','stats_round','league_transfers','admin'));

CREATE FUNCTION public.stat_member(p_actor text,p_league text,p_season text) RETURNS boolean
LANGUAGE sql STABLE SET search_path=public,pg_temp AS $$
 SELECT EXISTS(SELECT FROM pick_members m JOIN worker_accounts a ON a.account_id=m.account
 WHERE (m.account,m.league)=(p_actor,p_league) AND a.verified_leagues ? p_league
 AND NOT a.excluded_leagues ? p_league AND NOT EXISTS(SELECT FROM blocked_leagues WHERE championship_id=p_league)
 AND coalesce(nullif(nullif(a.verified_leagues->p_league->>'season','unknown'),''),p_season)=p_season
 AND p_season NOT IN ('','unknown'))
$$;

CREATE FUNCTION public.stat_change(p_actor text,p_league text,p_season text,p_action text,p_data jsonb) RETURNS jsonb
LANGUAGE plpgsql SET search_path=public,pg_temp AS $$
DECLARE r stat_rounds; additions text[]; saved integer;
BEGIN
 IF NOT stat_member(p_actor,p_league,p_season) THEN RETURN '{"error":"permission"}'; END IF;
 IF p_action='configure' THEN
   PERFORM 1 FROM pick_members WHERE (account,league)=(p_actor,p_league) AND admin FOR SHARE;
   IF NOT FOUND THEN RETURN '{"error":"permission"}'; END IF;
   INSERT INTO stat_leagues(league,enabled,required) VALUES(p_league,(p_data->>'enabled')::boolean,(p_data->>'required')::integer)
   ON CONFLICT(league) DO UPDATE SET enabled=excluded.enabled,required=excluded.required;
 ELSIF p_action='add' THEN
   SELECT * INTO r FROM stat_rounds WHERE (league,season,round_id)=(p_league,p_season,p_data->>'round') FOR UPDATE;
   IF NOT FOUND OR r.kickoff<=clock_timestamp() THEN RETURN '{"error":"closed"}'; END IF;
   SELECT array_agg(DISTINCT id) INTO additions FROM jsonb_array_elements_text(p_data->'players') id;
   IF additions IS NULL OR NOT r.pool ?& additions THEN RETURN '{"error":"invalid"}'; END IF;
   SELECT count(*) INTO saved FROM (SELECT player FROM stat_picks WHERE
     (league,season,round_id,account)=(p_league,p_season,r.round_id,p_actor) UNION SELECT unnest(additions)) u;
   IF saved>r.required THEN RETURN '{"error":"limit"}'; END IF;
   INSERT INTO stat_picks(league,season,round_id,account,player)
   SELECT p_league,p_season,r.round_id,p_actor,unnest(additions) ON CONFLICT DO NOTHING;
 ELSE RETURN '{"error":"invalid"}'; END IF;
 RETURN '{"ok":true}';
END $$;

-- Called from the existing scoped match job. Only the nearest verified future round opens.
CREATE FUNCTION public.stat_sync(p_league text,p_season text,p_competition text,p_scoring text,p_action text,p_data jsonb)
RETURNS jsonb LANGUAGE plpgsql SET search_path=public,pg_temp AS $$
DECLARE cfg stat_leagues; r stat_rounds; item jsonb; fixture_ids text[]; cycle integer; next_id text;
BEGIN
 SELECT * INTO cfg FROM stat_leagues WHERE league=p_league;
 IF NOT FOUND THEN RETURN '{}'; END IF;
 IF p_action='open' THEN
   SELECT * INTO cfg FROM stat_leagues WHERE league=p_league FOR UPDATE;
   IF cfg.enabled AND (p_data->>'kickoff')::timestamptz>clock_timestamp()
     AND (p_data->>'valid_until')::timestamptz>clock_timestamp()
     AND NOT EXISTS(SELECT FROM stat_rounds WHERE league=p_league AND season=p_season AND kickoff>clock_timestamp())
     AND (SELECT count(*) FROM jsonb_object_keys(p_data->'pool'))>=cfg.required THEN
     SELECT count(*)%4 INTO cycle FROM stat_rounds WHERE league=p_league AND season=p_season;
     INSERT INTO stat_rounds SELECT p_league,p_season,p_data->>'round',p_competition,p_scoring,
       (p_data->>'number')::integer,cycle,cfg.required,(p_data->>'kickoff')::timestamptz,p_data->'pool',
       ARRAY(SELECT jsonb_array_elements_text(p_data->'fixtures')),(p_data->>'catalog_at')::timestamptz,(p_data->>'calendar_at')::timestamptz
       ON CONFLICT DO NOTHING;
   END IF;
 ELSIF p_action='record' THEN
 -- Reconcile source fixture changes even after initial publication. Never reopen a closed entry.
 FOR item IN SELECT value FROM jsonb_array_elements(p_data->'calendar') LOOP
   fixture_ids:=ARRAY(SELECT jsonb_array_elements_text(item->'fixtures'));
   UPDATE stat_rounds s SET fixtures=fixture_ids,calendar_at=(p_data->>'calendar_at')::timestamptz,
     kickoff=CASE WHEN s.kickoff>clock_timestamp() THEN (item->>'kickoff')::timestamptz ELSE least(s.kickoff,(item->>'kickoff')::timestamptz) END
   WHERE (s.league,s.season,s.round_id,s.competition,s.scoring)=(p_league,p_season,item->>'round',p_competition,p_scoring)
   AND s.calendar_at<=(p_data->>'calendar_at')::timestamptz AND cardinality(fixture_ids)>0
   AND (s.fixtures<>fixture_ids OR (s.kickoff<>(item->>'kickoff')::timestamptz AND (s.kickoff>clock_timestamp() OR s.kickoff>(item->>'kickoff')::timestamptz)));
 END LOOP;
   FOR item IN SELECT value FROM jsonb_array_elements(p_data->'matches') LOOP
     SELECT * INTO r FROM stat_rounds WHERE (league,season,round_id,competition,scoring)=
       (p_league,p_season,item->>'round',p_competition,p_scoring);
     IF FOUND AND item->>'id'=ANY(r.fixtures) THEN
       INSERT INTO stat_matches VALUES(p_league,p_season,r.round_id,item->>'id',(item->>'observed_at')::timestamptz,
         (item->>'source_at')::timestamptz,(item->>'kickoff')::timestamptz,(item->>'complete')::boolean,(item->>'final')::boolean,item->'players')
       ON CONFLICT(league,season,round_id,match_id) DO UPDATE SET observed_at=excluded.observed_at,
         source_at=excluded.source_at,kickoff=excluded.kickoff,complete=excluded.complete,final=excluded.final,players=excluded.players
       WHERE excluded.observed_at>stat_matches.observed_at AND (excluded.complete OR NOT stat_matches.complete) AND (excluded.final OR NOT stat_matches.final);
     END IF;
   END LOOP;
 ELSIF p_action<>'work' THEN RETURN '{"error":"invalid"}'; END IF;
 IF p_action<>'work' THEN RETURN '{"ok":true}'; END IF;
 SELECT round_id INTO next_id FROM stat_rounds WHERE league=p_league AND season=p_season AND kickoff>clock_timestamp() LIMIT 1;
 RETURN jsonb_build_object('open',cfg.enabled AND next_id IS NULL,'rounds',(
 SELECT jsonb_object_agg(round_id,jsonb_build_object('kickoff',kickoff,'fixtures',fixtures))
 FROM stat_rounds WHERE (league,season,competition,scoring)=(p_league,p_season,p_competition,p_scoring)),'matches',(
 SELECT jsonb_object_agg(f.id,jsonb_build_object('at',m.observed_at,'category',s.category,'recover',m.match_id IS NULL OR NOT m.complete OR (m.observed_at<m.kickoff+interval '48 hours' AND m.observed_at<=now()-interval '6 hours')))
 FROM stat_rounds s CROSS JOIN LATERAL unnest(s.fixtures) f(id)
 LEFT JOIN stat_matches m ON (m.league,m.season,m.round_id,m.match_id)=(s.league,s.season,s.round_id,f.id)
 WHERE (s.league,s.season,s.competition,s.scoring)=(p_league,p_season,p_competition,p_scoring) AND s.kickoff<=clock_timestamp()
 AND (m.match_id IS NULL OR NOT m.complete OR (m.observed_at<m.kickoff+interval '48 hours' AND m.observed_at<=now()-interval '6 hours') OR p_data->'visible' ? f.id)
 AND EXISTS(SELECT FROM stat_picks p WHERE (p.league,p.season,p.round_id)=(s.league,s.season,s.round_id))));
END $$;

-- A corrected match already saved by the interactive lineup card shares the same
-- scoring write and transaction. No game lookup is needed in the browser.
ALTER TABLE public.lineup_match_details ADD COLUMN stat_events jsonb, ADD COLUMN stat_source_at timestamptz;
CREATE FUNCTION public.stat_saved_match() RETURNS trigger LANGUAGE plpgsql SET search_path=public,pg_temp AS $$
DECLARE category_index integer; covered boolean; observation jsonb;
BEGIN
 SELECT r.category INTO category_index FROM stat_rounds r WHERE
 (r.league,r.season,r.round_id,r.competition,r.scoring)=(NEW.championship_id,NEW.season,NEW.round_id,NEW.competition_id,NEW.scoring_version)
 AND NEW.match_id=ANY(r.fixtures);
 IF NOT FOUND THEN RETURN NEW; END IF;
 covered:=(NEW.stat_events->>'final')::boolean AND NOT EXISTS(SELECT FROM jsonb_each(NEW.stat_events->'players') p
   WHERE p.value->>category_index IS NULL);
 SELECT jsonb_build_object('id',NEW.match_id,'round',NEW.round_id,'kickoff',NEW.stat_events->>'kickoff',
   'observed_at',NEW.observed_at,'source_at',NEW.stat_source_at,'players',NEW.stat_events->'players',
   'final',NEW.stat_events->'final','complete',covered) INTO observation;
 PERFORM stat_sync(NEW.championship_id,NEW.season,NEW.competition_id,NEW.scoring_version,'record',
   jsonb_build_object('matches',jsonb_build_array(observation)));
 RETURN NEW;
END $$;
REVOKE ALL ON FUNCTION public.stat_saved_match() FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.stat_saved_match() TO service_role;
CREATE TRIGGER stat_saved_match AFTER INSERT OR UPDATE ON public.lineup_match_details
 FOR EACH ROW WHEN (NEW.stat_events IS NOT NULL) EXECUTE FUNCTION public.stat_saved_match();

CREATE FUNCTION public.stat_read(p_actor text,p_league text,p_season text,p_round text DEFAULT NULL,p_view text DEFAULT 'menu')
RETURNS jsonb LANGUAGE plpgsql STABLE SET search_path=public,pg_temp AS $$
DECLARE cfg stat_leagues; r stat_rounds; upcoming jsonb; mine text[]; reveal boolean; entries jsonb; standings jsonb; rounds jsonb;
BEGIN
 IF NOT stat_member(p_actor,p_league,p_season) THEN RETURN '{"error":"permission"}'; END IF;
 SELECT * INTO cfg FROM stat_leagues WHERE league=p_league;
 SELECT jsonb_build_object('id',s.round_id,'number',s.number,'category',s.category,'kickoff',s.kickoff,'required',s.required,
 'saved',(SELECT count(*) FROM stat_picks p WHERE (p.league,p.season,p.round_id,p.account)=(p_league,p_season,s.round_id,p_actor)))
 INTO upcoming FROM stat_rounds s WHERE league=p_league AND season=p_season AND kickoff>now() ORDER BY kickoff LIMIT 1;
 IF p_view IN ('entry','results') THEN
   SELECT * INTO r FROM stat_rounds WHERE league=p_league AND season=p_season AND
    (p_round IS NULL OR round_id=p_round) ORDER BY (kickoff>now()) DESC,abs(extract(epoch FROM kickoff-now())) LIMIT 1;
   SELECT array_agg(player ORDER BY saved_at,player) INTO mine FROM stat_picks WHERE
    (league,season,round_id,account)=(p_league,p_season,r.round_id,p_actor);
   reveal:=r.kickoff<=now() OR coalesce(cardinality(mine),0)=r.required;
   SELECT jsonb_agg(jsonb_build_object('id',round_id,'number',number) ORDER BY kickoff DESC) INTO rounds
    FROM stat_rounds WHERE league=p_league AND season=p_season;
 END IF;
 IF (p_view='results' AND reveal) OR p_view='standings' THEN
   WITH selected AS MATERIALIZED (SELECT s.league,s.season,s.round_id,s.fixtures,s.category FROM stat_rounds s WHERE s.league=p_league AND s.season=p_season
    AND CASE WHEN p_view='results' THEN s.round_id=r.round_id ELSE s.kickoff<=now() END),
   picked AS MATERIALIZED (SELECT p.* FROM selected s JOIN stat_picks p USING(league,season,round_id)),
   scores AS MATERIALIZED (SELECT s.round_id,k.player,
    CASE WHEN count(v.n)=cardinality(s.fixtures) THEN sum(v.n) END AS points
    FROM selected s JOIN (SELECT DISTINCT round_id,player FROM picked) k USING(round_id)
    CROSS JOIN LATERAL unnest(s.fixtures) f(id)
    LEFT JOIN stat_matches m ON (m.league,m.season,m.round_id,m.match_id)=(s.league,s.season,s.round_id,f.id)
    CROSS JOIN LATERAL (SELECT CASE WHEN m.final THEN CASE WHEN NOT m.players ? k.player THEN 0
     ELSE (m.players->k.player->>s.category)::integer END END AS n) v GROUP BY s.round_id,k.player,s.fixtures),
   totals AS MATERIALIZED (SELECT p.account,p.round_id,CASE WHEN count(points)=count(*) THEN sum(points) END points,
     CASE WHEN p_view='results' THEN jsonb_object_agg(p.player,sc.points) END players
     FROM picked p JOIN scores sc USING(round_id,player) GROUP BY p.account,p.round_id),
   ranks AS (SELECT m.label,CASE WHEN count(t.round_id)=0 THEN 0 ELSE sum(t.points) END points,
     count(t.round_id)>count(t.points) pending FROM pick_members m LEFT JOIN totals t ON m.account=t.account
     WHERE m.league=p_league GROUP BY m.account,m.label),
   ranked AS (SELECT *,CASE WHEN points IS NOT NULL THEN rank() OVER(ORDER BY points DESC NULLS LAST) END rank FROM ranks)
   SELECT CASE WHEN p_view='results' THEN (SELECT jsonb_agg(jsonb_build_object('label',m.label,'players',t.players,'points',t.points)
     ORDER BY t.points DESC NULLS LAST,m.label) FROM totals t JOIN pick_members m ON (m.league,m.account)=(p_league,t.account)) END,
    CASE WHEN p_view='standings' THEN (SELECT jsonb_agg(to_jsonb(x) ORDER BY rank,label) FROM ranked x) END INTO entries,standings;
 END IF;
 RETURN jsonb_build_object('enabled',coalesce(cfg.enabled,false),'required',coalesce(cfg.required,4),
 'next_category',(SELECT count(*)%4 FROM stat_rounds WHERE league=p_league AND season=p_season),
 'admin',(SELECT admin FROM pick_members WHERE (league,account)=(p_league,p_actor)),'upcoming',upcoming,
 'rounds',rounds,'round',CASE WHEN r.round_id IS NOT NULL THEN jsonb_build_object('id',r.round_id,'number',r.number,
 'category',r.category,'required',r.required,'kickoff',r.kickoff,'closed',r.kickoff<=now(),'mine',mine,'reveal',reveal,
 'pool',CASE WHEN p_view='entry' THEN r.pool END,'names',CASE WHEN p_view='results' AND reveal THEN
 (SELECT jsonb_object_agg(player,r.pool->player->>'name') FROM (SELECT DISTINCT player FROM stat_picks WHERE
 (league,season,round_id)=(p_league,p_season,r.round_id)) ids) END) END,'entries',entries,'standings',standings);
END $$;
REVOKE ALL ON FUNCTION public.stat_member(text,text,text), public.stat_change(text,text,text,text,jsonb),
 public.stat_read(text,text,text,text,text), public.stat_sync(text,text,text,text,text,jsonb) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.stat_member(text,text,text), public.stat_change(text,text,text,text,jsonb),
 public.stat_read(text,text,text,text,text), public.stat_sync(text,text,text,text,text,jsonb) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;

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

BEGIN;
-- Use the league's first published Pick round while Stats Round is preparing its own player pool.
CREATE FUNCTION public.stat_preferred_pick(p_league text,p_season text,p_competition text,p_scoring text)
RETURNS jsonb LANGUAGE sql STABLE STRICT SET search_path=public,pg_temp AS $$
 SELECT jsonb_build_object('id',p.round_id,'number',p.number,'kickoff',p.deadline)
 FROM pick_rounds p
 WHERE (p.league,p.season,p.competition,p.scoring)=(p_league,p_season,p_competition,p_scoring)
   AND p.required IS NOT NULL AND p.deadline>now()
   AND NOT EXISTS (SELECT FROM stat_rounds s WHERE
     (s.league,s.season,s.round_id)=(p.league,p.season,p.round_id))
 ORDER BY p.deadline,p.number,p.round_id LIMIT 1
$$;
REVOKE ALL ON FUNCTION public.stat_preferred_pick(text,text,text,text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.stat_preferred_pick(text,text,text,text) TO service_role;

CREATE OR REPLACE FUNCTION public.stat_sync(p_league text,p_season text,p_competition text,p_scoring text,p_action text,p_data jsonb)
RETURNS jsonb LANGUAGE plpgsql SET search_path=public,pg_temp AS $$
DECLARE cfg stat_leagues; r stat_rounds; item jsonb; fixture_ids text[]; cycle integer; next_id text; preferred jsonb;
BEGIN
 SELECT * INTO cfg FROM stat_leagues WHERE league=p_league;
 IF NOT FOUND THEN RETURN '{}'; END IF;
 IF p_action='open' THEN
   SELECT * INTO cfg FROM stat_leagues WHERE league=p_league FOR UPDATE;
   preferred := stat_preferred_pick(p_league,p_season,p_competition,p_scoring);
   IF cfg.enabled AND (preferred IS NULL OR preferred->>'id'=p_data->>'round') AND (p_data->>'kickoff')::timestamptz>clock_timestamp()
     AND (p_data->>'valid_until')::timestamptz>clock_timestamp()
     AND NOT EXISTS(SELECT FROM stat_rounds WHERE league=p_league AND season=p_season AND kickoff>clock_timestamp())
     AND (SELECT count(*) FROM jsonb_object_keys(p_data->'pool'))>=cfg.required THEN
     SELECT count(*)%4 INTO cycle FROM stat_rounds WHERE league=p_league AND season=p_season;
     INSERT INTO stat_rounds SELECT p_league,p_season,p_data->>'round',p_competition,p_scoring,
       (p_data->>'number')::integer,cycle,cfg.required,(p_data->>'kickoff')::timestamptz,p_data->'pool',
       ARRAY(SELECT jsonb_array_elements_text(p_data->'fixtures')),(p_data->>'catalog_at')::timestamptz,(p_data->>'calendar_at')::timestamptz
       ON CONFLICT DO NOTHING;
   END IF;
 ELSIF p_action='record' THEN
 -- Reconcile source fixture changes even after initial publication. Never reopen a closed entry.
 FOR item IN SELECT value FROM jsonb_array_elements(p_data->'calendar') LOOP
   fixture_ids:=ARRAY(SELECT jsonb_array_elements_text(item->'fixtures'));
   UPDATE stat_rounds s SET fixtures=fixture_ids,calendar_at=(p_data->>'calendar_at')::timestamptz,
     kickoff=CASE WHEN s.kickoff>clock_timestamp() THEN (item->>'kickoff')::timestamptz ELSE least(s.kickoff,(item->>'kickoff')::timestamptz) END
   WHERE (s.league,s.season,s.round_id,s.competition,s.scoring)=(p_league,p_season,item->>'round',p_competition,p_scoring)
   AND s.calendar_at<=(p_data->>'calendar_at')::timestamptz AND cardinality(fixture_ids)>0
   AND (s.fixtures<>fixture_ids OR (s.kickoff<>(item->>'kickoff')::timestamptz AND (s.kickoff>clock_timestamp() OR s.kickoff>(item->>'kickoff')::timestamptz)));
 END LOOP;
   FOR item IN SELECT value FROM jsonb_array_elements(p_data->'matches') LOOP
     SELECT * INTO r FROM stat_rounds WHERE (league,season,round_id,competition,scoring)=
       (p_league,p_season,item->>'round',p_competition,p_scoring);
     IF FOUND AND item->>'id'=ANY(r.fixtures) THEN
       INSERT INTO stat_matches VALUES(p_league,p_season,r.round_id,item->>'id',(item->>'observed_at')::timestamptz,
         (item->>'source_at')::timestamptz,(item->>'kickoff')::timestamptz,(item->>'complete')::boolean,(item->>'final')::boolean,item->'players')
       ON CONFLICT(league,season,round_id,match_id) DO UPDATE SET observed_at=excluded.observed_at,
         source_at=excluded.source_at,kickoff=excluded.kickoff,complete=excluded.complete,final=excluded.final,players=excluded.players
       WHERE excluded.observed_at>stat_matches.observed_at AND (excluded.complete OR NOT stat_matches.complete) AND (excluded.final OR NOT stat_matches.final);
     END IF;
   END LOOP;
 ELSIF p_action<>'work' THEN RETURN '{"error":"invalid"}'; END IF;
 IF p_action<>'work' THEN RETURN '{"ok":true}'; END IF;
 SELECT round_id INTO next_id FROM stat_rounds WHERE league=p_league AND season=p_season AND kickoff>clock_timestamp() LIMIT 1;
 RETURN jsonb_build_object('open',cfg.enabled AND next_id IS NULL,
 'preferred',CASE WHEN cfg.enabled AND next_id IS NULL THEN stat_preferred_pick(p_league,p_season,p_competition,p_scoring) END,
 'rounds',CASE WHEN next_id IS NOT NULL AND p_data->>'feed' IN ('get_real_clubs','get_championship_players')
   THEN NULL ELSE (
 SELECT jsonb_object_agg(round_id,jsonb_build_object('kickoff',kickoff,'fixtures',fixtures))
 FROM stat_rounds WHERE (league,season,competition,scoring)=(p_league,p_season,p_competition,p_scoring)) END,
 'matches',CASE WHEN p_data ? 'feed' THEN NULL ELSE (
 SELECT jsonb_object_agg(f.id,jsonb_build_object('at',m.observed_at,'category',s.category,'recover',m.match_id IS NULL OR NOT m.complete OR (m.observed_at<m.kickoff+interval '48 hours' AND m.observed_at<=now()-interval '6 hours')))
 FROM stat_rounds s CROSS JOIN LATERAL unnest(s.fixtures) f(id)
 LEFT JOIN stat_matches m ON (m.league,m.season,m.round_id,m.match_id)=(s.league,s.season,s.round_id,f.id)
 WHERE (s.league,s.season,s.competition,s.scoring)=(p_league,p_season,p_competition,p_scoring) AND s.kickoff<=clock_timestamp()
 AND (m.match_id IS NULL OR NOT m.complete OR (m.observed_at<m.kickoff+interval '48 hours' AND m.observed_at<=now()-interval '6 hours') OR p_data->'visible' ? f.id)
 AND EXISTS(SELECT FROM stat_picks p WHERE (p.league,p.season,p.round_id)=(s.league,s.season,s.round_id))) END);
END $$;

CREATE OR REPLACE FUNCTION public.stat_read(p_actor text,p_league text,p_season text,p_round text DEFAULT NULL,p_view text DEFAULT 'menu')
RETURNS jsonb LANGUAGE plpgsql STABLE SET search_path=public,pg_temp AS $$
DECLARE cfg stat_leagues; r stat_rounds; upcoming jsonb; mine text[]; reveal boolean; entries jsonb; standings jsonb; rounds jsonb;
BEGIN
 IF NOT stat_member(p_actor,p_league,p_season) THEN RETURN '{"error":"permission"}'; END IF;
 SELECT * INTO cfg FROM stat_leagues WHERE league=p_league;
 SELECT jsonb_build_object('id',s.round_id,'number',s.number,'category',s.category,'kickoff',s.kickoff,'required',s.required,
 'saved',(SELECT count(*) FROM stat_picks p WHERE (p.league,p.season,p.round_id,p.account)=(p_league,p_season,s.round_id,p_actor)))
 INTO upcoming FROM stat_rounds s WHERE league=p_league AND season=p_season AND kickoff>now() ORDER BY kickoff LIMIT 1;
 IF p_view IN ('entry','results') THEN
   SELECT * INTO r FROM stat_rounds WHERE league=p_league AND season=p_season AND
    (p_round IS NULL OR round_id=p_round) ORDER BY (kickoff>now()) DESC,abs(extract(epoch FROM kickoff-now())) LIMIT 1;
   SELECT array_agg(player ORDER BY saved_at,player) INTO mine FROM stat_picks WHERE
    (league,season,round_id,account)=(p_league,p_season,r.round_id,p_actor);
   reveal:=r.kickoff<=now() OR coalesce(cardinality(mine),0)=r.required;
   SELECT jsonb_agg(jsonb_build_object('id',round_id,'number',number) ORDER BY kickoff DESC) INTO rounds
    FROM stat_rounds WHERE league=p_league AND season=p_season;
 END IF;
 IF (p_view='results' AND reveal) OR p_view='standings' THEN
   WITH selected AS MATERIALIZED (SELECT s.league,s.season,s.round_id,s.fixtures,s.category FROM stat_rounds s WHERE s.league=p_league AND s.season=p_season
    AND CASE WHEN p_view='results' THEN s.round_id=r.round_id ELSE s.kickoff<=now() END),
   picked AS MATERIALIZED (SELECT p.* FROM selected s JOIN stat_picks p USING(league,season,round_id)),
   scores AS MATERIALIZED (SELECT s.round_id,k.player,
    CASE WHEN count(v.n)=cardinality(s.fixtures) THEN sum(v.n) END AS points
    FROM selected s JOIN (SELECT DISTINCT round_id,player FROM picked) k USING(round_id)
    CROSS JOIN LATERAL unnest(s.fixtures) f(id)
    LEFT JOIN stat_matches m ON (m.league,m.season,m.round_id,m.match_id)=(s.league,s.season,s.round_id,f.id)
    CROSS JOIN LATERAL (SELECT CASE WHEN m.final THEN CASE WHEN NOT m.players ? k.player THEN 0
     ELSE (m.players->k.player->>s.category)::integer END END AS n) v GROUP BY s.round_id,k.player,s.fixtures),
   totals AS MATERIALIZED (SELECT p.account,p.round_id,CASE WHEN count(points)=count(*) THEN sum(points) END points,
     CASE WHEN p_view='results' THEN jsonb_object_agg(p.player,sc.points) END players
     FROM picked p JOIN scores sc USING(round_id,player) GROUP BY p.account,p.round_id),
   ranks AS (SELECT m.label,CASE WHEN count(t.round_id)=0 THEN 0 ELSE sum(t.points) END points,
     count(t.round_id)>count(t.points) pending FROM pick_members m LEFT JOIN totals t ON m.account=t.account
     WHERE m.league=p_league GROUP BY m.account,m.label),
   ranked AS (SELECT *,CASE WHEN points IS NOT NULL THEN rank() OVER(ORDER BY points DESC NULLS LAST) END rank FROM ranks)
   SELECT CASE WHEN p_view='results' THEN (SELECT jsonb_agg(jsonb_build_object('label',m.label,'players',t.players,'points',t.points)
     ORDER BY t.points DESC NULLS LAST,m.label) FROM totals t JOIN pick_members m ON (m.league,m.account)=(p_league,t.account)) END,
    CASE WHEN p_view='standings' THEN (SELECT jsonb_agg(to_jsonb(x) ORDER BY rank,label) FROM ranked x) END INTO entries,standings;
 END IF;
 RETURN jsonb_build_object('enabled',coalesce(cfg.enabled,false),'required',coalesce(cfg.required,4),
 'preferred',CASE WHEN upcoming IS NULL THEN (
   SELECT stat_preferred_pick(p_league,p_season,a.verified_leagues->p_league->>'competition_id',
     a.verified_leagues->p_league->>'scoring_version') FROM worker_accounts a WHERE a.account_id=p_actor) END,
 'next_category',(SELECT count(*)%4 FROM stat_rounds WHERE league=p_league AND season=p_season),
 'admin',(SELECT admin FROM pick_members WHERE (league,account)=(p_league,p_actor)),'upcoming',upcoming,
 'rounds',rounds,'round',CASE WHEN r.round_id IS NOT NULL THEN jsonb_build_object('id',r.round_id,'number',r.number,
 'category',r.category,'required',r.required,'kickoff',r.kickoff,'closed',r.kickoff<=now(),'mine',mine,'reveal',reveal,
 'pool',CASE WHEN p_view='entry' THEN r.pool END,'names',CASE WHEN p_view='results' AND reveal THEN
 (SELECT jsonb_object_agg(player,r.pool->player->>'name') FROM (SELECT DISTINCT player FROM stat_picks WHERE
 (league,season,round_id)=(p_league,p_season,r.round_id)) ids) END) END,'entries',entries,'standings',standings);
END $$;
COMMIT;
