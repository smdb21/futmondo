# LigaRadar

After the league administration and Squad Duels migrations, apply the Stats Round migrations in order before deploying the Shiny app and factual worker.

1. `scripts/migrations/20261130013616_stats_round.sql`
2. `scripts/migrations/20261130015647_stats_round_weighted_events.sql`
3. `scripts/migrations/20261130021031_stats_round_taker_penalty.sql`
4. `scripts/migrations/20261130175854_stats_round_pick_schedule.sql`

The league administrator can then enable **Ronda de estadísticas** under Games. [Game rules and storage](docs/stats_round.md)

Apply `scripts/migrations/20261129161105_league_administration.sql` before releasing the updated Shiny app. The existing `admin` environment variable identifies the super admin by login email. League ownership, transfer offers and Pick of the Round assignments are stored in PostgreSQL. Members see their league administrator under **Admin**. [League administration](docs/admin_module.md#league-administration)

An R Shiny companion for inspecting players, squads, transfers, standings, league finances, official notifications, and historical results. Transactions are explicit manual actions.

For midseason championship restarts, apply `scripts/migrations/20261129090009_league_play_periods.sql` followed by `scripts/migrations/20261129142512_league_period_standings.sql`, then release the Shiny app and factual worker. Register a completed reset from **Admin → League restart**. League members can then choose **Season period** in Standings, Rivals, My Team and League transfers. [League restart guide](docs/league_play_periods.md)

## Run locally

Open this application directory and run:

```r
shiny::runApp(".")
```

Each user chooses their own display timezone under Home → Account settings → Display timezone. Without an explicit personal choice, the browser timezone is detected automatically; Spain (`Europe/Madrid`, including daylight saving) is the fallback if detection is unavailable. Personal choices are stored in the database and reused across sessions; LigaRadar administrators cannot change another user's timezone. Apply `scripts/migrations/20261115061026_user_timezones.sql` for existing databases before releasing this app version. No new packages or environment variables are needed. See [timezone preferences](docs/timezone_preferences.md).

Database event and observation timestamps use UTC. Existing installations should apply `scripts/migrations/20261129084705_utc_club_request_kickoff.sql` to convert stored club lineup kickoffs to PostgreSQL `timestamptz`. Fresh installations include this migration in `scripts/schema.sql`. [Database instants and civil dates](docs/timezone_preferences.md#database-instants-and-civil-dates)

Startup uses `global.R`, `ui.R`, and `server.R`. Install the packages recorded in `manifest.json`. On the welcome page, use the sign-in button to open the Futmondo credential dialog. After signing in, choose your league on Home and open a page. Keep credentials and HAR captures out of application bundles and logs.

The [data redesign plan](docs/data_architecture_redesign_plan.md) defines the current work. [Executed results](docs/data_review_results.md) distinguish implementation, isolated verification, and deployment.

## Product scope

The app retains observed data, historical accounting, descriptive statistics, official notifications, and manual roster/market actions. Predictions, Smart Bid, forecast-driven planners/optimizers, generated trading recommendations and unattended trading remain excluded. Explicit exceptions cover login-time coach hiring and factual acquisition through the Python worker. From 2026-11-16, signing in automatically connects factual sync; ordinary browsing reads the database.

The user-triggered **Lineup** page is an explicit exception: it compares observed recent-round averages to select a valid XI and outfield-covering bench. It makes no predictions or unattended changes; **Save to LigaRadar** is a separate manual action. Existing databases need `scripts/migrations/20261107191054_lineup_snapshots.sql` for durable lineup snapshots and the saved navigation page. See [lineup behavior and verification](docs/lineup_module.md).

Production runs on a Contabo VM using Docker/Dokploy. The Docker image starts Shiny and a supervised Python acquisition service. Accounts remain in interactive mode until they explicitly enable background sync. Opted-in browsing reads durable database snapshots, while the worker acquires source data and prepares finances independently of browser sessions. Pending work is distinct from acknowledged persistence. See [Python worker setup and contracts](docs/python_worker.md); production migration, deployment and authenticated acceptance are separate rollout steps.

## Database configuration

Configure these values on the R server, through the hosting secret store or a local ignored `.Renviron`:

```text
supabase_project_url=http://ligaradar-prod-rest:8080
supabase_secret_key=YOUR_PRODUCTION_SERVICE_JWT
admin=YOUR_ADMIN_LOGIN_EMAIL
```

The optional `admin` value identifies the account authorized for administrative actions. Database credentials remain server-side. Every new browser session checks database connectivity before enabling login, including administrator and remembered login. Missing database configuration or a failed check shows Database unavailable and keeps login disabled, with a Retry connection action. The read-only check uses the existing application_access main row; ensure the app-access migration is installed and the server key can read it. The startup check uses the existing foreground transport slot and retries a transient read failure once within its ten-second overall deadline. Dokploy app logs record sanitized failure categories for diagnosis. Browsing uses stored database observations; there is no live-source fallback. No new environment variable, dependency or migration is required.

Use the project base URL for `supabase_project_url`, without `/rest/v1`. The shared URL getter also accepts a copied REST base URL and removes its trailing `/rest/v1` and slashes before callers add the endpoint. A duplicated `/rest/v1/rest/v1/` returns HTTP 404 and prevents both reading and saving history. After correcting a hosted environment value, restart or redeploy the app so R receives it.

When the API cannot establish a season, an independently verified per-league mapping may be supplied:

```text
FUTMONDO_SEASON_CONTEXTS='{"league-id":"2026-27"}'
```

Do not infer a season from the calendar or borrow another league's scoring configuration.

For an existing launch-season database, run `Rscript scripts/repairs/repair_launch_season_baselines.R` from the project root to validate signed transfer baselines. Run it with `--apply` to rewrite and verify their season envelopes, then apply `scripts/migrations/20261129060657_launch_season_history.sql` in one transaction. The repair uses the existing server-side database configuration. [Season identity and rollout](docs/general_competition_context.md#launch-season-history)

For new databases, use `scripts/schema.sql`, which creates factual tables and explicit server-role privileges. Existing databases use the forward migrations described in [database migration and rollback](docs/database_migration.md). Football-only league blocking and account-wide last-league restoration require `scripts/migrations/20261112024500_football_leagues_and_selection.sql`; it installs durable blocking without deleting existing records. The separately approved `scripts/purge_basketball_leagues.sql` removes source-identified basketball league data. See [league selection and sport policy](docs/league_preferences.md). Do not replay old feature migrations after installing the factual schema.

## Data behavior

Resource reads share cached observations. Historical points are separate from cumulative totals and price snapshots. Unknown or partial history is shown explicitly; the app must not manufacture values to fill charts. League/account context remains attached to data and pending UI actions.

[Database schema](docs/database_schema.md), [player card](docs/selected_player_module.md), and [multi-league state](docs/multileague_state.md) document the retained contracts.

## Development and deployment

Run focused tests for the changed behavior. Shared infrastructure or application startup changes also require:

```sh
Rscript test/test_shiny_simulation.R
```

This harness blocks HTTP and uses offline account/league fixtures. Never run real trades as verification.

For the bilingual catalogue, Shiny lifecycle and two-session purchase checks, see [Display languages](docs/language.md). The browser language test optionally accepts `FUTMONDO_PLAYWRIGHT` as the path to an installed Playwright package.

The isolated PostgreSQL checks use `@electric-sql/pglite`; browser checks use Playwright. These are development tools, not deployed R dependencies. Set `FUTMONDO_TEST_NODE_MODULES` to their installation directory or use the documented default `/tmp/futmondo-review-tools/node_modules`. Browser fixtures that support `FUTMONDO_TEST_CHROMIUM` can use an existing Chromium executable at that path; otherwise Playwright uses its installed default browser.

```sh
node test/test_factual_schema.cjs
node test/test_observation_migration.cjs
Rscript test/test_page_information.R
Rscript test/test_player_availability_reuse.R
Rscript test/test_player_availability_store.R
node test/test_page_information.cjs
```

The page-information browser fixture starts its own synthetic server and checks three viewport widths in both themes. For full-app integration, start `Rscript test/test_browser_app.R` in a separate terminal, then run `node test/test_page_information_app.cjs`. Both use offline fixtures; the latter blocks external browser requests. See [information panels](docs/ui_information_disclosures.md) for the source/binding contract.

After a dependency change, regenerate and inspect the deployment manifest:

```r
rsconnect::writeManifest()
```

Exclude `.Renviron`, HAR files, `*.orig`, tests, internal docs, and development scripts. The installed bundler reads literal names per directory: keep both `.rscignore` and `Modules/.rscignore` updated, and run `Rscript test/test_deployment_contract.R` after regeneration. Manifest generation does not deploy the app. Production migration/deployment status is recorded separately in the results document.


Login-time coach hiring is an explicit user-requested exception to the removed automation scope. Lineup offers **Automatically hire coach**, enabled for a new browser preference and scoped to account/league. Choices are remembered in that browser only; no new environment variables, package dependencies, worker or schedule is required. Admin can explicitly retrieve/save missing full-XI and MVP selections. See [coach and round-award behavior](docs/coach_and_round_awards.md) for request limits, finality and persistence semantics.

## Optional seven-day remembered login

Remembered login is an explicit user-requested interactive-session feature. It never saves passwords or runs unattended account work. Install the pinned `sodium` dependency from `manifest.json` (`libsodium-dev` is needed when building that R package from source). Apply `scripts/migrations/20261101154802_remembered_logins.sql` for existing databases; new installations include the table in `scripts/schema.sql`.

Configure the following **server-only hosting secrets**, in addition to the existing Supabase URL and server-role key:

```text
FUTMONDO_REMEMBER_ENABLED=false
FUTMONDO_REMEMBER_KEY=YOUR_RANDOM_64_HEX_CHARACTER_KEY
```

Generate the key once using a cryptographically secure generator, for example `sodium::bin2hex(sodium::random(32))` in a private R console. Retain the same key across restarts and deploys. Never commit it, put it in a URL/client script, or use the database credential as the encryption key. Key rotation invalidates old remembered sessions.

HTTPS and same-origin cookie requests are required. Posit Connect Cloud may omit the original WebSocket `Origin`; in that case the cookie endpoint verifies the HTTP `Origin` against `Host`, or requires browser-controlled `Sec-Fetch-Site: same-origin` when the proxy rewrites Host. No paid hosting feature, background service or additional environment variable is needed. Proxies must preserve the HTTPS Origin and CSRF headers, plus either the public Host or browser Fetch Metadata. Keep `FUTMONDO_REMEMBER_ENABLED=false` for production until the hosted cookie flow has been checked in a private test deployment, then explicitly set it to `true`. Missing configuration disables the opt-in checkbox while ordinary login remains available. The local HTTPS browser check is `node test/test_remember_login_browser.cjs`; hosted smoke testing must confirm opt-in login, browser closure/reopen, app restart, logout and Android persistence. See [login behavior](docs/login_module.md) for expiry, retry, revocation, data retention and request costs.


Locker clause payments are read from Futmondo's authenticated `/2/locker/news` endpoint during active-session transfer loading. The `xml2` package parses the observed HTML payment template with network access disabled. Its dependency is included in the deployment manifest. No additional environment variables, saved authentication, scheduled worker, or database migration is needed.

My Team's incoming and leaving clause panels reuse safe, scoped player-clause observations from the existing private database evidence store within their original 60-second source deadline. `clause_transfer_store.R` adds no environment variables, packages or migration; existing server-side database configuration is required for durable reuse. Missing database access falls back to active-session source acquisition, while unsuccessful persistence remains retryable. No authentication secrets are included in these observations.


## Incremental transaction and player history

When background collection is enabled, the round-history display reads the saved league dataset in one shared batch, checking for updates at most once a minute while incomplete and every five minutes once loaded. Successful history survives freshness expiry; unchanged observations update check times without rebuilding the market cards. No new configuration or dependency is required. See [worker display and history recovery](docs/worker_display_history_recovery.md).

Active refreshes reuse verified history and query a 24-hour overlap behind the latest recorded source timestamp. Player score queries use observation time so corrections to older rounds are retained. Initial loads and periodic completeness audits still retrieve full histories. No new package or environment variable is required.

For transfer reuse across app restarts, apply `scripts/migrations/20261105201845_complete_history_baselines.sql` before deploying the updated app. New databases include it in `scripts/schema.sql`. The new server-only cache contains normalized factual records and completion metadata, never login tokens or passwords. Missing schema or an invalid snapshot safely falls back to source acquisition. The configured hosted database received this migration on 2026-11-05 (recorded version `20261105220658`). Release verification and performance limits are recorded in `docs/data_review_results.md`.

Home opens after password or remembered login. Its **Continue to…** shortcut uses the last page saved for that Futmondo account across devices and app restarts. Existing databases need `scripts/migrations/20261107050308_user_page_preferences.sql` (applied to the configured hosted database on 2026-11-06). New databases include it in `scripts/schema.sql`. See [saved page behavior and verification](docs/page_preferences.md).


## Docker / Dokploy hosting

For deployment on your own VPS, use [the Dokploy guide](docs/docker_deployment.md).
The Docker build publishes code-only availability fingerprints at `/player-card-runtime.json`
so the deployed player-card implementation can be verified without account data.
The production Dockerfile is `weapp2/Futmondo/Dockerfile`. In Dokploy set Provider
Build Path to `/weapp2/Futmondo`, Dockerfile Path to `Dockerfile`, and Docker Context
Path to `.`; disable Create Environment File. It uses R 4.6.1 and serves the app directly at `/` on container
port 3838. Enter the main domain in Dokploy's Domains settings and configure
HTTPS there; DNS contains only the server IP. Set existing server-only credentials
in Dokploy's runtime Environment tab, keeping the database as the durable store.
The development settings under `weapp2/docker` are separate from this image.

The Docker image retains an interrupted live Shiny session for up to **30 minutes**
after the server detects disconnection, with a matching browser reconnect window.
Redeploy in Dokploy to build/apply this customization; no new environment variable
is required. The same retained tab can resume its existing session, but page
discard/reload, container restart or expiry still ends that session. Retained
sessions use memory and can continue their existing timers; see the deployment
guide for build validation and resource limits.


## Multiple competitions and player transfers

Football competitions use their source competition and season identities. Existing databases must apply `scripts/migrations/20261110225848_general_competition_context.sql` before deploying this version; fresh databases use the updated schema. No new environment variables or R packages are required. Database migration and application deployment remain separate rollout steps, and the admission setting is unchanged.

Player IDs remain opaque source identities. An unchanged ID can accumulate club observations across competitions; a changed ID stays separate without inferred person merges. Existing unknown historical contexts remain intact and are not assigned to a season by date. See [competition context and transfer behavior](docs/general_competition_context.md) for durable metadata, history repair, exact scope, migration and source-evidence limitations.


## Python background acquisition

Before enabling the worker, apply `scripts/migrations/20261111214239_background_acquisition.sql` to an existing database; new installations include it in `scripts/schema.sql`. Configure a separate server-only `FUTMONDO_WORKER_KEY` (64 random hex characters) in Dokploy, retain existing database variables, and deploy the Docker image. Do not place this key in Git, Docker build arguments or browser settings, and do not reuse `FUTMONDO_REMEMBER_KEY`. Generate it privately with `openssl rand -hex 32`.

`FUTMONDO_WORKER_ENABLED` defaults to `true`; missing key/configuration or `false` leaves acquisition idle. Browsing still reads saved database observations and reports unavailable sync; it never falls back to collection inside Shiny. Optional capacity settings are `FUTMONDO_WORKER_LANES=2`, `FUTMONDO_WORKER_CONNECTIONS=2` and `FUTMONDO_WORKER_ACCOUNT_RPS=2`. Start with one lane if VM memory is constrained, then measure before increasing concurrency. Python and its pinned dependencies are installed from `worker/requirements.txt`; the image includes Python/venv and timezone data. No new R dependency is introduced.

The sign-in dialog explains that signing in connects background sync. Collection continues at its normal cadence around the clock, including after logout. Choose included leagues under Home → Account settings → Background sync. **Disconnect account and stop sync** revokes factual access and signs out. Tokens are encrypted separately from browser remembered login; no password is saved. Page activity reads saved data. The floating Refresh button queues worker checks for the page being viewed. Confirmed trades queue a separate factual check for the affected team and player. The app updates from the worker’s published database snapshots. Individually authorized scheduled clause purchases retain their separate consent and revocation controls.

All accounts display stored observations immediately when available; connection acknowledgement runs independently. Explicit manual-action preflights and readback remain live, including the separately enabled login coach check. See [worker behavior, failure recovery, limits and rollout](docs/python_worker.md). Container startup does not apply migrations or enroll users; successful interactive login connects the account. Active finance context/progress improvements require `scripts/migrations/20261112035000_resolved_finance_jobs.sql` followed by `scripts/migrations/20261112035500_finance_progress_publication.sql` before the corresponding app image; source history is preserved. Dokploy auto-deploys pushes to the application branch, per the owner. See [finance worker progress](docs/finance_worker_progress.md).

Database-first login requires `scripts/migrations/20261116183421_database_first_sync.sql` before deploying the matching app and worker. Production database version: `20261116213815_database_first_sync`. It adds server-only bootstrap/connection RPCs, preserves job checkpoints during credential rotation, removes quiet-hour throttling for enabled accounts, and consolidates guarded worker reads. Fresh databases include it in `scripts/schema.sql`. No new environment variables, packages, worker processes or concurrency limits are introduced. See [the data route, lifecycle and verification limits](docs/database_first_sync.md).

League refresh requires `scripts/migrations/20261122120000_worker_league_refresh.sql` before the matching app/worker image. Production recorded it as `20261123045201_worker_league_refresh`. Fresh databases include it in `scripts/schema.sql`. It reuses the existing queue, worker limits and snapshot store. See [league refresh behavior](docs/database_first_sync.md#explicit-league-refresh).

Focused offline checks: `Rscript test/test_worker_contract.R`, `Rscript test/test_worker_provider.R`, `node test/test_worker_schema.cjs`, then `python -m unittest discover -s test -p test_worker.py -v` from the application directory with the pinned Python requirements installed. The R contract check generates synthetic cross-language fixtures in `/tmp`; tests never use real accounts or transactions.

Worker discovery queue repair: apply
`scripts/migrations/20261113043655_worker_discovery_batches.sql` before deploying
the corresponding worker image. The server-only batch RPC replaces thousands of
sequential discovery queue calls, preserves existing queue context/consent guards,
and reuses unchanged durable jobs without rewriting them. It was applied to the
configured production database as `20261113043948_worker_discovery_batches`.
No new package or environment variable is required; see
[worker discovery behavior](docs/python_worker.md#bounded-durable-discovery-writes-2026-11-13).

For the worker freshness/history-write repair, apply
`scripts/migrations/20261113053241_worker_display_priority.sql` followed by
`scripts/migrations/20261113054538_worker_points_cadence_guard.sql` before the
matching image. Both are applied to the configured production database. No new
package or environment variable is required. See
[worker freshness and durable acknowledgement reuse](docs/worker_freshness_recovery.md)
for foreground lane behavior, five-minute recent-point cadence, mixed-version
rollout safety, partial finance results and validation limits.

The follow-up `scripts/migrations/20261113055439_worker_core_read_lane.sql`
keeps due short core reads eligible for the reserved lane without a live browser,
while long finance/bulk work remains excluded. Applied in production as
`20261113055513_worker_core_read_lane`; no new collection scope or runtime setting.

Also apply `scripts/migrations/20261113060230_worker_core_prefetch.sql` before the
source-timestamp/prefetch image. It schedules short core reads before their true
expiry while preserving quiet hours, manual refresh and source deadlines; no
new package or environment setting is required.

Apply `scripts/migrations/20261113063652_worker_clause_scope_guards.sql` before
redeploying the clause-freshness worker image. It enforces the existing one-minute
ownership deadline and avoids duplicate unresolved roster/history acquisitions.
Production migration: `20261113064338_worker_clause_scope_guards`. Redeploy both
R app and Python worker to activate the clause cache age guard. No dependency or
environment-variable changes. See `docs/worker_freshness_recovery.md` for isolation,
source-time and performance details.

Current clause policy supersedes the preceding one-minute rule: apply
`scripts/migrations/20261113065753_worker_clause_cadence.sql`, then redeploy the R
app and Python worker. Background clause acquisition uses five minutes regardless
of GUI navigation; source times remain original and transaction preflights keep
their existing validity. Production migration is `20261113070822_worker_clause_cadence`.
The app also contains a safe missing-column diagnostic for the still-unresolved
history completion-marker REST failure. No new dependencies or settings.

For history-marker and unresolved-worker recovery, apply
`scripts/migrations/20261113115929_worker_resolved_handoff.sql`, then deploy the
new app/worker container together. Production SQL version:
`20261113121612_worker_resolved_handoff`. The migration adds bounded canonical
resource redirects and preserves independent five-minute clause scheduling;
the container fixes implicit R `_row` fields in database writes and retries
failed history saves without reacquiring their retained source payloads.
No new settings or dependencies. See `docs/worker_resolved_recovery.md` for the
contracts, measured checks and remaining production acceptance work.

Dokploy is configured to auto-deploy after a push (owner confirmation2026-11-13).
The follow-up `20261113142221_worker_clause_fairness.sql` prevents ordinary core
reads starving overdue clause jobs; production version is20261113142423. Cold
transfer panels now distinguish last-observed stored schedules from current
roster verification, retaining stale warnings and rejecting capacity use of
historical observations. Details: `docs/worker_resolved_recovery.md`.

Current database-only browsing requires `20261114043816_worker_database_read_boundary.sql` followed by `20261114043932_worker_autonomous_cadence.sql` before the new image. Enrollment seeds discovery in the database; the GUI reads stored snapshots, including on Refresh. The worker discovers dependencies and materializes history/clause views independently. The existing two bounded slots share query families fairly; completion schedules the full interval rather than retrying to chase an expired timestamp. Source validity and manual-action checks stay strict. No environment variables or dependencies change. See [database-only browsing and autonomous collection](docs/worker_database_boundary.md).

Saved clause transfers are displayed with their original roster/transaction observation times; short freshness expiry alone is not an acquisition error. The balance box explains `(cached)` and shows balance/offer observation times. Existing worker databases require `scripts/migrations/20261114144534_worker_shorter_cadence.sql` so a worker-selected shorter player-summary interval updates its next due time; the configured production database received it as `20261114144934_worker_shorter_cadence`. No new secret, environment variable or package is required.


## Scheduled clause purchases

Apply `scripts/migrations/20261115075411_scheduled_clause_purchases.sql` after the existing worker migrations, then deploy the updated app/worker image. Fresh databases include it in `scripts/schema.sql`. No migration runs on application startup.

Set `FUTMONDO_CLAUSE_SCHEDULING_ENABLED=true` in Dokploy to expose scheduling and start the elected purchase scheduler; default is `false`. It requires the existing server-only database settings, `FUTMONDO_WORKER_KEY`, `FUTMONDO_WORKER_ENABLED=true`, and the Docker-supervised Python service. Individual users authorize only their selected purchases; factual Background sync enrollment is not required. Normal logout does not cancel a schedule. The balance disclosure supports cancelling pending schedules and revoking purchase access.

Production scheduling was confirmed active on 2026-11-22 Pacific. The retired locked-clause diagnostic captured `api.error.not_found`. A scheduled attempt ends on that response because the code does not identify a timing rejection. The retry allowlist remains empty. Ambiguous responses follow the existing reconciliation path. The obsolete `FUTMONDO_CLAUSE_DIAGNOSTIC_ACCOUNT` setting can be removed from Dokploy.

The scheduler uses existing Python/R dependencies. It performs at most one global idle claim per second per elected worker (about 86,400 lightweight RPCs/day), without polling distant players. It starts at most one additional headless R helper lazily near due work and closes it after 30 idle seconds. Existing source concurrency and account pacing remain shared with factual acquisition. Verify Contabo memory headroom, network latency, source-rate limits and opening-time lag before enabling production. Missed execution windows expire; timing and purchase success are not guaranteed.

See [scheduling, security and state contracts](docs/scheduled_clauses.md). Synthetic checks: `Rscript test/test_scheduled_clauses.R`, `node test/test_scheduled_clause_schema.cjs`, and `PYTHONPATH=. <worker-venv>/bin/python test/test_scheduled_clauses.py`. No new dependency or manifest regeneration is required.

Player-card availability shares current team checks across cards and restores successful observations from the existing private evidence store. No new environment variable, dependency or migration is required; the existing server database access must include `rival_finance_evidence` and its latest-observation view. See [the availability contract](docs/player_availability.md) for expiry, persistence and verification. For the isolated card browser check, start `Rscript test/test_worker_card_availability_browser_app.R`, then run `node test/test_worker_card_availability_browser.cjs`.

Worker collection cadence: `FUTMONDO_WORKER_BASE_INTERVAL_MINUTES` defaults to `30`
when unset or empty. Set a positive whole number of minutes (maximum 35791394,
the integer-seconds storage limit); invalid values stop worker startup. Set this
on the Python worker container and restart it. The elected worker reconciles the
durable schedule; R does not need the variable. Routine intervals use the greater
of the resource cadence and this base. Login refreshes current resources, coalesced
per account for five minutes. Historical/profile schedules remain slower. This
setting does not change purchase timing or live transaction preflights.

Apply `scripts/migrations/20261118150000_worker_bounded_cleanup.sql` for bounded
worker storage cleanup. The elected worker runs a separate cleanup task every
minute: at most 500 obsolete chunks and 500 obsolete checkpoints per call.
Unreferenced chunks/uploads have a one-hour grace period; current snapshots and
current-run checkpoints are protected. `worker_cleanup_status` records durable
success timestamps and deletion counts. Stale cleanup progress and
`worker_cleanup code=cleanup_failed` require investigation. Cleanup removes rows;
physical disk reclamation may require separately scheduled database maintenance.

Membership-history normalization requires
`scripts/migrations/20261118190000_normalize_membership_history.sql` before the
updated R adapter. It preserves the read view and worker write RPCs while storing
repeated states once. The migration verifies every reconstructed observation
before releasing old storage. See `docs/membership_storage.md`; no new environment
variables or dependencies are needed.

Price, match and finance normalization must finish before deploying the updated
R adapters. Large existing databases should use the resumable preparation,
discovery, copy and cutover scripts in `scripts/history_batches/`, following
`docs/history_batch_migration.md`. Fresh empty installations use the equivalent
schema in `scripts/schema.sql`; do not apply both paths to the same domain.
Both retain existing read views and worker RPCs, verify first/last confirmations
of every unchanged period, and route direct/deferred writes through server-only
normalized-history RPCs. See `docs/normalized_fact_histories.md` for the data
contract. No dependencies or environment variables are added.

Worker startup now logs `worker_config base_interval_minutes=… interval_source=…`
and acknowledged leadership changes as `worker_schedule`. Set
`FUTMONDO_WORKER_BASE_INTERVAL_MINUTES=45` in the container runtime environment
for a 45-minute base; the separate Python worker does not read R's `.Renviron`.
Failure-only `worker_database` and `worker_source` diagnostics expose bounded
protocol codes, never credentials or private response bodies. Database diagnostic
repeats are suppressed for 60 seconds. See [worker diagnostics](docs/worker_error_diagnostics.md)
for interpretation and production verification limits. No extra configuration is
needed to enable these logs.

Worker egress optimization requires migrations
`20261119000714_worker_maintenance_scoped_interval_update.sql` and
`20261119001151_worker_conditional_payload_reads.sql` before the new image (both
applied to production). Checkpoint writes return small acknowledgements and Python
reuses unchanged DB snapshot chunks in a bounded cache, checking current database
metadata on every read. Empty/settled scheduled-purchase UI lists poll once per
minute; active reservations and explicit actions retain fast/live checks.
`worker_traffic` log summaries report per-endpoint calls, decoded response bytes
and HTTPX wire-body bytes each maintenance cycle, without additional requests.
No new environment variables or dependencies are required. See
[endpoint and egress review](docs/worker_egress_review.md) for measured traffic,
quota-verification limits and the fixed 45-minute startup failure.

Futmondo rejection logs now include supported exact `api.*` machine codes,
pseudonymous `team_ref`/`request_ref`, parent `job_ref`/`run_ref`, and per-process
failure counts/gaps. Match references to distinguish repeated requests from different
teams or parent jobs. No credentials, raw IDs or private response bodies are logged;
references use the existing worker server key and change if it rotates. No new
environment variable is required. See [rejection diagnostics](docs/futmondo_rejection_diagnostics.md).

Full financial-evidence reads in Python now fetch current metadata and reuse
immutable normalized payloads by account/state ID. Apply
`20261119004554_finance_evidence_version_metadata.sql` before the image (already
applied to production). The cache is capped at 16 MiB/4,096 payloads; DB metadata is
checked on every read, and restart/eviction reloads persisted data. No new env
variables or dependencies. Telemetry names `rival_finance_evidence_versions` and
`finance_history_states` distinguish metadata from payload traffic. See
[financial evidence egress](docs/finance_evidence_egress.md) for supported reads,
verification and quota limits.


Admin worker monitoring requires `scripts/migrations/20261119025754_admin_worker_monitor.sql`
before deploying the updated app/worker image. Admin → Worker activity groups
latest reported requests by route, with My account / Other accounts counts and
separate shared-process totals. Only the configured administrator can read this
server-only view. No environment variable or dependency is added. Telemetry uses
existing worker guard calls; the visible Admin page reads metadata every 15 seconds.
See [monitor contracts and limits](docs/admin_worker_monitor.md).


Completed market bid reconciliation requires `scripts/migrations/20261122130000_reconcile_completed_market_bids.sql` before the matching app release. Production recorded it as `20261123050735_reconcile_completed_market_bids`. Fresh databases include it in `scripts/schema.sql`. See [completed market bids](docs/scheduled_clauses.md#completed-market-bids).

Player-card market and owner offers send one asynchronous request to Futmondo. Install `scripts/migrations/20261123064300_manual_offer_dispatch.sql` before deploying this version with `FUTMONDO_CLAUSE_SCHEDULING_ENABLED=true`. Fresh databases include the dispatch function in `scripts/schema.sql`. See [manual offer dispatch](docs/scheduled_clauses.md#manual-offer-dispatch).

Active manual offer reconciliation requires `scripts/migrations/20261123071652_reconcile_active_manual_offers.sql` before the matching app release. Production recorded it as `20261123072054_reconcile_active_manual_offers`. Fresh databases include it in `scripts/schema.sql`. See [active manual offers](docs/scheduled_clauses.md#active-manual-offers).

### Scheduled lineups for incoming signings

For existing databases, apply `scripts/migrations/20261126135250_split_round_job_cadence.sql` to let the worker slow round-specific reads during a long break between confirmed fixture groups. Fresh databases include the routine in `scripts/schema.sql`. [Worker scheduling](docs/worker_cadence.md#split-matchdays)

Install `scripts/migrations/20261123120000_scheduled_lineups.sql` and `scripts/migrations/20261123170000_replace_lineup_schedules.sql` before enabling `FUTMONDO_LINEUP_SCHEDULING_ENABLED=true` in Dokploy. Fresh databases include the schema. The flag defaults to `false` and enables approval and automatic submission of the optimized round-start lineup. The Lineup preview is available independently, with incoming players included by default. It uses the existing confidential database settings, `FUTMONDO_WORKER_KEY`, and Docker-supervised worker. After review and approval, the scheduled submission can run after logout. [Lineup scheduling and verification](docs/lineup_module.md#staged-lineups-for-incoming-signings--2026-11-23).

## Club starting XI checks

Set `STRIKER_API_KEY` as a server-side Dokploy runtime secret and redeploy the app and worker with it. The lineup checker supports La Liga, the English Premier League and Italian Serie A with the same server key. Sportmonks' permanent free plan excludes La Liga and its token is unrelated. The Python service uses the existing HTTP dependency and sends the key only to StrikerAPI. Apply `scripts/migrations/20261127044336_club_lineup_cadence.sql` followed by `scripts/migrations/20261127045106_manual_club_lineup_checks.sql` on existing installations. Then apply `scripts/migrations/20261127050858_club_lineup_fixture_limits.sql` for fixture limits and shared credit accounting, followed by `scripts/migrations/20261127051417_verified_club_lineup_leagues.sql` for competition-specific requests. Apply `scripts/migrations/20261127054006_shared_club_lineup_responses.sql` before deploying the shared response reader. The checker stays parked until a user requests a specific fixture. New databases include it in `scripts/schema.sql`. [StrikerAPI La Liga coverage](https://strikerapi.com/la-liga) · [Sportmonks FAQ](https://www.sportmonks.com/faq/)

The free allowance is 500 credits per month. A published team sheet costs five credits. An unpublished sheet costs zero. A separate club squad or fixture-date lookup costs two. Keep the free account's wallet empty for free-only operation. The worker reports insufficient credits when the allowance runs out. After a manual tap, the shared database can serve the day’s fixture list, confirmed XI and club squads across users and worker restarts. A different game in the same league on the same UTC day reuses the complete fixture list. On the owned current-round pitch in Lineup or Classification, tap the fixture’s clipboard icon to check its club XI within 90 minutes of kickoff. The locked timer counts down to the next available check. On a fantasy starter or substitute, **✓** means the club named that player in its starting XI. Tap the player’s badge for the saved status, fixture and available check timing. Each account can check a fixture twice. A second check requires an unresolved result, at least 15 minutes since the first check and at most 30 minutes until kickoff. The worker caps all accounts together at 500 credits in any rolling 31 days. Calls using the key outside the app are tracked separately by the provider. Opening the pitch, refreshing and waiting for kickoff perform no provider reads. [StrikerAPI pricing](https://strikerapi.com/pricing) · [Lineup module](docs/lineup_module.md#announced-club-starting-elevens)

The Rivals page’s Refresh button also requests the existing league accounting job. On existing installations apply `scripts/migrations/20261127192443_rival_standings_refresh.sql` before deploying the app image. The standing worker concurrency and server-only database credentials cover this operation. [Rivals refresh behavior](docs/rivals_module.md#refreshing-the-rivals-standings-2026-11-27)

Existing installations need `scripts/migrations/20261129082124_league_transfers_page.sql` to remember the League transfers page and refresh its saved history and team directory.

Page-aware Refresh requires `scripts/migrations/20261127231747_worker_page_refresh.sql` on existing installations before deploying the matching application and worker. Fresh databases include the RPC in `scripts/schema.sql`. It uses the existing worker configuration. [Page mapping and timing](docs/database_first_sync.md#refreshing-the-current-page)

Existing installations must apply `scripts/migrations/20261128162739_interactive_match_details.sql` for on-demand fixture scores and player points. Fresh installations include the table in `scripts/schema.sql`. The server uses its existing database configuration and the signed-in session’s Futmondo access. [Match checks](docs/lineup_module.md#checking-an-individual-match--2026-11-28)

Pick of the Round requires the [league picks migration](scripts/migrations/20261129055424_league_round_picks.sql), the [distinct positions migration](scripts/migrations/20261129064643_pick_distinct_positions.sql) and the [round position mode migration](scripts/migrations/20261129154330_pick_round_position_mode.sql) on existing installations before releasing the matching app. Fresh databases include it in `scripts/schema.sql`. It uses the existing server-side database configuration and factual worker. [Game rules and storage](docs/pick_of_the_round.md)

Existing installations must apply the [Squad Duels migration](scripts/migrations/20261129161112_squad_duels.sql) before updating the Shiny app and factual worker. Fresh installations use `scripts/schema.sql`. The game uses the existing server-side database credentials and supervised factual service. Enable it per league in **Games**. [Squad Duels rules and storage](docs/squad_duels.md)

## Dokploy rehearsal REST service

The isolated Compose stack in [deploy/rehearsal](deploy/rehearsal/compose.yaml) uses PostgREST 16.7 and Caddy 2.11.9. Set `REHEARSAL_PGHOST` and `REHEARSAL_NETWORK` to the internal database hostname and its attachable Docker network. Set `REHEARSAL_AUTH_PASSWORD` to the rehearsal SQL authenticator password, `REHEARSAL_JWT_SECRET` to the separate signing secret, and `REHEARSAL_POSTGRES_CERT` to the public PEM for verified TLS. The optional verification profile takes the existing local LigaRadar image name in `REHEARSAL_APP_IMAGE` and the signed client token in `REHEARSAL_SERVICE_JWT`. See [the deployment runbook](docs/docker_deployment.md#rehearsal-postgrest).

### Production REST gateway

The deployed Shiny server and Python worker use the private PostgREST service in Dokploy. The existing `supabase_project_url` and `supabase_secret_key` setting names carry the production gateway base URL and signed service-role JWT. The hostname resolves on the application's Docker network. External SQL administration uses the Contabo PostgreSQL connection and its trusted public certificate.

The [production Compose configuration](deploy/production/compose.yaml) uses `PRODUCTION_AUTH_PASSWORD` for the limited SQL login, `PRODUCTION_JWT_SECRET` for signing and `PRODUCTION_POSTGRES_CERT` for the public PEM. The hosted raw Compose definition embeds that public certificate. Keep the signing secret and database password in the gateway's environment. Give application clients only the signed service token. See [the production cutover record](docs/database_migration.md#production-on-contabo--2026-12-08).
