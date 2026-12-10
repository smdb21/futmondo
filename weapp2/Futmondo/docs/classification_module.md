# Classification and matchday results

The range tab is named **General** and shows “Change slider to see partial classifications.” above the slider (2026-11-09).

Classification opens with **Latest round** selected by default, and follows the latest confirmed round as scores load. This changes only the initial filter and adds no source requests or persistence.

`classification_UI(id)` displays the round-range slider, standings, rank progression, published dream-team players and configured league rewards.

The signed-in team's row keeps a subtle, theme-aware background in round and partial standings, matched by team ID after sorting. It shares the [rival finance table's highlight](rivals_module.md), without additional data requests.

The round view initially selects the latest played or playing round and follows new rounds while that latest selection remains active. Choosing an older round keeps that selection. The partial view retains its own range when switching tabs. Full-range partial standings use official cumulative points; shorter windows require complete selected-round history. These controls reuse the loaded catalog and team histories without additional source requests. Offline regression: `Rscript test/test_classification_presets.R`.

`classification_Server(id, is_module_active, login_token, championship_id, user_team_id, user_teams_RV, refresh_trigger = NULL)` combines cached per-team history with native bulk round standings. The lineup marker can already name the next round: numbered calendar identities and playing status guide at most two ranking candidates, and explicitly not-started rankings are excluded. A failed known playing round stays unavailable rather than falling back to an older completed round. Equal range endpoints select one round; a global refresh updates the data. Latest follows asynchronous score arrival until the user changes a filter. General uses official cumulative team points; custom windows require every expected round and never present a partial sum as a complete total.

For a single unfinished round, the **Points (left)** cell combines the numeric score and players remaining, for example `72 (3)`, with no separate Players left column. Points retain numeric sorting. An unknown count is shown as `72 (?)` with an accessible explanation; it is never replaced by zero. It uses the native round ranking's `live` field directly, matching the official client's ranking card (`c5T` → row `.f` → `ajQ.bcD`); it does not subtract `starting`, add `bench`, or infer remaining players from a zero score. Nonnegative integer counts, including zero, are retained; missing or invalid counts remain Unavailable. Completed rounds and the partial-classifications tab show plain Points without a remaining count. Team IDs preserve the association after standings reorder or a directory team is absent from the ranking.

The compact database snapshot now retains `ranking[].live` alongside ID/name/points. Reopening fresh persisted data, including database-shaped JSON, restores the count without another HTTP request or write. Older snapshots without the field remain unknown until the existing 60-second refresh. Performance impact is one scalar parse per ranking row and one selected-round ID match, with no added requests, database operations, timers or cache layers. Focused live, navigation, cold-loading and deployment checks passed; browser/full-suite and authenticated production checks were deliberately not run for this localized column change. Primary implemented and reviewed; Luna investigated the official field mapping.

Live points are labeled provisional and do not generate settled bonuses. Compact display snapshots use a 60-second source deadline and the existing scoped persistence queue, with no new financial eligibility. See [live classification data service](data_service.md#live-classification-round-scores). Offline regression: `Rscript test/test_classification_live.R`.

Dream-team requests use the selected round's immutable API ID, and MVP flags come from its published response. Reward configuration comes from `normalize_league_rules()`; no fixed reward amounts or calculated totals are presented as recorded earnings. Reconstructed totals are explicitly labelled separately in the standings.

### Dream team display (2026-11-23)

`classification_dreamteam_rows()` reads the existing round-scoped worker snapshot. The official client posts to `/1/userteam/dreamteam` with the fantasy `championshipId`, `type: "dreamteam"` and the immutable `round` ID in the authenticated envelope. The public client’s `Jm` → `aZX` → `qt` path reads the answer’s `mvp` and the players’ `id`, `name`, `role`, `points`, `team` and `logo`. The numeric `position` field is a formation slot. The app uses `role` for the position badge and the round’s `logo` for the club crest. Existing local captures contained a rejected response for this endpoint, so the successful shape was exercised with a synthetic snapshot through the worker codec. [Official public bundle](https://app.futmondo.com/main.dart.js), inspected 2026-11-23, SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`.

`classification_dreamteam_table()` displays highest points first, with ties retaining source order and unavailable scores at the bottom. Zero and negative scores keep their numeric values. The published MVP ID controls the highlighted row and badge. Crests use the round record so historical views reflect the club reported with the award. A record without a usable logo displays without an image. The existing durable Dream team snapshot supplies all display fields, and browsing adds no catalog or source read.

See [UI reliability contracts](ui_reliability.md) for normalization parameters, input/output shapes, examples and focused tests. Run `Rscript --vanilla test/test_ui_reliability.R` for offline verification.

## Selected-round bonus totals (2026-11-03)

The standings contain four numeric euro columns: Points bonus, MVP bonus, Best XI bonus and Position bonus. The inclusive round slider applies to every total; matching endpoints select one round. Position bonuses retain each actual round’s position allocation, not the rank within the selected window. Columns remain sortable and the Reactable scrolls horizontally on narrow screens.

`classification_bonus_table(standings, history, finances, window = NULL, single = "all")` appends `points_bonus`, `mvp_bonus`, `best_xi_bonus` and `position_bonus`. It consumes `cash_ledgers[[team_id]]` from the existing account/league-scoped `shared_rival_finance_source`, with its shared MVP source, and performs no I/O. All published rounds in the selection must have finite coverage-aware amounts for a total to display. Missing history, incomplete ownership, unscoped payments and unknown amounts remain unavailable. Current cumulative fallback standings do not claim filtered bonus amounts.

Each cash ledger now carries a `round_bonus_totals` data-frame attribute: `round_id`, `round_number`, `bonus_type` (`points`, `mvp`, `dreamteam`, `ranking`) and numeric `amount`. Amounts sum only included ledger entries, preserving recorded-payment replacement and signed values. Confirmed zero calculations survive as metadata when zero-valued reconstructed cash rows are removed. Verified award ownership establishes zero for non-recipients; an unknown owner cannot. Award coverage requires complete shared coverage or the full eleven unique published players, with the existing eligibility/rule checks. Missing evidence for one selected round prevents presenting a partial sum as a total. No ledger amounts, running balances, payment dates or persistence schemas are changed.

Opening Classification can initiate the same bounded asynchronous acquisition already used by Rivals. Navigation reuses shared session state; changing rounds only projects stored totals, with no extra requests, timers, cache invalidations or persistence. Regression: `Rscript test/test_classification_bonuses.R`.

Configured rewards load independently from the selected dream team and finance ledger. The application supplies the same reactive `league_settings_source` used by Admin's League settings page: the selected league configuration combined with the primary team configuration, with the latter taking precedence. This adds no settings requests and preserves explicit zero values and stale-data labels. Standalone callers without this optional source use the account/league/team-scoped `get_user_team_info` cache. Neither path requires the full financial snapshot's acquisition-capacity, bid, roster or lineup reads. Round selection does not reread settings. Standings and their status share one in-memory bonus projection; missing-score and missing-bonus messages appear only when the selected totals have gaps, with a separate loading message while finance acquisition is pending. Accounting and coverage rules are unchanged. Delayed-read regression: `Rscript test/test_classification_loading.R`.

## Independent cold reads (2026-11-06)

Classification captures pending/failing bound reads with `classification_read_state(read)` and keeps catalog, directory, history, finance and settings state separate. Catalog and native bulk ranking can initialize the available round controls and show the source's team names/scores before the directory or team histories finish. Pending history and finance never erase live points; incomplete custom windows and bonus totals remain unknown. A numbered explicit playing calendar row also identifies the ranking request when an older compact catalog lacks its lineup marker. General requires the official directory's cumulative `points` column and never substitutes live-only points when that source is pending, failed or missing the column.

Loading and failure text is returned as visible UI content, including settings and selected dream-team reads. A failed catalog retains its failure instead of becoming an empty successful catalog or being concealed by a pending unrelated read. Ordinary reactive dependencies remain subscribed before the bound-read validation condition is captured, so successful publications replace the loading state automatically.

The source contracts, ranking parser, 60-second snapshot deadlines, database-backed reuse, financial eligibility and bonus calculations are unchanged. No source request, timer or persistence event is added by filters or state projection. The regression `Rscript test/test_classification_cold.R` exercises actual read binding, asynchronous replay, native catalog normalization, pending/failing independent sources, legacy catalog/directory shapes and a persisted JSON ranking. Its reusable synthetic transport is `test/fixtures/classification_cold_source.R`; it never uses a real account or database.


## Historical team formations

Select a round button, then click a team's row or its keyboard-accessible team-name button. Own and rival teams use the same historical round request. The partial-classifications tab shows only range controls and standings, with no lineup action even for a one-round range. Changing the selected round, account or league closes the old lineup; delayed clicks from an earlier context are rejected. Sorting and paging retain the team's original ID.

First-click stability: background score and catalog publications can invalidate the lineup-context reactive even when its account, league and official round identity remain identical. The close observer now compares that identity with the opened lineup before dismissing it. Same-round publications and independent standings source errors preserve the open lineup; a genuine round, league or account change still closes it. `test/test_classification_lineup_context.R` reproduced the old dismissal on the first history update and now passes seven focused cases. The existing lineup browser regression passed at 390×640, 360×640, 568×320 and 1440×1000. The complete application suite was not repeated for this local guard change. This adds one identity comparison, avoids redundant close/reopen work, and changes no source requests, persistence or freshness rules. Standings source failures remain visible and need their own failed-response/log evidence for diagnosis. Primary implemented and reviewed; no delegation.

The modal shows a football pitch with the selected round's formation, eleven field places, and four numbered substitute places. Missing positions remain visibly empty. Player names, images, crests and points come from the historical response. Unknown scores display a dash, while source zero and negative scores remain numeric. An incoming player has a green up arrow; the replaced player remains on the bench with a red down arrow. No second swap or guess based on current player roles is applied. Player names have a position-colored underline using the existing badge palette: goalkeeper green, defender orange, midfielder blue, forward red. There is no visible position abbreviation; the full position appears in the name tooltip. The color uses the assigned pitch row for starters and the historical `role` for substitutes. Substitution arrows retain their green/red colors without overriding the position underline. Bench order and secondary roles never determine substitution coverage: only a substitute’s main position counts. These underlines reuse the existing persisted historical response without extra API or database reads.

Custom leagues (`pointSystem="custom"`) use the reported numeric `customPoints`, independently of `rated`. Raw `points` and another scoring mode's detailed total are not fallbacks when a custom score is missing. Other leagues use rated players' reported `points`, or unrated players' `detailedPoints.po` entry whose `mode` matches the response's `pointSystem` and whose `r` matches the player's historical `role`. The public client's default scoring mode is `press`. The original parser discarded the detailed scoring inputs. Both pitch and bench retain the required inputs and show provisional scores with `*` and an explanatory legend. An explicit `zeroPointsReason` establishes zero. Missing or ambiguous score entries stay unavailable, and a rated player without a reported score does not become zero. Unrated reported scores and scores from a running/playing round remain labeled provisional; this display does not establish financial settlement.

The formation is read independently for each team and historical round. All twelve formations shown in the supplied official-app selector are covered by known-answer pitch-row checks: 4-4-2, 4-3-3, 4-5-1, 3-4-3, 3-5-2, 5-4-1, 5-3-2, 3-6-1, 4-2-4, 3-3-4, 4-6-0 and 5-2-3. In 4-6-0, the absent forward row is omitted; six midfield places, four defenders and the goalkeeper retain all eleven official slots. Empty positions and the ordered four-place bench remain intact for every formation. This adds regression coverage only: source requests, persistence, renderer work and memory use are unchanged.

The contract was checked against the official public web client's `RoundLineUp._lineUp`, field renderer and `Helpers.Resources` implementations at [app.futmondo.com](https://app.futmondo.com/). `/1/userteam/roundlineup` takes `championshipId`, `userteamId` and the opaque `round` ID. `strategy` is the historical defense–midfield–forward formation. `players[].position` is a zero-based pitch index, ordered forwards, midfield, defense, goalkeeper; `bench.players[].position` is zero-based bench order. The API returns the effective lineup; `changed=true` marks incoming field players and outgoing bench players. The official player parser reads flat `teamId`, `team` (club name) and `logo` (crest filename) fields, rather than a nested `team.logo`. The renderer preserves those fields and uses the official `/futmondo/img/teams/64/` asset root; nested display records remain compatible. This evidence establishes field semantics; authenticated hosted retrieval is a separate validation step.

`round_lineup_runtime.R` reads a single bounded scoped snapshot from `rival_finance_evidence_latest` before requesting the source. It stores only successful validated display fields in the existing backend evidence table through the acknowledged asynchronous persistence queue, with account/league/team/season/scoring/round identity, source observation time, five-minute freshness, and completeness metadata. Its `rival-cache:round-lineup-v3:` namespace is excluded from financial evidence acquisition. Version 3 replaces older snapshots that discarded flat club fields on the next selection, reacquiring the authoritative response once before durable reuse. Version 2 had recovered provisional score inputs but still dropped crest data. Only `mode`, `r` and `p` are retained from each detailed score entry. Secrets are never part of the payload. The raw historical response is also retained alongside existing rival ownership evidence so its formation metadata is no longer discarded. Expired data is refreshed, with a truthful saved-data message on a source failure. Malformed positions or formations fail acquisition rather than becoming an invented lineup.

Crest regression checks use the official flat field shape for starters and substitutes, retain nested/absolute-URL compatibility, and verify acquisition, JSON persistence, memory-cleared reuse and version-2 replacement. The progressive-loading checks retain saved previews and truthful errors. Mobile/desktop browser checks decode the crest images beside names, including six-player rows. Public Barcelona, Real Madrid and Espanyol assets returned PNGs at both 48px and 64px roots; a phone preview also decoded a real Barcelona PNG. Performance impact is three retained scalar fields per player and one normal refresh for each obsolete snapshot, with no club-directory requests or new per-player data acquisition. Luna investigated the source mapping; the primary agent implemented and reviewed. Authenticated hosted testing and the broader suite were deliberately not run.

Performance review: there is no lineup acquisition until a team is selected. A cold selection uses one bounded database read and, on a cache miss, one historical lineup request plus one deferred snapshot write. No per-player API requests, schema changes, timers, or full-roster reads are added. A valid memory hit adds no reads; after memory is cleared, a valid database snapshot avoids another API request. The renderer is bounded at fifteen places. An offline 100-iteration full fifteen-place HTML rendering benchmark averaged 20.84 ms per render. Source corrections can take up to five minutes to appear; hosted network latency and image availability are unmeasured.

Loading behavior: selecting a team gives the existing database/source read interactive priority. A validated expired database snapshot is displayed immediately as saved/stale while its source refresh continues; the original source timestamp and five-minute deadline are preserved. The refreshed result replaces it and is persisted once. Missing or invalid saved evidence still waits for a genuine source response. This adds no database query, source request, polling timer or persistence write. The shared scheduler reserves one of its existing four connections for interactive work by limiting normal background requests to three. See [progressive loading](progressive_loading.md) for the measured delayed-source comparison and request-budget limits.

Focused regression: `Rscript test/test_classification_lineup.R` covers official slot indices, six midfielders, empty positions, ordered bench places, substitutions, zero/negative/unknown points, explicit empty lineups, malformed positions, scope rejection, expiry, database-shaped JSON reuse after memory clears, real asynchronous replay, and persistence without credentials. Classification navigation, independent loading, cold and live standings checks cover both round buttons and partial-range controls.

Provisional-score verification: all 11 focused regression groups passed, including scoring-mode/role selection, rated precedence, unavailable entries, source zero/negative values, field filtering and database JSON reuse without another source request. Independent known-answer execution of the published official renderer agreed on score selection and precedence. Browser checks passed at 390×640, 360×640, 568×320 and 1440×1000, displaying `7*` on own/rival pitches and `-4*` on the bench. The source-expiry check, offline lifecycle (13 checks plus eight tabs) and deployment contract (three checks) passed. Full fifteen-player provisional HTML rendering averaged 24.04 ms across 100 local iterations. Request counts and the five-minute source deadline are unchanged; the version change causes one fresh retrieval per previously cached selected lineup. No live authenticated account or production database write was used, and hosted rollout remains unverified. Primary agent implemented and reviewed; no delegation.

Browser regression: start `Rscript test/test_classification_lineup_browser.R`, then run `node test/test_classification_lineup_browser.cjs`. The isolated fixture checks actual own/rival row selection, keyboard activation, sorting, round guards, formation changes, and phone/desktop layouts without a real account.

Custom-score verification: thirteen focused regression groups passed, including positive/zero/negative/missing custom scores, live and past rounds, substitutes, scoring-mode isolation, and reuse of an existing saved custom snapshot after memory clears with no source request or rewrite. Chromium passed all four existing phone/desktop sizes with custom scores in live own/rival lineups, past lineups and the bench. Deployment and whitespace checks passed. Primary implemented and reviewed; Luna investigated the current public client's independent score fields. The complete application suite was deliberately not repeated for this local field-selection change; hosted rollout remains unverified. Performance review: one scalar selection per player, the same fifteen-slot bound, no new requests, database work, timers, dependencies, schema changes or cache invalidation. Version-2 snapshots already retain the required field.

`Rscript test/test_classification_lineup_expiry.R` verifies that recent database hydration does not extend the original source deadline, and that the bound read refreshes once at that deadline while retaining labeled stale data.

Round-navigation performance: buttons are rendered from the already loaded played/playing catalog, with future rounds excluded. Switching tabs and changing selections add no API/database requests, cache layers, timers, or persistence writes. The existing standings projection is shared. The scroll container remains mounted while selection styles update, so selecting an older round retains its horizontal position. Browser checks at 390px and 1440px cover ordering, future exclusion, scrolling, retained selection, partial range totals, and existing own/rival formations. Hosted account acquisition is unchanged and was not repeated for this UI change.

Phone dismissal: the lineup includes a **Close lineup** shortcut at the top of its body, reusing the existing player-card sticky close styles and 48px mobile touch target. It remains visible while the long formation scrolls; the original footer Close remains available. The earlier footer-only control fell below a 390×640 viewport. The browser regression now uses touch-enabled 360×640, 390×640 and 568×320 views, verifies that the shortcut is visible and receives taps before and after scrolling, and checks successful dismissal. Desktop footer dismissal is also covered. This is a modal control change with no new source/database requests, timers, dependencies or cache changes.

Points-cell layout verification: the focused live regression covers rendered combined values, zero, negative points, unknown counts, numeric point data and absence of a separate remaining column. The request, parser and database snapshot contract are unchanged, including warm/reopened snapshot reuse. Performance impact is one scalar formatting operation per displayed team, with no added requests, database work, timers or reactive sources. The original layout-only change did not resolve the ranking request failure; the verified source correction is documented below.

The remaining-player source failure was reproduced with a valid saved Futmondo session: `/1/ranking/round` rejected calendar number `12` with `answer: "api.error.general"`, while the same request with the catalog's opaque round-12 ID returned points/live `73/5`, `61/4`, `52/6`. The current official client independently confirms that its parsed round `id` is passed under `roundNumber`. Classification now sends that ID and recognizes the calendar's `running` status, selecting round 12 before the next-round 13 marker. Focused regressions enforce the actual query contract, render remaining counts including zero, and restore those counts from persisted JSON without an additional ranking request or write. Successful snapshots continue to use existing account/league/season isolation, source timestamps and 60-second freshness. No database migration, new polling, or additional request is introduced; recognizing `running` also avoids the rejected next-round request when the calendar identifies the active round.

Verification of the source correction: the corrected application async adapter retrieved all nine live teams with finite remaining counts, including `73 (5)`, `61 (4)`, `52 (6)`. Its compact response survived database-shaped JSON reopening after process caches were cleared, with one source request and one isolated local persistence event total. No production database was read or written by this live check. Live parser/persistence and bound cold-loading regressions passed, including zero remaining, next-round avoidance and legacy scoped-calendar reopening. Luna investigated the native request contract; primary implemented and reviewed the fix. The browser/full application suite was deliberately skipped for this request/status correction; hosted rollout remains unverified.

Standings display: Rounds is hidden in every view. When the selected round is the latest and all four bonus projections are still unknown, only Rank, Team and Points (left) are visible; bonus columns return as soon as any bonus is available, including a genuine zero. Historical and partial selections retain the bonus columns. Missing scores and their ranks display `-`; missing scores remain unknown internally. Rows initially place unknown scores last, and missing values remain last when sorting either Rank or Points in either direction. The two requested explanatory/missing-total paragraphs are removed; actual source errors and stale/loading states still render. Focused live-module tests and Chromium at 390/1440 px passed, including zero-bonus recovery, pending bonus visibility, partial-view columns, dashes and both numeric sort directions. No delegation; full-suite and hosted rollout checks were deliberately skipped for this display-only change. Performance review: one bounded sort of displayed teams plus four scalar-column scans per table render, with no added source requests, database work, timers or reactive sources.

## Partial-range bonus availability (2026-11-09)

Partial classifications retain completed-round bonuses when the range includes an ongoing round. Previously a single `provisional` or `unavailable` ranking row suppressed every bonus for every team. `classification_bonus_table()` now excludes explicitly playing rounds from the bonus projection while points still include the selected live scores. A visible note names the excluded rounds; a selection containing only ongoing rounds displays **Pending**, without claiming a settled zero. Bonus cells awaiting the existing shared finance acquisition show **Loading…**.

The current calendar's explicit playing status also identifies pending rounds after a failed ranking read and takes precedence over a stale compact-catalog completion flag. Missing display scores do not invalidate independently verified ledger amounts. Every selected completed round must still have complete numeric evidence for each bonus component; missing ownership, absent rounds, and unknown amounts remain unavailable. The fix does not infer payments or change cash, ownership, eligibility, settlement, source acquisition, or database schemas. Existing persisted `round_bonus_totals` are reused without new requests or writes.

Run `Rscript test/test_classification_partial_bonuses.R` from the app directory. It includes the existing accounting fixtures and tests known-answer totals, JSON ledger restoration, missing completed evidence, stale calendar flags, real partial-range controls, pending/loading presentation, failed live reads and zero extra reads during range changes. The existing live regression and deployment bundle contract passed. The cold regression has an existing expectation for a removed `missing` warning and fails identically against the unchanged baseline; its first cold-source group passed. Full browser, full suite and authenticated production checks were not run.

Performance: the projection adds bounded scans of the already loaded round catalog/history; 100 projections of 10 teams × 38 rounds took about 0.33 seconds locally. No additional API/database calls, persistence writes, timers or background tasks are introduced. R sources were formatted with `styler` and explicit control-body braces. Primary implemented and reviewed; Luna independently checked aggregation and source-status precedence.


## Settled bonus selection and recovery — 2026-11-10 UTC

Bonus selection combines explicit playing/provisional rounds with the shared
finance source's `pending_bonus_rounds`. A delayed round is excluded from settled
bonus totals even if compact team-round scores say closed. Standings points still
include that round. The status lists unsettled rounds, component-specific missing
completed rounds, the actual finance acquisition reason and any calculation error.
Unknown component totals remain numeric NA; no missing reward is converted to zero.
`classification_bonus_gaps()` uses existing ledger metadata and adds no source read.
Saved compact snapshots retain numeric bonus coverage and pending-round identity.

The shared finance loader now retrieves and persists source ownership transitions
for missing award recipients when a dated round interval exists. See
`rival_cash_accounting.md` for scope, name/interval validation, request bounds and
persistence acknowledgement. Ambiguous transitions or unsupported source evidence
can still leave individual totals unavailable. Full authenticated Best XI backfill
is distinct from the verified stored-data replay.


Desktop lineup presentation (2026-11-10): the historical modal shares the editor's `fm-lineup-layout` wrapper. At 992px and above, substitutes sit left of the pitch and the position columns run goalkeeper → defenders → midfielders → forwards. Pitch markings rotate with the layout; empty official slots and numbered bench order remain visible. Narrower screens retain their vertical pitch and bench below, including the sticky Close lineup action. See `lineup_module.md` for the shared layout contract and `data_review_results.md` for verification.


## Database-only bonus loading — 2026-11-16

In deployed database mode, `classification_saved_bonus_source()` reads
`read_rival_bonus_snapshot()` through the asynchronous shared-resource adapter.
It does not construct the finance acquisition controller or wait for the large
`fm_worker_finances` progress snapshot. The inspected worker snapshot retained
`loading=TRUE` and 45 pending tasks, while a newer completed calculation already
existed in the evidence database. Its saved loading flag was not a live browser
request state.

`read_rival_calculation_snapshot(..., summary_only=TRUE)` performs one scoped
latest-row query to `rival_finance_evidence_latest`. PostgREST projects the row
identity/time and five payload fields: `kind`, `encoding`, `data`, `sha256`,
and numeric `json_bytes`. It excludes the transaction archive/manifest and does
not read ledger chunks or decode the detailed calculation cache. Existing hash,
size, account/league/team/competition/season/scoring, format and numeric bonus
validation still applies. The default full-ledger reader is unchanged.

The returned display contract contains `cash_ledgers` with the original
`round_bonus_totals` attributes, `pending_bonus_rounds`, `saved_at`, per-team
`source_times`, and false `loading`/`finance_loading` flags after a successful
read. No second reward formula is introduced. Coverage remains component- and
round-specific; absent amounts are not zero. The saved calculation time is shown
in the status details, and source timestamps are retained separately.

The existing worker status tick permits one database reread per minute while
Classification is active; no new timer or worker is added. Explicit Refresh
rereads only the database. Range changes reuse the loaded projection with no
I/O. Same-context values remain mounted during refresh/errors; context switches
reject late responses. Memory is a bounded shared-resource accelerator, and
reopening after memory is cleared restores the durable result.

The historical finance ranking request also now sends the source round ID,
matching the previously verified classification request. This enables the
existing worker to retrieve, persist and reuse missing historical participants.
The inspected newer calculation still had missing MVP round-8 coverage, broader
Best XI ownership/eligibility gaps, and position-reward gaps. This change does
not claim those production gaps have already been backfilled. Fresh worker
publication and authenticated acceptance remain to be verified.

Checks and measured limits are recorded in `data_review_results.md`. This fixes
existing bonus loading; it adds no new product capability, login-tier entry,
dependency, environment setting or database schema.

## Saved ranking and bonus evidence recovery · 2026-11-24

The finance worker now accepts the persisted Classification ranking as an input
to the shared ledger. A native `V` result needs at least one independent closed
team history for the same round, with every available team history matching the
ranking's round number, participants and points. The recording keeps the
original source status, while the calculation uses a closed participant list
after corroboration. An available Classification record takes precedence over
the finance recovery copy. A conflicting recorded position payment blocks
propagation of the estimated allocation to other teams for that round. The
actual payment remains in the ledger.

Futmondo's public bundle inspected on 2026-11-24 uses the authenticated
`POST /1/ranking/round` query `{championshipId, roundNumber: round_id, userteamId}`
and reads `answer.metadata.status` and `answer.ranking[].id/name/points/live`.
`round_id` is the opaque source ID. The relevant client parser passes through
the status. The closed team histories in production establish the interpretation
used for the reported historical rounds. The bundle SHA-256 was
`08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`.
[Official Futmondo web bundle](https://app.futmondo.com/main.dart.js).
[Official automatic bonus guide](https://help.futmondo.com/article/142-configura-las-primas-automaticas-en-un-campeonato-social).

Classification and award calendar reads canonicalize the stored JSONB
columns and match named scope values regardless of key order. This keeps
verified pre-kickoff rounds off the source ranking route while the saved
calendar is valid. An expired standings snapshot describes background checking
unless an actual failure is attached. Range selection and Refresh still read
existing database observations. The next worker calculation uses the corrected
preparation key and publishes through the same durable ledger snapshot.

## Overlapping matchdays · 2026-11-26

Published team history, a running or partially played fixture schedule, and confirmed closed rounds establish the round buttons. Explicit future team-history placeholders are discarded. A lineup marker by itself does not publish a score. Standings merge each observed ranking by team and round, keep partial rounds selectable after the marker moves back, and exclude the intervening unplayed rounds from score coverage and bonus calculations. Within a selected numeric range only published matchdays contribute. The default round follows kickoff chronology when available. A partial matchday can carry a provisional total and a pending final bonus after the first group of games has finished. The worker and browser use the existing round-specific rankings, durable storage, resource keys and subscription mechanism.

For an open round, Classification shows each team's confirmed point installments from the saved cash ledger. The optional `points_credited` field distinguishes paid amounts, including zero and negative amounts, from provisional calculations. The round and range views use the same projection. Final position, Best XI and MVP columns stay pending until whole-round settlement and sufficient evidence. When the second point payment arrives, the round shows the cumulative credited amount once. An older snapshot can still supply completed-round totals while the worker refreshes the open-round evidence. [Round accounting](rival_cash_accounting.md#point-credits-between-installments-of-a-split-round--2026-11-26)

## Dream team player cards (2026-11-27)

Select a player name in the dream team to open the standard player card, including the highlighted MVP. The selected round’s saved rows supply the player ID. Closing the card leaves the selected round in place. [Shared award-card behavior](round_mvps_module.md#player-card-navigation-2026-11-27)

## In-progress score updates

The standings use the championship-specific team totals from `/1/ranking/round`. The Best XI uses the separate `/1/userteam/dreamteam` response for the same championship and round. In the official web client the ranking parser reads each team’s `points` and `live`. The Best XI parser reads the selection’s `pointSystem` and `custom` configuration and the player’s `points` and `customPoints`. Verified 2026-11-27 against the [official client bundle](https://app.futmondo.com/main.dart.js).

The two observations have independent source timestamps. During a round, the official app can show revised scores between LigaRadar acquisitions. The configured worker interval applies to both jobs, and the browser picks up their database publications through its existing subscription. [Round 14 verification](data_review_results.md#round-14-scoring-verification-2026-11-27) · [Worker cadence](worker_cadence.md)

## Live round standings · 2026-12-02

For a known live or partly played round, Classification reads the scoped bulk ranking snapshot. It shows the participants, points, position and remaining players from that publication. A missing bulk result leaves the live scores unavailable. The historical and range views can still use team histories. `classification_saved_ranking_evidence()` restricts the worker’s durable evidence lookup to the selected ranking and the scoped fixture calendar. It previously paged through league-wide financial evidence.

The official client inspected on December 2 posts the championship ID, manager’s team ID and opaque round ID under `roundNumber` to `/1/ranking/round`, with an empty JSON object in `answer`. The round card reads `position`, `points` and `live` from each ranking entry. The saved general-ranking capture corroborates the envelope and position field. The supplied official round screenshot separately shows different positions for equal scores. New observations retain source positions. Legacy rows without positions keep their source order and display an unknown place until renewed. [Official client](https://app.futmondo.com/main.dart.js)

## Browsing one team’s lineups · 2026-12-02

The team dialog opens on the round selected in Classification. Each round button displays the team’s published total and selects the lineup for that team and opaque round ID. Selecting a round leaves the standings and its filters in place. Buttons use the team’s saved history from `POST /1/userteam/rounds` (championship and selected team). For live rounds with an existing bulk ranking, the displayed total uses the same observation as the standings. The pitch uses `POST /1/userteam/roundlineup` (championship, selected team and round ID). Both requests send an empty JSON object in the answer field. A missing history still permits opening the clicked lineup. Substitutes are displayed separately and a published zero remains distinct from an unscored slot. The worker stores and reuses these observations under their existing scope and freshness policies. The browser subscribes only to the selected team’s history and the displayed lineup for this dialog.


## Combined page · 2026-12-02

Classification now appears in the single **Lineup & standings** destination. My team includes current/past formations and Next round editing; Rounds and Overall retain their separate standings selections. See [combined-page behavior and interfaces](lineup_standings_module.md). Earlier descriptions of separate menu pages are superseded by this navigation contract.

## Standings notices · 2026-12-06

The standings disclosure uses the shared English and Spanish catalogue for selection, bonus coverage, saved calculations and sync messages. It inserts round numbers, translated bonus names and the saved calculation timestamp into message templates. The browser updates the open notice when the language changes, using the standings and bonus data already rendered.

## Overall rank movement · 2026-12-10

The full-range Overall table shows Futmondo’s current position and direction in the Rank cell. A green up arrow means the team gained places and a red down arrow means it lost places. The arrow includes the number of places when the previous position can be established. A neutral dash represents the source’s unchanged direction. Rank sorting uses the current numeric position, including the official ordering for tied current scores. Filtered ranges and single-round standings use their existing rankings.

`get_classification_general_ranking(login, championship_id, user_team_id)` posts an authenticated envelope to `https://api.futmondo.com/1/ranking/general` with `query: {championshipId, userteamId}` and `answer: {}`. The query uses the fantasy championship ID and the signed-in manager’s user-team ID. In the public client, `aMH.axt` sends the request and `cyK` maps `answer.ranking` through `c6r`. Entries carry `id`, `name`, `points`, `position` and `trend`. The client maps direction codes `top`, `flop` and `equal`. The available capture corroborates the envelope, rows and `equal` direction. The parser and worker tests exercise the other two directions with synthetic fixtures. The inspected response supplies no previous position or movement magnitude. The source was inspected on 2026-12-10 with SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`. [Official Futmondo web bundle](https://app.futmondo.com/main.dart.js)

The factual worker publishes the compact ranking every 300 seconds in its existing scoped snapshot store, with the original observation time, freshness deadline and trend coverage. The scope includes account, championship, team, competition, season, scoring version and the current play period. The browser reuses that snapshot through its existing database subscription. When the source has yet to publish, cumulative points from the team directory remain usable and the table has no movement indicators.

`classification_position_change()` sums each team’s saved scores through the preceding round. It requires complete consecutive scores within the active play period, agreement with the current official overall totals and a direction consistent with the official trend. The previous round’s saved native ranking must confirm the same participants and that round’s points. A previous points tie without historical tiebreak evidence, incomplete history, a changed participant list, or overlapping round calculations can leave an official arrow without a count. The first round of a play period has no reconstructed comparison. Current positions and official directions can render while the count comparison is pending.
