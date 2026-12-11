# Next-round lineup

The **Automatically hire coach** checkbox is above the lineup editing controls. The page information panel shows coach status and browser preference warnings. LigaRadar reads the saved preference at sign-in, even while Lineup is hidden. [Login coach behavior](coach_and_round_awards.md#login-coach).

## Match points below the lineup (2026-11-23)

The fixture cards show the next scheduled round and the latest started round.
A card opens a keyboard-accessible dialog with the latest saved status, score,
reported minute and player points for both clubs. Players appear in source
lineup order followed by substitutes who played. The upcoming card can show its
saved kickoff immediately. Opening a started match checks its details and shows
the saved score during the check. The two club lists stack on
narrow screens.

The browser capture on 2026-11-23 includes an authenticated POST to
`https://api.futmondo.com/1/match/list` with
`query.{championshipId,userteamId,roundId}`, followed by an authenticated POST
to `https://api.futmondo.com/2/match/fetchmatch` with `query.{matchId}`.
The former exposes `answer.round._id` and `answer.matches[].id`. The latter
uses the normal `header.{userid,token}` request envelope and returns
`answer.match`. The official public bundle checked on the same date uses
these calls and the same response parser. The archive is local and excluded
from version control. [Official web client](https://app.futmondo.com/) ·
[Public bundle](https://app.futmondo.com/main.dart.js)
(SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`).

LigaRadar reuses the saved `/2/league/matches` calendar for fixture IDs and
kickoffs. `lineup_match_parse()` cross-checks the returned match, round and
both club IDs. It retains `st`, `info.min`, `uAt`, `h/a.score` and the
playing records from `h/a.ps[]`. The nested `p` object gives player ID and
name. The `s` object gives participation, lineup slot and actual match role.
The client treats `F` as Finished. For other states LigaRadar shows the
published minute when available and the scheduled kickoff for future matches.

Published points come from `s.po[].{mode,r,p}`. Standard modes match the
player's actual match role. For custom scoring, the official client adds the
configured statistics component to the weighted media components. It looks
up the same role for the statistics component where available, falls back to
that mode's first value, and uses the first matching source for each media
component. LigaRadar uses the saved current championship settings when
available. During play it sums published components and labels the result provisional. Finished custom totals require every configured component. The recorded eleven
home scores match the attached screenshot under its custom settings. Other
matches and in-progress status were exercised with synthetic data.

`get_lineup_match_details()` runs in the existing factual worker and publishes
one bounded rolling snapshot per account, championship, source competition,
season and scoring version. The worker reuses the saved calendar and prior
acknowledged normalized match details. It fetches at most six due matches per
sweep, gives recent kickoffs priority, and makes no source request for future
fixtures. Complete final results are reused, checked for corrections at
six-hour intervals until the first successful check at least 48 hours after
kickoff, and retained while their round remains in view. The worker retains
the last successful detail during failed refreshes and retries on later
sweeps. The collection window follows the two visible rounds. The foreground
match check also serves historical cards outside that window.

## Compact lineup pitch (2026-11-23)

The supplied official Futmondo mobile screenshot shows a tapered field,
single-line name strips and higher wide midfielders in a 3-6-1. The editable and historical lineup views share a tilted grass and markings layer
with upright player tiles. The player tiles and picker abbreviate names as `J.Guerra`, with no space after the period.
Player tiles use one line, 1 px vertical padding and an ellipsis if needed. The
label tooltip carries the full source name. Portraits are 36 px on phones and
desktop and 44 px at intermediate widths. Club crests beside the names are 11 px.

Both renderers mark each row with its assigned position.
`lineup_pitch_row_class(role, count)` flags six-player midfield rows. Below
992 px the outer pair sits 18 px higher and the next pair 9 px higher than the
center pair. Desktop keeps its horizontal pitch and vertical position columns.

## Match crests — 2026-11-17

Each home and away club now displays its observed crest beside its name in the
next-round fixtures. Following the 2026-11-18 layout adjustment, the home crest
sits on the outside left and the away crest on the outside right, with both
names toward the middle. The 24px images have fixed dimensions, lazy loading and
asynchronous decoding; long names still wrap on mobile. The adjacent text remains
the accessible club label. Missing or failed images leave the name visible.

Rechecked the [official public client](https://app.futmondo.com/main.dart.js) on
2026-11-17 (SHA-256
`08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`):
`ces` parses each match's `h`/`a` through `Ij`, which reads the club's `logo`.
`league_fixture_matches()` retains those exact values as `home_logo` and
`away_logo` in inner fixture payload version 2. The existing outer calendar
evidence payload and worker snapshot format are unchanged. The source-field
check used public code and synthetic responses, not a signed-in account.

`league_fixture_empty(version = 2L)` defines the current row schema and can
construct the original version-1 schema. `league_fixture_matches_valid()` and
`league_fixture_matches_decode()` accept either; `league_fixture_matches_current()`
identifies the version that carries logos. `get_award_round_metadata(...,
include_matches = TRUE)` upgrades version-1 evidence through the existing worker
read, persists the successful result and reuses it after a restart.
`get_finished_rounds()` retains a valid saved schedule and its original clocks
if that upgrade fails, adding `fixture_calendar$refresh_error` for
`lineup_fixture_view()` to show a stale/error note. Normal sync can retry;
opening or refreshing the page never acquires the calendar.

`lineup_fixture_crest_url(logo)` is a pure formatter. It accepts an observed HTTPS
URL or a safe observed filename under the existing `TEAM_LOGO_URL` CDN prefix,
adding `.png` when no supported image extension is present. Empty/unsafe values
produce no image. It does not infer filenames from club names. Absent logos do
not erase matches or change schedule-completeness claims.

No schema migration, dependency, environment setting, additional worker job or
poll is needed. Durable source reuse, source clocks and context isolation are
preserved. The display adds at most two lazy crest images per match (100 at the
existing 50-match limit), with ordinary browser asset reuse and no extra API or
database read. Focused persistence, legacy/failure and responsive-browser checks
passed; measurements and hosted verification limits are in
[data review](data_review_results.md).

## Save placement and next-round fixtures — 2026-11-16

The **Save to LigaRadar** button sits below the editing controls and above Formation and the pitch. The initial page includes the disabled button. The server updates its enabled state in place as the manual draft or incoming plan becomes ready.
Its validation, live manual-action preflight, duplicate prevention and readback
remain unchanged. Below the pitch, substitutes and optional Captain selector,
`lineup_Server` renders `fixtures`: home/away match cards for the same verified
round selected by `lineup_target()`, ordered by kickoff. Cards use two columns on
desktop and one on mobile; long club names wrap. Kickoffs use the account's
selected timezone. Missing opponents/times remain unconfirmed, incomplete
schedules are labelled, and expired observations retain their source time and an
awaiting-sync note. No date, opponent, round identity or missing count is invented.

### Source and payload

Verified 2026-11-16 in the [public official client](https://app.futmondo.com/main.dart.js)
(SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`):
`qT/axL` calls `/2/league/matches` with `{leagueId: <source league ID>}`;
`cwe` maps `answer.rounds` and `ces` maps each round's `matches`. The club parser
`Ij` establishes `h` as home and `a` as away club objects, `_id`/`id`, `name` and
`shortname` (plus `logo`, rechecked above); `info.date` supplies kickoff and `st` the source status. These are
real clubs, separate from fantasy user teams. The public bundle and synthetic
responses establish the mapping; no authenticated production response or
current official UI was inspected for this task.

`mvp_runtime.R` adds:

- `league_fixture_empty(version = 2L)` defines the display row columns: `round_id`,
  `match_id`, `home_id`, `home_name`, `home_logo`, `away_id`, `away_name`,
  `away_logo`, `kickoff`, `status`.
- `league_fixture_matches(records)` whitelists these facts into
  `{version: 2, rounds: frame, rows: frame}` (original version 1 remains readable). Coverage rows contain `round_id`,
  `fixture_count` (unknown for an absent/malformed/oversized collection) and
  `complete`. A complete round requires all returned match identities, distinct
  home/away clubs, club names and valid dates. Duplicate match identities are
  excluded and coverage stays partial. Bounds are 120 rounds and 50 games per round.
- `league_fixture_matches_valid(value, round_ids = NULL)` verifies types, bounds,
  identity/count consistency and any asserted completeness. Optional round IDs
  require an exact source-calendar identity set.
- `league_fixture_matches_decode(value)` restores the typed frames from JSON;
  `league_fixture_observation(metadata)` carries these frames with scope, original
  `observed_at`, absolute `valid_until`, source status and failure reason.

`get_award_round_metadata(..., include_matches = FALSE)` retains the normalized
match facts on acquisition. With `include_matches = TRUE`, a legacy calendar
missing these fields is reacquired once in the worker and then reused.
`persist_award_calendar_snapshot()` adds optional `fixture_matches` to the
existing calendar evidence payload (its existing version 2 remains compatible).
The outer calendar completeness describes round metadata; fixture completeness
is independently recorded per round. Invalid stored fixture identity coverage
causes a source cache miss, not a successful empty schedule.

`get_award_round_catalog()` carries already-acquired fixture metadata in a
`fixture_calendar` attribute. `get_finished_rounds()` reuses it, including failure
state, so a failed request is not repeated merely to obtain fixture details. If
that catalog did not need the bulk endpoint, the worker reads it through the
same database-first metadata cache. The shared round frame's `fixture_calendar`
attribute is included by the existing worker codec and durable resource snapshot.
`lineup_fixture_view(rounds, target, scope, now)` selects the exact target round,
checks account/championship/competition/season, and prepares truthful display
state without I/O. The outer worker envelope retains team/scoring context too.

### Persistence, performance and delivery

Both compact calendar evidence and the worker round snapshot use the existing
server-only database stores. Fresh successful evidence is read before acquisition;
reopening or restarting preserves the source deadline and creates no replacement
write. Failed persistence retains the existing retry behavior. Only whitelisted
factual fields enter storage; no credentials or raw private response bodies do.
No migration, dependency, environment setting, job, lane, timer or source
concurrency increase is needed. Old worker snapshots populate the new field on
the normal calendar sync after deployment.

The display uses the existing shared round resource: opening, navigating,
editing, resizing or Refresh adds no fixture HTTP/database request. A worker
calendar that previously needed only compact league metadata may now need one
bulk calendar read when cold/expired; callers that already needed it share that
read. The parser processes at most 6,000 matches, and the UI renders at most 50.
A synthetic 380-match season used 96,848 bytes; parsing took 0.274–0.332 seconds in
the worker and display selection/validation averaged 17–19 milliseconds. Mobile
and desktop checks and the full offline lifecycle passed; see
[data review](data_review_results.md). These measurements do not establish
production worker latency, authenticated fixture completeness or hosted rollout.

The **Lineup** sidebar page edits the selected league's current editable Futmondo lineup. Its heading names the next scheduled round; the source mutation API itself has no round parameter. The page never submits a historical or arbitrary future-round lineup. Saving is disabled without an identified next round and rechecks its identity/time immediately before submission.

The pitch supports the twelve official 11-player formations, including 4-6-0. Available formations come from `/5/strategy/availables`; premium entries remain disabled unless the current source reports the relevant purchase or it is the existing formation. The app never buys formations. For the upcoming XI, the picker lists the squad and permits an out-of-position assignment or swap. Eligibility uses the primary role and permitted alternative role. Affected players show a warning on their tile, and the editor prevents duplicates across pitch and bench. Incoming clause transfers do not enter this squad before authoritative ownership arrives.

**Refresh lineup** reads the latest official lineup, current squad and formation/rule availability from Futmondo and persists successful observations through the existing snapshot store. It preserves the current on-screen draft, including unsaved optimized or manual selections, and never saves that draft to Futmondo. Use **Undo changes** to replace the draft with the latest loaded or successfully saved official lineup.

**Clear lineup** empties starters, four substitutes and captain locally, preserving the selected formation, N and doubtful-player toggle. It makes no request and cannot submit an invalid empty XI. **Undo changes** restores the latest lineup loaded from or successfully saved to Futmondo, including a save confirmed by readback. Drafts survive navigation during the session; official successful observations survive restarts through database snapshots. A direct account replacement discards prior private drafts.

Player tiles display a compact club crest beside the name for both starters and substitutes, in the editor and historical round lineups. Names use the compact pitch labels described above. The roster parser retains the source `team.logo` (or flat `logo`) in the existing database snapshot; hydration reuses it without new API or database requests. Older snapshots use the existing club-name image lookup until the normal 30-second refresh supplies source metadata. Images load lazily and share browser caching by URL. Position colors underline names without a separate abbreviation; bench colors use the main role only.

The **Include doubtful players** checkbox occupies its own full-width row below Optimize and recent-round controls on mobile and desktop. Its label uses the available row width and wraps naturally on narrow screens.

## Best XI and bench

**Best XI + bench** compares arithmetic means over the same latest N source-confirmed completed rounds for all squad players, default five, selectable from one to twenty. Before N rounds exist, the actual completed count is displayed. Ongoing rounds and unanchored last-five vectors are excluded. Explicit zeroes and negative scores count normally; absent scores remain unknown. Missing histories are requested through the shared bounded controller and persisted through its existing score-first/check-last workflow. Best XI waits for complete scores for every eligible squad player before changing the draft. A single click remains pending while the schedule or histories load, with visible progress; verified publication completes that request automatically. Each click calculates once. Changing N updates displayed averages while keeping starters, bench, formation and captain unchanged. Changing N or the doubtful-player toggle cancels pending calculation; another explicit click is required. A generated lineup carries its calculation settings and completed-round window with its session draft, including when navigating between retained league/round contexts. When these differ from the current controls, a warning explains that the lineup does not correspond to Best XI for the new settings and asks the user to recalculate. Returning to the original settings clears the warning. The warning applies only while the lineup still matches the generated selection, and remains available after a verified save. Manual edits, Undo changes, explicit lineup refresh, save and account/league/round changes cancel pending calculation.

The button shows **Calculating…** with an animated spinner while a request is pending. Waiting-history messages remain visible, and the **Calculating Best XI + bench…** status is flushed to the browser before the optimizer runs on the next event-loop turn. Completion, no eligible XI, cancellation and optimizer errors settle the busy state; failures retain the draft. No artificial delay or recurring work is added. Average/history reads retain their existing durable reuse; changing controls never runs the optimizer by itself or introduces lineup API/database requests. The warning compares small local metadata and the displayed lineup identity.

A vectorized positional-count dynamic program selects the maximum-total XI across every allowed formation with each player used at most once. The selected formation is a manual-edit starting point, not a constraint on Best XI: the calculated formation replaces it. For equal historical totals, the optimizer first maximizes the number of dual MID/FWD players assigned to midfield, then prefers the existing formation, retaining existing starters, and stable formation/player order. This midfield preference is included in both player assignment and formation selection, applies only when multiposition is enabled and both roles are eligible, and allows a forward assignment whenever it produces a higher historical total or is required for a legal XI. It does not add an estimated defensive-stat bonus to observed scores. The captain is retained if still starting; otherwise the highest-average starter is selected when captains are enabled.

By default, the bench is selected from the remaining players after fixing the best starting XI. A separate bounded dynamic program first maximizes distinct outfield positions covered by distinct substitutes, then their total historical averages. It fills up to four places and orders them by average descending. Goalkeeper-only players are excluded from automatic substitutes; manual bench selection may still include them where the official rules permit. Injured, suspended and unavailable players are always excluded from the optimized XI and bench. Doubtful players are excluded by default and may be included with the checkbox. Missing coverage and unfilled places stay visible. Coverage indicators count the primary positions of the selected substitutes. A MID/FWD player with primary MID supplies midfield cover. Secondary positions remain available for starting assignments when league rules permit. The optional **Require full outfield bench coverage** checkbox constrains the XI to leave this coverage available; see the contract below.

The lineup history client requests squad IDs and the exact completed-round window. It does not initialize the championship catalog until an ordinary player-table client requires it. New completed windows can request one bounded new acquisition despite an older successful same-N attempt. Existing table clients preserve their defaults and wider-window semantics.

## Departure eligibility for the next round

Lineup and My Team consume one context-scoped `incoming_clause_source` through the optional `clause_transfers_source` module argument. The optional `clause_transfers_refresh` callback retries that shared source on explicit **Refresh lineup**, preserving the local draft; standalone modules invalidate and refresh their own clause source. This refresh is scoped to clause evidence and the existing lineup reload. The root activates that source while either page is open; a standalone Lineup module creates its own source only when none is supplied. This reuses the existing persisted clause summaries and shared roster/history resources, with the same bounded two-read candidate queue and truthful partial/observed states. Entering Lineup first may activate those existing roster/history prerequisites and up to two candidate summary reads concurrently. Production shares that queue with My Team; moving between the pages reuses its observations. The normalized eligibility state publishes only material changes, so source timestamp updates alone do not redraw the picker or status.

`clause_departure_round_state()` compares authoritative outgoing `leaves_at` instants with the selected round start. A player leaving **before or exactly at kickoff** is excluded from both optimized starters and substitutes, even when Include doubtful players is enabled. A player leaving later remains eligible. The optimizer's optional `excluded_ids` argument applies before positional optimization and bench selection. Missing history for an excluded player does not hold up calculation; the existing history display remains available.

Optimize waits for a complete departure check, including known departure times and the next-round schedule. Unknown/partial evidence retains the draft and explains the missing check; a verified publication completes the pending explicit calculation once. Known departures remain excluded when a partial update retains their last verified dates. A later change in exclusions warns that a generated lineup needs recalculation, without changing the draft automatically.

The manual picker retains departing players with a **leaves by round start** explanation and a disabled selection button. Server-side selection and save checks also reject them. Existing official/draft selections stay visible for review and replacement. Save requires complete departure evidence, checks both XI and bench, and checks the current shared state directly again after its existing asynchronous official preflight, before submitting; this validation does not wait for the deduplicated display projection. It introduces no extra mutation or automatic retry.

Offline regressions cover one second before/at/after kickoff, the doubtful-player option, missing histories only for excluded players, unknown departure dates, deferred completion, disabled picker buttons/server-side rejection, bench validation, and a departure discovered while save preflight is pending. These changes add a bounded local set-membership check and no timer, per-player table fetch, or snapshot format change.

## Official save and durable observations

The public Flutter client at <https://app.futmondo.com/main.dart.js> establishes the `/5/userteam/multichanges` request shape: `championshipId`, `userteamId`, `current`, `modified`, and ordered `changes`. Current/modified states contain `strategy` and player arrays with `_id`, zero-based `position`, `mp`, `pr`, `b`, and `cpt`. `pr` is purchase price (falling back to value), not a role code. Normal placement events use `multiposition=false`; the slot carries the assigned role. Source captain/lock fields are `cpt` and `locked`. Synthetic contract fixtures cover removal-before-placement swaps, formation events, captain events, purchase-price mapping and lock preservation.

Save performs a fresh parallel read of lineup, roster, market-type information and formation entitlement. It validates ownership, bench/captain capabilities, current source locks, season/scoring context and the editing baseline. Reopened rounds also require new starters to match their assigned positions. An external change is a conflict, with the draft retained. One explicit batch is followed by a fresh readback; timeouts and ambiguous responses never replay the mutation. A matching readback establishes success. Failed/mismatching readback leaves the draft and an actionable status. Context generations discard late results after account/league/round changes.

`lineup_store.R` stores only normalized successful observations in `team_lineup_snapshots`, with account/league/team/target/season/scoring identity, observation time, 30-second expiry and completeness. The read enforces independently known active season/scoring dimensions; first-entry unknown dimensions remain the source snapshot's labelled context until live refresh/preflight. UTC timestamps compare as instants, and JSON assignment arrays normalize back to character vectors. Fresh hydration never writes the same observation back. Stale saved data can display while a live refresh runs. No token/password is stored. Missing storage configuration or persistence failure is visible separately from successful live retrieval.

Existing databases require `scripts/migrations/20261107191054_lineup_snapshots.sql`; the fresh schema includes the table. The migration also adds `lineup` to the last-page preference constraint. RLS and grants restrict snapshots to the server role; stale concurrent writes cannot replace a newer snapshot. No new R package, environment variable, worker, scheduler or recurring poll is introduced.

## Local verification

- `test/test_lineup_runtime.R`: all formations, exact completed arithmetic, empty state, bench coverage/order, injury policy, source fields and batch events. The 100-player/all-formation XI + bench calculation averaged 41.8 ms over twenty local runs.
- `test/test_lineup_history.R`: four groups covering squad-only saved reuse, exact-window acquisition, same-N window advance and lazy catalog handoff.
- `test/test_lineup_module.R`: seventeen groups covering save/conflict lifecycle, context invalidation, complete-history waiting, one-shot explicit calculation, flushed progress, unchanged selections and changed averages across N, stale-settings warnings, cancellation, manual picker edits and failure-state cleanup.
- `test/test_lineup_store.R`: normalized durable hydration, timestamp equivalence, context rejection and authentication exclusion.
- `test/test_lineup_schema.cjs`: three groups covering fresh/repeatable schema, newer-write retention, bounded complete payloads, page constraint and server-only access.
- Independent exhaustive small-fixture validation covers optimizer/bench correctness and multiposition cases. Actual browser fixtures cover clearing, best XI + bench, position selection, one verified synthetic save, reset and viewport width. Warm picker interaction measured 111 ms at mobile width and 101 ms at desktop width after removing the picker-specific modal fade.

These implementation checks are local and synthetic/offline. No authenticated live lineup mutation or application deployment is claimed. Source/API failures remain visible; the code does not invent unavailable facts or infer unsupported lock windows.

## Lineup loading recovery — 2026-11-07

Authenticated read-only reproduction received successful lineup, roster, information and formation responses, then failed with `Formation entitlement is unknown`. The live `/5/strategy/availables` response omits `pro` for its seven standard formations and sets it to `true` for paid formations. The official client's premium test is `pro === true`. The parser now accepts absent/null standard markers while rejecting malformed non-null markers; unpurchased paid formations remain locked. Normalization also removes the OpenSSL hash class from the scoring-version string so successful observations can serialize into database snapshots.

`test/test_lineup_loading.R` exercises the real module, all four acquisition parsers and the snapshot store at an offline HTTP boundary. It verifies pitch rendering, one successful database write, fresh persisted reuse by a new session without extra Futmondo requests or writes, malformed-flag rejection and paid-formation locks. Exact live-response replay and fresh authenticated reads also verify normalization and snapshot JSON hydration. No Futmondo mutation or hosted snapshot write is used for verification. Acquisition still uses four parallel reads; the fixes add no requests, queries, polling or dependencies. Hosted application deployment remains separate.

## Completed-round discovery recovery — 2026-11-07

The captured `/2/league/list` response contains 38 round IDs with only `next`/`future` labels and no round numbers. Those compact labels do not establish historical completion. The shared `get_finished_rounds` schedule now uses the existing numbered-calendar resolver, joining `/2/league/matches` results by round ID. Lineup averages and history acquisition therefore receive the same verified completed window. Unverified calendar metadata blocks optimization while retaining the draft; missing scores remain unknown.

Successful compact calendar observations use the existing server-only database evidence table, isolated by account, championship, season and source league, with the active round, observation time, completeness and expiry recorded. Fresh observations survive process-cache clearing without another calendar request or write; their original absolute expiry also survives outer resource caches. Explicit award retrieval and a changed active round recheck the source. Failed or conflicting acquisitions cannot replace successful stored metadata. No schema migration, dependency or recurring poll is added; a cold unresolved schedule adds one bulk calendar request and a bounded one-row database lookup. Player history continues using the existing durable score/check workflow and squad-only demand.

Focused verification covers the real asynchronous round getter with compact-list HTTP fixtures, exact completed-round averages, calendar persistence/reopening, refresh, active-round advancement and unavailable/conflicting metadata. The lineup module regression covers partial-calendar recovery; the history regressions verify saved reuse and bounded squad acquisition. The offline browser fixture passes at 390px and 1440px, including Best XI, draft controls, player selection and a simulated verified save. These checks do not submit a live lineup or deploy the hosted application.

## Hosted migration — 2026-11-07

Applied `20261107191054_lineup_snapshots.sql` to Supabase project `ozhnextrcxxksswpnglt` at the user's request. Migration history records version `20261107191054`, name `lineup_snapshots`; its source SQL matches the committed file exactly (MD5 `60aaa1675b7f92ebc5193d85a286aa48`). A quoting error confined to the stored migration-history text was corrected after comparing it with the source; the applied database objects and their checks were unaffected.

The connector's migration-confirmation flow expired twice without executing or recording a migration, as verified by subsequent database reads. The connector's SQL interface then applied the reviewed source and its migration-history record in one transaction, with five-second lock and sixty-second statement limits.

Live verification confirmed the six-column primary key, enabled RLS, exactly one stale-write trigger, SECURITY INVOKER execution, all four table operations for `service_role`, and no table or trigger-function access for `anon` or `authenticated`. The page constraint accepts `lineup`; the existing preference-row count remained one. Server-role fixtures verified upsert behavior, rejection of older snapshots, independent scoring contexts and saving the Lineup page. Every fixture was rolled back, with zero fixture rows remaining.

The security advisor added only the expected informational RLS-without-client-policies notice for this server-only table; no new warning or error concerned the migration. Existing unrelated warnings were unchanged. The change adds one indexed snapshot table and validates the small page-preference constraint without rewriting application history or introducing recurring requests. No delegation was used for the rollout; runtime regressions were not repeated for this documentation-only update. Application deployment and an authenticated live lineup submission remain separate from this verified database rollout.


## Round-state and Best XI interaction recovery — 2026-11-07

The official client defines round states `closed`, `future`, `next` and `running`. The shared compact and numbered-calendar parsers previously did not recognize `running` as explicitly unfinished. This left an ongoing round unknown and blocked the otherwise verified completed window. Both parsers now recognize the source state; existing database/process calendar rows carrying `running` with an unknown completion flag normalize to unfinished without refetching, rewriting, or extending their original expiry. Earlier postponed or ongoing rounds stay excluded until the source confirms completion. No round number or score is invented.

Best XI now keeps an explicit calculation request while its exact completed window loads and displays the missing schedule/history state. It waits for complete histories for eligible squad players, then generates the XI and bench. Changing five rounds to two updates the active calculation; draft edits, saving, Undo changes, explicit lineup refresh and identity/round changes prevent late acquisition from overwriting user choices. The renamed Undo changes button restores the latest observed or successfully saved Futmondo lineup.

Focused module checks cover a known-answer five-versus-two goalkeeper reversal, queued calendar/history recovery without a second click, cancellation after manual edits/Undo, returning from a wider unavailable window, and restoring the latest verified save, alongside the existing guarded save lifecycle. The browser fixture checks the displayed two-round window, unchanged request counters during local calculation, the Undo changes label, and restoration after a synthetic verified save at mobile and desktop widths. These are offline fixture checks; they do not submit an authenticated live lineup or deploy the application.

The UI observer adds no API/database request, polling, dependency, or durable data path. The existing shared history controller acquires and persists scores. A complete calculation signature avoids repeating the optimizer on unchanged inputs; only explicit requests, changed settings or newly relevant source/score data require recomputation. Existing calendar persistence and absolute expiry remain authoritative.


## Selectable player list and individual removal — 2026-11-07

Clicking an upcoming starter or substitute opens a scrollable list of squad players: current bench first, unselected squad players next, and current starters last. Each group is ordered by the existing exact-window average descending, then name and player ID, with unknown averages last within their group. Membership follows the displayed draft, including unsaved swaps. Each button shows the club crest, abbreviated name (full name on hover), positions, source total points and average over the selected N completed rounds. Current selections and injured/suspended players remain labelled. A row click applies the move or swap immediately and closes the picker. Invalid selections retain the draft and show their explanation inside the dialog. Picker identities and account/league/round/formation checks reject obsolete clicks. History arriving while the dialog is open updates its scores through the existing reactive source.

**Remove player** clears only the clicked starter or substitute, without requiring an immediate replacement. Removing the captain also clears the captain selection. Empty positions can be reopened and filled later; the existing incomplete-XI validation disables saving until all eleven starters are selected. These edits remain local until **Save to Futmondo**.

Dialog footer dismissal buttons occupy their own centered row, including the picker's Cancel button with or without Remove player, keeping them clear of the floating Refresh control on narrow screens. The picker help retains the completed-round window but omits the sentence explaining missing-score dashes; unknown scores still render as —. Shared footer CSS changes presentation only, with no additional data requests or persistence changes.

The lineup roster parser now retains the authoritative roster `points` field in the existing database snapshot. Fresh snapshots reuse it across sessions; older snapshots without that field display while a normal live refresh acquires and persists it. Zero and negative totals remain numeric; unknown values display as —. Existing shared history persistence supplies the averages. No migration, dependency, polling or extra per-picker API/database request is introduced. Images reuse the pitch crest URL helper and load lazily with browser URL caching.

Verification: all 13 module groups, four snapshot-store groups and three acquisition/loading groups pass. Checks cover immediate selection, swaps, invalid/obsolete clicks, removal without disturbing other positions, captain clearing, incomplete-save protection, source totals through JSON persistence and fresh-session reuse. The offline browser fixture passes at 390px and 1440px with the displayed crest/name/total/N-average, immediate selection, starter/bench removal and refill, viewport fit and unchanged API/database counters during local edits. Picker opening measured 111 ms and 212 ms respectively in that run. Review confirmed bounded squad-only rendering with one event observer, reusing the existing reactive score calculation. The broader suite and authenticated live submission were deliberately not run for this localized UI change; no hosted deployment is claimed. No delegation was used.

## Picker after optimization and draft membership — 2026-11-09

Optimizing redraws the pitch. Previously, a newly inserted Shiny action button could be visible before its input binding attached; a click during that interval did not reach the server. Player tiles now send an explicit event directly from their click handler, so opening the picker does not depend on rebinding a recreated action button. The same path handles starters and substitutes after optimization and other pitch redraws. Existing picker identity, context, formation and manual-save checks remain in force.

Picker rows identify membership in the current on-screen draft: starting XI or bench position, with the clicked slot marked separately. These labels include unsaved optimized/manual selections and update when the draft changes. They do not substitute the last saved official lineup for the current selection. Refresh reloads official facts without overwriting this draft; Undo changes replaces it with the latest official baseline.

Verification: `Rscript test/test_lineup_module.R` passed all 18 groups. The offline `test/test_lineup_browser.R` fixture plus `node test/test_lineup_browser.cjs` passed at 390 and 1440 px: clicking immediately on optimized DOM insertion opens the popup; current draft labels match starters/bench across edits, removal/refill, repeated optimization, formation redraw, a verified synthetic save and undo. Local edits preserve all API/submission/database counters. Warm picker opening measured 43 ms and 109 ms respectively in this run. Scoped whitespace review passed. Broader lifecycle/scientific suites were deliberately skipped for this localized UI event/presentation change. No authenticated Futmondo action or hosted deployment/testing was performed.

## Compact picker membership icons — 2026-11-09

Picker rows now place a compact icon beside the name instead of the long membership/current-slot text: check-circle for a starter, chair for a substitute, and crosshairs for the clicked slot. Unselected players have no mark. Accessible labels and tooltips retain the full membership and numbered bench position; the current slot's tooltip includes both its slot status and membership. A short shared legend explains the marks and that unsaved selections are included. Membership still derives from the displayed draft. No selection, optimizer, save or acquisition behavior changes.

## Lineup editor controls (2026-11-26)

The Upcoming lineup and Current round selector uses native radio inputs. On the upcoming view, Optimize and Recent rounds share a row. Open **Player options** to change doubtful-player eligibility, outfield bench coverage or incoming-player inclusion. The coach preference stays visible beside the round details when space permits.

Save, Clear, Undo and Refresh share one toolbar. Short phone labels retain their full accessible names. Scheduled submission details appear below the actions. Formation and expected XI points sit together directly above the pitch. Starter and substitute buttons have transparent, borderless backgrounds and a visible keyboard focus outline.

## Horizontal desktop lineups — 2026-11-10

At viewport widths of at least 992px, the shared `fm-lineup-layout` wrapper places the bench on the far left and the pitch beside it. Position groups form vertical columns ordered visually as goalkeeper, defenders, midfielders and forwards; the original slot identities and source order remain intact. The field markings and stripes follow the horizontal orientation. Groups with zero players, such as forwards in 4-6-0, do not reserve a blank column. Below 992px the pitch runs vertically with the bench underneath.

Both the editable lineup and `round_lineup_pitch_ui()` use this wrapper. Desktop cards use compact portraits and content-driven column height so six midfielders and four ordered substitutes stay visible without overlap. This is responsive presentation only: resizing does not fetch, recalculate or save a lineup. Existing acquisition, durable database snapshots, draft validation, player selection and explicit save behavior are unchanged.


## Concise status and observed round schedules — 2026-11-14

The next-round editor adds an amber exclamation mark to any selected starter or substitute whose observed clause departure is at or before kickoff. A legend and each marked tile carry the same localized explanation. The pitch and bench read the same scoped exclusion IDs as save validation, so replacing a player or updating the departure evidence updates the markers. My Team also tints departing roster rows, and the picker disables affected choices. A generated lineup shows one short recalculation warning naming only actual changed inputs: Last N, doubtful-player setting, a verified completed-round window, or verified departure eligibility. Changing N is not also reported as a calendar change. Unavailable calendar/transfer evidence stays an unresolved check rather than being presented as a changed optimization result.

`lineup_catalog_problem(catalog, state=NULL, expected_context=NULL, now=Sys.time())` accepts successful complete worker observations for historical completed-round calculations even when their original freshness deadline expires. It preserves source timestamps/deadlines and does not reacquire or repersist observations. Real read/fetch errors, incomplete worker acquisition, invalid observation times and account/league/team/competition/season/scoring mismatches remain rejected. The existing unknown-finality contract remains: known completed rounds can be used when the calendar has no acquisition/conflict reason, even if another round's finality is unknown.

`lineup_Server(..., round_catalog_state=NULL)` receives the root's state-only view of the same shared catalog adapter, retaining read errors and context that its data-only view omits. Both views share one registry entry and source request. Manual action preflights and general freshness checks are unchanged.

`lineup_snapshot_failure(error)` reports only fixed validator labels or sanitized transport categories/references. A failed app snapshot remains visible separately from a successfully verified Futmondo save; private error text, response bodies and credentials are never displayed. Refresh retains the existing retry path. This diagnostic improvement does not establish or claim a fix for the separate reported persistence failure.


## Blank source scoring and durable calendar completeness — 2026-11-15 UTC

The lineup endpoint can return an empty `pointSystem` while returning the full custom scoring configuration. `lineup_resolve_scoring(lineup, context)` resolves only this omitted selector from already-loaded authoritative league metadata. Account, championship, competition, season and scoring version must all be known and match; metadata must be complete, its selector must be `custom`, and the canonical custom-configuration fingerprint must equal both the source settings and the requested scoring version. Explicit source selectors are never replaced. Missing/conflicting evidence still fails. Shared historical point rows can fill unknown scoring scope but cannot overwrite independently known current league identity.

`lineup_api_answer(envelope, worker=FALSE, observed_at=Sys.time())` keeps worker observation time, absolute expiry, acquisition status and completeness when extracting `answer`. Known failed/partial worker reads are rejected. Direct live reads retain the existing 30-second policy. `lineup_bundle_observation(answers, now=Sys.time())` uses the oldest component observation and earliest absolute deadline; missing/invalid worker clocks fail. Bundles retain `source.fetch_status` and `source.worker_replay`, and explicit stale status prevents `lineup_snapshot_fresh()` from certifying freshness. Worker replay does not republish scoring metadata or renew its clock. A direct response with an omitted selector also cannot manufacture a new scoring observation.

Validated bundles use the existing strictly scoped `team_lineup_snapshots` database path. The successful write must be acknowledged; failure remains retryable. A fresh saved bundle is reused in a subsequent session without repeating the four component reads or writing another copy. Stale observations remain stale through persistence. No schema, credential storage, new source request, dependency or polling change is required. Explicit lineup submission still performs its live preflight.

`get_finished_rounds()` now publishes `attr(complete)` alongside `attr(catalog_complete)` so new worker envelopes persist the parser's completeness correctly. For existing `get_finished_rounds` snapshots whose envelope says `unknown`, `fm_worker_restore()` recognizes only saved successful complete-parser proof with valid unique bounded round rows and a nonfuture observation clock. It sets `worker_completeness` to `complete` and records `worker_completeness_source="catalog_complete"` on the restored value. The persisted manifest, original clocks, deadlines and context remain unchanged. Partial/error/malformed observations are not upgraded. This permits immediate reuse of complete saved calendars without a new acquisition or database rewrite.

## Lineup note visibility

The Best XI summary is always visible above the save reminder, with no information-icon disclosure for either. Other ordinary lineup status messages also render inline and retain the polite live region and calculation busy state. Static refresh help is removed; the refresh button keeps its accessible label and tooltip, and load/refresh errors remain available through the existing error disclosures.

Score coverage appears only when a squad player lacks a finite average for the selected completed-round window. Zero and negative averages count as complete. History read and database-save failures remain reported even when all displayed scores are complete, without repeating the full-coverage message. Recovery removes the corresponding warning. This presentation change adds no acquisition, persistence, cache invalidation or timers; the existing database-backed lineup/history reuse and save preflights are unchanged.


## Shared departure prerequisites — 2026-11-16

The reported My Team zero-departure / Lineup refreshing mismatch was reproduced with the actual root-server declarations and worker adapters. The source-time note created the root roster/history registry entries first, binding their lifetime to its own visible pages. Those pages excluded Lineup. Entering Lineup deactivated both entries and reset them to loading even after My Team had reconciled a successful empty result. The inverse creation order could also prevent the note from reading on its own pages. This was a reader-ownership defect, not evidence of a departure or failed background acquisition.

The root now owns one pair of `roster_source_readers`, active while either the source-time note or My Team/Lineup needs the prerequisites. Their refresh signature includes the global refresh and clause-transfer revision. The note keeps its existing visibility rules; the transfer reconciler keeps its narrower activity and bounded summary queue. `incoming_clause_source(..., prerequisite_readers=NULL)` accepts optional named `roster` and `transactions` state-only reader callbacks with the existing factual-adapter argument/result contracts. The root passes its readers explicitly; standalone callers retain the existing default adapters. There is no competing root reader with a different activation or refresh owner.

Successful empty departure results satisfy `clause_departure_round_state()` without inventing zero from missing data. Missing/partial evidence and account/league changes still clear eligibility until matching observations arrive. Existing selection/save gates and draft retention are unchanged. Successful factual observations continue through the existing worker database snapshot/chunk storage and restoration, preserving account/league/team/competition/season/scoring scope, source timestamps, absolute expiry and completeness. GUI reuse neither rewrites successful snapshots nor treats a failed write as durable. No schema, dependency, environment variable, acquisition schedule or new timer is introduced.

Regressions cover all three entry orders (Today, My Team and Lineup), repeated navigation, delayed/partial recovery, league changes, logout/account replacement and metadata-only publications. The browser fixture runs the real Lineup module, root declarations, worker snapshot decoder and page information registry against synthetic persisted observations at 390/1440px. It verifies zero departures, absence of the stale warning, unchanged source times, draft retention and the explicit shared refresh. Details and limitations are in `data_review_results.md`.


## Outfield bench requirement, picker order and status icons — 2026-11-18

**Require full outfield bench coverage** is an enabled checkbox that starts
unchecked. Its tooltip explains that Optimize must leave separate defender,
midfielder and forward substitutes, excluding goalkeeper cover. It can change
the XI or permitted formation to achieve this. If no eligible XI can leave that
cover, or the league disables substitutes, the calculation stops with a specific
message and retains the draft. Three substitutes suffice; a fourth is filled
when another eligible outfield player remains. Manual editing and saving retain
the existing source rules and are not forced to meet this optional optimization
preference.

`lineup_optimize(..., require_bench_coverage = FALSE)` appends the option to its
existing interface. When enabled, its positional dynamic program also tracks an
eight-value coverage mask, reserving a distinct primary defender, midfielder
and forward without awarding their points to the XI. This finds the highest observed
starting total among feasible XI/bench combinations, preserving the existing
tie rules, allowed formations, multiposition, injury policy and departure
exclusions. The existing bench optimizer then chooses and orders the remaining
substitutes. Off keeps the original objective. No scores are manufactured.

`best_request` and `best_basis` carry the local `coverage` setting. Changing it
cancels pending work, leaves selections intact and warns when a generated lineup
uses different settings. Calculation still requires an explicit Optimize click;
its busy state flushes before the bounded synchronous calculation. Retained
league/round drafts keep their calculation basis.

Both starter and substitute pickers now group the current draft's bench first,
unused squad next and starters last. Each group keeps descending observed
average, name/ID ties and unknown averages last. Unsaved swaps, removals and Undo
changes immediately update membership; eligibility and obsolete-click checks
are unchanged.

`lineup_status_icon(status)` renders the same observed status beside each
occupied pitch/bench portrait and beside the name in picker rows. `doubt`
(and the supported `doubtful` alias) shows a warning triangle, `injured` a red medical cross, `injured2` a hospital,
`redcard` one filled red card, `yellowcard` two filled yellow cards, `suspended`
a gavel and `unavailable` a barred circle. Tooltips and accessible labels distinguish these meanings.
Empty/`ok` statuses add no icon; unrecognized nonempty codes show **Status
unconfirmed**, never a guessed fitness label. Doubtful players are eligible only when Include doubtful players is checked;
injured, suspended and unavailable players remain excluded in either state. Status changes only redraw the existing
roster projection. Current status is not added to historical round lineups.

The current official public bundle still has SHA-256
`08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`.
Its `Dy.p` renderer builds `assets/images/player_status/<status>.png` for source
statuses. Existing captured responses corroborate `ok`, `doubt`, `injured`,
`injured2` and `redcard`; no private response bodies or credentials are included
here. `lineup_roster_records()` already persists `status` in the existing
context-scoped database lineup snapshot; hydration reuses it without new reads.
The icons use the app's existing font and CSS, adding no image requests.

The requested bottom match-card crests were already implemented in this branch.
Their observed `h.logo`/`a.logo` mapping, durable worker round-trip and legacy
readability were rechecked. Both clubs render beside their names at 320, 390 and
1440px in the offline browser fixture. Public Real Madrid and Barcelona crest
URLs returned HTTP 200 PNGs. No captured authenticated match response was
available, so this does not establish a particular deployed account's logo
coverage or deployment state.

Performance review: the 100-player/all-formation optimizer averaged 41.1 ms with
the option off and 64.0 ms with it on over twenty runs each. The enabled lattice
has at most 3,360 states; the two 100-player predecessor matrices total about
2.6 MiB and are released after the call. Picker sorting remains O(n log n), with
one extra local membership key. Icons have fixed dimensions and picker labels
wrap. There are no new API/database requests, timers, result caches, persistence
formats, dependencies or environment settings. Existing durable histories,
rosters and calendars retain their context and original source clocks. See
[data review](data_review_results.md) for final executed checks and limits.


## Doubtful-only optimization option — 2026-11-18

The former injury/suspension override is replaced by **Include doubtful players**,
unchecked by default. Its tooltip explains that the option can admit only
observed `doubt`/`doubtful` players. Injured (`injured`/`injured2`), suspended
(`redcard`/`suspended`) and unavailable players, including an explicit
`available = FALSE`, are always excluded from both optimized starters and bench.
Verified departure `excluded_ids` remain unconditional exclusions as well.

`lineup_status_eligible(roster, include_doubtful = FALSE)` returns one eligibility
mask for the optimizer and the module's complete-score preflight. This prevents
missing histories for ineligible players from blocking calculation, while
requiring doubtful-player histories when the option is selected. The fifth
`lineup_optimize()` argument and Shiny input are now named `include_doubtful`;
all internal callers use the new name. Changing it keeps the draft, cancels
pending work and uses the existing stale-settings warning until another explicit
Optimize click. There is no automatic save or recalculation.

This is a local selection policy over already persisted roster/status and score
observations. Shared availability facts, history arithmetic, context isolation,
source clocks and durable database reuse are unchanged; no new acquisition,
cache, persistence schema, timer, dependency or environment setting is added.

## Fixture crests from the saved club catalogue — 2026-11-18

The reported match section appeared after the user's page reload. Read-only
inspection then confirmed the remaining crest defect: the current durable
calendar contained 380 matches with all 760 logo fields empty. Its ten next-round
matches had twenty distinct club IDs, all matching nonempty logos in the already
persisted twenty-club `get_real_clubs` snapshot. The former display depended only
on optional `h.logo` / `a.logo`, so it could not render those crests.

`lineup_fixture_view(rounds, target, scope, now, clubs_state = NULL)` now fills
absent home/away logos using exact `home_id` / `away_id` → `teamId` matches.
Direct calendar logos take precedence. `lineup_fixture_clubs(state, scope, now)`
validates account/championship/competition/season, a successful observation,
original observation/deadline clocks and the bounded club frame (2,000 rows).
Duplicate IDs are excluded; names never determine image filenames. Version-1
calendars can use the same saved catalogue. Partial, failed, future-dated or
foreign observations cannot supply crests. Expired successful observations remain
usable with a separate crest source-time/stale note; calendar clocks and
completeness are unchanged.

The module registers the existing `get_real_clubs` factual read adapter only when
selected matches lack logos. Its nonblocking state keeps games visible while the
catalogue arrives and updates their crests without changing the draft. Both
calendar and club facts already persist through worker snapshots; no migration,
new source endpoint, acquisition job, timer, dependency or environment setting is
needed. A cold display adds one small existing catalogue interest to the
coalesced database read; warmed sessions share it. Opening/refreshing the page
never fetches Futmondo data. No extra database write or redundant copy of the
joined facts is needed, and restart hydration retains the original source clocks.

Rechecked the [official public client](https://app.futmondo.com/main.dart.js) on
2026-11-18 (SHA-256
`08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`).
`qT/axL`, `cwe`, `ces`, `Ij` retain the documented league/matches, round, club ID
and optional logo contracts; `JZ.p` formats a supplied logo beneath the existing
`futmondo/img/teams/64/` CDN path. The saved club catalogue comes from the existing
`POST /1/league/championshipteams` adapter (`query.championshipId`,
`answer[].id/name/logo`). Live saved-observation inspection and pure replay
confirmed twenty of twenty crest mappings; no source authentication/transaction
was performed, and no private bodies were printed or committed. This repairs
the existing crest display, with no new login-tier capability.

## Staged lineups for incoming signings — 2026-11-23

**Include incoming players** is checked by default and extends the existing historical-average optimizer to verified clause signings due strictly before the next round starts. The preview works independently of the scheduling flag. The pending-signings list identifies the signings considered for the round, those due too late, and the outcome of the round-start optimization. Approval and automatic saves require the deployment to enable scheduling. It reuses My Team's reconciled transfer rows and the existing shared round-history reader. The player summary supplies the primary and alternate roles, status, photo and crest. Its championship clause supplies the pending transfer flag and `transferDate`. Ownership belongs to the official roster. Missing transfer evidence keeps the arrival-aware calculation pending.

Optimize calculates one round-start lineup from the owned squad and all verified arrivals before kickoff. The combined squad uses the same departure exclusions, allowed formations, history window, injury policy and optional full bench coverage. Incoming portraits and crests carry a grayscale treatment and a timed label. The pitch shows the formation, XI and captain, with substitutes in the usual bench slots. **Save to LigaRadar** opens a confirmation dialog showing the date, time and timezone of the latest selected arrival. **Schedule lineup** queues that selection. Cancel returns to the pitch. When every selection is already owned, Save uses the ordinary manual workflow. Multiple signings at the same time require one submission. The worker verifies ownership of every selection before saving. An infeasible coverage requirement retains the previous preview.

The worker processes the approved stages in sequence. At the due time it verifies ownership of the triggering arrival and every selected player, then checks the live next round and kickoff, official baseline, league identity and scoring, formation rules, locks, status and published departures from the live roster. Pending ownership retries read-only until kickoff. Equal lineups settle without a write. A moved kickoff or changed official lineup stops the remaining stages. The save uses the existing `/5/userteam/multichanges` wire builder. It has no round selector. A write is preceded by a durable dispatch record and followed by official identity readback. A dropped response or restart after dispatch enters read-only reconciliation. Readback after kickoff cannot certify the round.

Local edits remain possible while a plan is active. The service-only manual-save gate checks for a plan immediately before the native save. Proceeding after the cancellation prompt atomically cancels pending stages and holds the gate through the manual write and readback. Declining leaves the plan active. A replacement schedule prompts for confirmation too. Its admission transaction locks the team, checks the exact schedule ID and completed-stage baseline, cancels pending stages, and queues the new plan. In-flight scheduled writes must settle first. The Lineup page shows the full lineup’s scheduled submission time and queue state. Older plans with multiple submissions show their individual times and outcomes. Users can cancel before dispatch. Credential ciphertext is scoped to the plan and removed at settlement or cancellation. Ordinary logout preserves approved stages.

`lineup_schedule.R` holds the preview and shared executor validation contracts. `worker/lineups.py` uses the existing elected service, account pacing and bounded HTTP connections. A lazy R helper supplies the existing calendar, lineup and formation parsers. Supabase stores approved plans, durable stage outcomes, short-lived scoped source evidence and the normalized lineup snapshots consumed by Shiny. Calendar inputs can be reused for 15 seconds with their original timestamps. Live roster and official lineup checks precede every write. Active Lineup sessions poll status every five seconds while a plan is pending and every 15 seconds otherwise. The timer stops on navigation. Source acquisition is driven by approved work and existing factual sync.

The public Flutter client bundle inspected on 2026-11-23 Pacific had SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`. Existing checked-in contract notes and local capture shapes corroborate the authenticated lineup, roster, and player-summary envelopes. The roster answer is an array. Player summary uses `championshipId`, `userteamId`, and `playerId`, with profile data in `answer.data` and clause state in `answer.championship.clause`. The calendar uses the source competition ID. This inspection and the offline fixtures establish the routes and parsers exercised here. Signed-in production behavior remains to be verified. [Futmondo public client](https://app.futmondo.com/main.dart.js), [lineup deadline](https://help.futmondo.com/article/92-como-hago-mi-equipo-en-alineacion), [clause arrival timing](https://help.futmondo.com/article/157-he-fichado-un-jugador-por-clausula-y-no-ha-pasado-a-mi-equipo).

The schedule status read returns the team's active or most recently updated plan, which can belong to an earlier round. The editor's `current_schedule()` matches the stored account, team, league, scoring context, round ID and kickoff to the editable opening window. At kickoff or on a later reopening, the editor clears the notice using its existing calendar update. A current plan can still be waiting for ownership after a signing's scheduled arrival. Stage progress refreshes the displayed lineup only for a matching plan. Historical outcomes remain in the schedule table.

## Custom scoring in scheduled saves — 2026-11-25

Futmondo can return an empty `pointSystem` in the lineup while supplying the full custom settings. The scheduled worker checks the mode and fingerprint against the matching account, championship, competition and season in the active-championship response already read for the round check. It uses the source timestamp from the scheduler's acknowledged evidence. If the calendar cannot establish the scoring configuration, the worker can reuse a fresh persisted league context. The bridge preserves nested JSON arrays and nulls in those database rows so the settings retain their fingerprint. The live lineup, verified scoring settings and approved plan must all agree before dispatch.

## Editing and scoring the displayed XI

The Lineup editor shows expected XI points beside Formation for the official lineup, local edits, optimization results and scheduled previews. It sums each correctly positioned starter’s unrounded average from the selected window of completed rounds, counts a confirmed mismatch as zero, then deducts five per vacant starting slot. Each starter counts once, including the captain. The bench contributes zero. With eleven empty slots the total is −55. If a selected player lacks a complete average, the display identifies how many starters still need scores. The final numeric total is rounded to two decimals.

Starters, bench, captain and formation can be edited directly on an optimized or scheduled pitch. Manual edits use the displayed lineup and eligible projected squad. Each changed future submission receives a new request identity. The shared `lineup_schedule_stages()` helper recalculates its due time from the latest selected signing. Removing the last pending signing returns the edited XI to the ordinary manual save flow. Local edits leave an approved job active until the user confirms a replacement or cancellation. When Lineup opens, the existing schedule read restores the active selection for the same team, round and scoring context directly onto the pitch. Restoration waits for the selected players to be available in the projected squad and preserves edits already in progress. The ordinary picker includes verified pre-kickoff arrivals even when the optimizer’s **Include incoming players** option is off.

## Advanced fixtures and the editable lineup · 2026-11-26

The Lineup screen follows the team and source competition returned by Futmondo. In LaLiga EA Sports, the first two matches on 2 December open round 23. The XI saved by the first kickoff applies to the whole round, including clubs playing in February. Social leagues with postponed lineups locked retain the opening XI. In leagues allowing changes, Futmondo announces a separate reopening. The round 23 notice also describes different treatment for other competitions. [Futmondo’s round 23 announcement](https://magazine.futmondo.com/partidos-adelantados-de-la-jornada-23-de-laliga-ea-sports-funcionamiento-y-preguntas-frecuentes-en-futmondo/)

`lineup_active_target(active, championship_id, user_team_id, now, competition_id)` matches one team and one source competition in `/2/user/activechampionships` and reads the opaque round ID, number and `beginProcess` deadline. The public client's `cbi` round parser and a local active-championship capture corroborate these fields. The worker saves the result with its existing round catalog. `lineup_target()` checks the saved identity and deadline against the current clock. Session drafts, restored lineup observations and scheduled previews check the deadline as well as the round ID, so a later window for the same round has its own editing context. The editor accepts the full squad at the first lock. A verified reopening uses the league's delayed-edit setting and the original formation and captain restrictions. Scheduling applies at the opening of a round. [Official Futmondo client](https://app.futmondo.com/main.dart.js)

`lineup_fixture_windows(rounds, matches)` groups fixtures by their original round ID and actual kickoffs. A complete intervening matchday separates two groups of a fully dated round. Missing dates or incomplete fixture identity keep the split unconfirmed. The derived UTC `begin`, `end`, `index` and `groups` fields persist in the existing worker snapshot as `fixture_windows`. `lineup_calendar_windows()` can reconstruct groups from older stored fixture calendars. `lineup_match_rounds()` displays the next and latest started fixture groups. When a split follows the next ordinary matchday, the page also shows that upcoming group's opponents. Match details keep their original match and round IDs and the existing six-request worker cap. Browsing these groups reads the already synced calendar.

`lineup_completed_window()` selects one entry per source-confirmed complete round. Fully dated rounds enter the historical average in order of their final fixture group. Older undated rows retain their ordinal fallback. The shared history reader and lineup averages use the same selected window.

Manual Save reads the live active-championship marker together with the existing lineup, roster, settings and formation reads. A round-specific `POST /1/match/list` takes `championshipId`, `userteamId` and the proposed `roundId`. The captured response has `answer.round._id` and `answer.matches[].{id,date,status}`. Before sending the single team-wide change, LigaRadar checks whether this round has an earlier kickoff or finished match. During reopening, a Classic championship or a Social championship with explicit `configuration.blc=false` may edit within the official constraints. A new captain, a different formation or refilling a previously empty XI fails preflight. The scheduled worker uses the same marker and match list for approved opening submissions. A changed ID or deadline ends the attempt. Reconciliation checks the live marker again before attributing the observed lineup to the approved round.

The official client reads the lineup's own `answer.status` from `/1/userteam/lineup`. An explicit `closed` blocks manual and scheduled submission. Previously sent requests can still be reconciled when the lineup closes. Saved lineup observations also contained empty statuses, so an empty field leaves the other live checks in force. [Official web client](https://app.futmondo.com/main.dart.js)

For the announced 2026–27 LaLiga round 23, changes can reopen at 10:00 Europe/Madrid on the date of the first remaining fixture. `lineup_j23_window_issue()` uses the source competition `504e4f584d8bec9a67000079`, round `6a4af7f2ae633549bd0f0471` and the two advanced fixture IDs to check the other eight dated matches against the active deadline. An incomplete or conflicting reopening stays unconfirmed. The saved calendar carries the season label `2025-2026` for the December 2026 and February 2027 matches, so the immutable competition and round IDs identify the event. The editor explains that newly selected players whose clubs have already played earn zero and players retained in the XI keep their points. These checks reuse the existing live preflight responses. [Futmondo’s round 23 FAQ](https://magazine.futmondo.com/partidos-adelantados-de-la-jornada-23-de-laliga-ea-sports-funcionamiento-y-preguntas-frecuentes-en-futmondo/)

The November 26 inspection of the official bundle found the active-championship query flags `excludeGeneral=false` and `includeProphets=true`, the parser for `rounds[].{_id,championshipId,number,beginProcess}`, and the team-scoped multichanges request. The live bundle matched SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`. League schedule evidence came from the persisted calendar. The local captures supplied the read envelopes and field names. Save and readback checks used synthetic accounts and transports. [Official web client](https://app.futmondo.com/main.dart.js)

## Manual bench substitutions in a running round · 2026-11-26

**Lineup → Current round** and **Classification → own team** share the effective round pitch. The upcoming editor retains its own draft. Select an occupied starter, select an eligible bench player, and confirm the displayed pair and deadline. A player locks when their club's scheduled kickoff arrives or the fixture is reported underway or finished. The round-lineup `locked` field is retained as source evidence but does not determine substitution eligibility; see the verified pre-kickoff correction below. The assigned pitch row determines the required position. A substitute's secondary role counts when the round bench allows multiposition.

Futmondo recorded the 18:00 UTC round 23 fixture as `F` and the 20:30 fixture as `Not Started` at 20:06 UTC on December 2. The selector counts the second match as pending in the December group. Match cards omit its placeholder score, and the manual substitution flow recognizes this status before its kickoff. When no group qualifies, the current-round tab displays its status directly below the view selector.

Current round uses `lineup_current_groups()` to select matches from the saved league calendar. A group opens when its first dated fixture reports play. It remains current between a finished match and a later scheduled match in the same group. Suspended and undated fixtures cannot keep it open. The shared date-group calculation separates fixtures around an intervening complete matchday. For Current round it also separates kickoffs at least seven days apart. A later group opens on its own evidence of play. Overlapping active matchdays can be selected individually. The match list shows the selected group, while the pitch and manual substitution checks use the original round ID.

The official client's round-lineup parser preserves `bench.enabled`, `bench.change`, `bench.mode`, `bench.multiposition`, `players[].locked`, `role`, `role2`, and original zero-based positions. Its ordinary starter-click handler checks the enabled round bench. The separate change option also appears in the client. One captured running round has `enabled=true` and `change=false`. This action always checks the fixture status and kickoff of both players. The additive fields use the existing scoped round-lineup evidence and worker persistence. Older observations can still render the pitch. Missing fixture or permission evidence prevents selection until acquisition supplies it.

`live_sub_preflight()` uses the active account's championship membership, the effective `/1/userteam/roundlineup` with `query.round`, and `/1/match/list` with `query.roundId`. The match list must identify the same round ID and number. Club IDs match the players to fixtures. Kickoff, match status, observed minutes, bench membership, slot occupants and position eligibility are checked before submission. The interactive transport guard checks the deadline and session again when a connection becomes available.

The official client's `bmf` sends one authenticated `POST /2/userteam/makesubstitution` with `championshipId`, `userteamId`, `roundId`, `inPlayer: {index, id}` and `outPlayer: {index, id}`. The incoming index identifies a bench slot and the outgoing index identifies a field slot. A fresh read of both slots verifies the outcome. A failed readback exposes a read-only verification action. The verified observation enters the acknowledged database queue. A storage retry reuses its original timestamp and payload. The two screens share in-flight state and the latest readback for the exact account, competition, championship, team, season, scoring context and round.

The public bundle inspected on 2026-11-26 has SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`. Local captures corroborate the lineup and match-list reads. Synthetic transports exercised the write contract and reconciliation. [Official web client](https://app.futmondo.com/main.dart.js) · [Manual coach and kickoff rules](https://help.futmondo.com/article/158-entrenador-manual)

## Announced club starting elevens

On both owned current-round pitches, a 🔒 on a starter or substitute means the scheduled kickoff has arrived or the fixture is reported underway or finished. Unknown eligibility suppresses the swap control and leaves the portrait unmarked. Fantasy starters and substitutes with a saved club verdict show its badge. A checkmark means the player starts for the real club, a chair means the club named the player on its bench, a cross means the saved verdict excludes them from the XI, and a question mark means the player is unconfirmed and the fixture can be checked now. Unconfirmed players have no XI badge before the check window, during a cooldown, after kickoff or once the checks are exhausted. On an open pitch, the badge appears automatically at the first-check or retry deadline. Tap the badge to read its meaning, fixture, source observation time and applicable check timing. Opening the native browser popover reads the data already rendered for that player. These badges reflect the captured team sheet and can differ from a later warm-up change. The user still selects and confirms a substitute and both kickoff guards run on the official Futmondo preflight.

Within 90 minutes of kickoff, either pitch offers one club XI control per fixture involving a fantasy starter or substitute. On desktop, open **Alineación → Jornada actual** and look above the pitch for **Comprobar los onces titulares**. This control shows club selection badges on fantasy players. `live_sub_xi_controls()` labels each available button **Check starting lineups** and spells out the home and away club names underneath, alongside any available crests. While waiting, the fixture shows **Lineup check opens in** with a minutes-and-seconds countdown. An exhausted fixture reads **No more lineup checks before kickoff**. The existing browser clock updates the countdown locally. The server enables the manual action at the deadline. The app revalidates the selected round, fixture, club, time and session before asking Supabase to queue a single check. If the announcement or a player match is still unresolved, one manual retry opens in the final 30 minutes, at least 15 minutes after the first check. Both screens share this limit. After the second attempt, the fixture stays visible until kickoff. Browsing, login, kickoff timers and worker discovery perform no provider acquisition.

The server-only `worker_request_club_lineup` RPC deduplicates requests, validates account membership and wakes the normal factual worker. `worker_take_club_lineup` consumes the three-minute request under the current job lease. Python binds that permit to the exact round, fixture and kickoff and spends it once. A database trigger parks the job at an infinite deadline outside an outstanding request, including jobs registered by the earlier automatic implementation. The R handler reuses the scoped calendar, championship catalog, saved player profiles and previous confirmed sheets. It checks only the requested fixture and stores its source observation time, team-sheet evidence, unresolved IDs and mappings. Confirmed match observations are retained for seven days on subsequent checks. Club squads are reused for seven days. Public provider responses are stored separately for reuse across accounts, worker lanes and restarts. Private fantasy mappings stay within the account and championship.

The Python adapter in `worker/striker.py` sends read-only REST requests to `https://mcp.strikerapi.com/v1/` with the server credential in `x-api-key`. With the selected competition’s `league` value, `list_games` returns matches by UTC date and `get_lineups` accepts the matched `game_id`. The worker verifies the kickoff and both teams on the returned game. A pre-match announcement requires `source=live`, both club IDs and eleven distinct starters per side. Before publication the provider returns an empty lineup with a note and charges zero for that endpoint. The app records the check as pending. Its per-fixture attempt is consumed. A separately required fixture-date lookup can still cost two credits. `starting_xi`, `substitutes_used` and `unused_substitutes` carry stable player IDs. `get_squad` supplies the season, registered club roster, names, shirt numbers and birth dates used to identify omissions. [Provider tool contract](https://mcp.strikerapi.com/v1/tools) · [Lineups](https://strikerapi.com/docs/get-lineups) · [Club squads](https://strikerapi.com/docs/get-squad) · [Timing and usage rights](https://strikerapi.com/docs/timing-and-rights)

Names are normalized for case, accents and punctuation within the matched club. A unique multiword name or full-name slug can establish the first link. A single name or an ambiguous match needs corroboration from a birth date or shirt number. An exact known birth date takes precedence over the shirt, and a conflicting known birth date rules out the candidate. The worker rejects two local players mapping to the same provider ID. Later checks reuse the verified player ID within the club and season. Up to three already-synced Futmondo full profiles per fixture and pass can resolve missing evidence. Ambiguous players, incomplete sheets, transport errors and exhausted credits each keep their uncertainty on the pitch.

The database counts a fixture check when the worker consumes the request. The account, source competition, match ID and kickoff identify it across fantasy leagues and logins. An expired, unconsumed request can be submitted again. A persisted match observation includes the consumed check count and earliest retry time. A rejected tap also returns that deadline to the active session.

On a cache miss, the worker reserves the endpoint's published credit cost in the shared database before sending HTTP. The rolling window covers 744 hours and caps the app at 500 credits even when several workers share the key. A fresh match can require 2 credits for the date, 5 for both lineups and 2 per missing squad. A saved team sheet and squad can be replayed after a restart. A valid `X-Credits-Used` header adjusts the reservation when the actual charge differs. An explicit empty lineup in a successful response releases the five-credit reservation if the charge header is absent. An uncertain charge retains the full reservation. A failed adjustment is retried before the next paid read while the worker is running. [Provider pricing](https://strikerapi.com/pricing)

The captured Futmondo `POST /2/league/list` response lists the source competition’s `_id`, `name`, `slug`, sport and country. The official client requests this catalog with an empty query. On 2026-11-26 the captured catalog and the provider’s published coverage agreed on three mappings. The app and worker load these mappings from `www/club-lineup-leagues.json` on startup. SQL verifies the competition against the account’s membership and the supported IDs before creating a permit.

| Futmondo catalog entry | Source competition ID | StrikerAPI league |
| --- | --- | --- |
| Liga EA Sports (ES) | `504e4f584d8bec9a67000079` | `laliga` |
| Premier League (GB) | `51c96d15e67621cf7000000d` | `soccer` |
| Serie A (IT) | `51ad1f8f52c92e260f00000a` | `seriea` |

Liga Hypermotion, Futmondo Superliga and unknown IDs have no verified mapping. Their pitches omit the check button. All external fixture, team-sheet and squad reads carry the selected provider league, including in their cache keys. [Official Futmondo client](https://app.futmondo.com/main.dart.js) · [StrikerAPI league parameters](https://strikerapi.com/docs/get-lineups) · [Premier League coverage](https://strikerapi.com/) · [Serie A coverage](https://strikerapi.com/serie-a)

### Shared provider responses

A manual tap uses the same UI and returns the original observation time whether the response comes from StrikerAPI or storage. Each user's button still requires an eligible fixture and a single-use permit. The service-role table `striker_public_responses` stores the public response data, provider league, endpoint, lookup key, observation time, completeness and expiry. Fantasy lineups, identity matches and credentials stay outside this table.

| Endpoint | Shared lookup within the provider league | Freshness |
| --- | --- | --- |
| `list_games` | UTC match date | A complete nonempty list is valid for 24 hours or through the end of the requested UTC day, whichever is later. An empty list is valid for two minutes. |
| `get_lineups` | Provider game ID | A validated live XI is valid for three hours. An unpublished XI is valid for two minutes. |
| `get_squad` | Provider club ID and fixture season | A verified full roster is valid for seven days. |

A local memory miss calls `worker_claim_striker_response`. A valid database hit returns immediately and uses zero credits. Only a miss can claim a 25-second acquisition lease and reserve credits in the same transaction. A concurrent worker waits briefly for the first reader to publish. `worker_save_striker_response` acknowledges one reservation, accepts a repeated write for the same result and rejects superseded writers. The worker retries an unacknowledged save with its original response before another acquisition. A timed-out request can leave its credit reservation intact. A failed provider read is never served as a successful response. [Fixture-date endpoint](https://strikerapi.com/docs/list-games) · [Provider storage terms](https://strikerapi.com/docs/timing-and-rights)

## Drafting between editable rounds (2026-11-27)

After the previous deadline passes, Optimize can prepare the full XI and bench for the next round with a published opening fixture. `lineup_fixture_draft_round()` checks the existing scoped fixture observation, round identity and kickoff. It accepts a calendar with other games still undated. A later group of an already-started round requires the official reopening marker. The draft compares clause departures and optional arrivals to the first scheduled kickoff and uses the selected completed rounds for scoring.

Manual Save and schedule confirmation require an editable round from the existing target resolver and retain their live submission checks. When that round and deadline match the draft, the selections stay on the pitch. An active editor checks the calendar again at the next known kickoff or deadline. If neither an editable deadline nor a published opening kickoff is available, the Optimize click settles with an explanation.

The Docker build records the lineup module and fixture helper hashes in the public `release-info.json` for rollout verification.

## Current round match cards · 2026-11-28

Current round displays match cards below the official pitch. The round selector controls both the pitch and the list, including when several rounds are in progress. Each card opens the existing match details. Switching rounds closes the previous match. The cards use the scoped, database-backed calendar and retain its completeness and freshness notices.

## Live and final match results · 2026-11-28

Both Lineup views show home and away goals on the fixture card and in its dialog. On Upcoming lineup, the Match results selector opens earlier rounds of the same season. An open dialog follows the latest saved observation for the selected fixture. A final takes precedence over a live observation. For two observations of the same phase, the newer complete score pair wins. Upcoming games keep “vs”. A scoreless draw requires two published zeroes and evidence of play or finality.

The official calendar request is an authenticated POST to `/2/league/matches` with `query.leagueId` set to the source competition ID. The client’s `cwe`, `ces` and `Ij` parse `answer.rounds[].matches[]`. Its calendar card passes `h.score`, `a.score`, `info.min` and `st` to the score renderer. The local match-detail capture corroborates the side score pair for a finished fixture. The November 28 stored calendar also contained the live phase `First Half`. Bundle SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`. [Official client](https://app.futmondo.com/main.dart.js)

`league_fixture_matches()` version 3 adds `home_score`, `away_score` and `minute` to the existing scoped database calendar. Empty fields remain unknown. Earlier snapshot formats remain readable and the factual worker upgrades them on acquisition. `lineup_fixture_result()` uses these fields independently of the player-points job. An open dialog can also use a matching saved detail. Selecting a past round or opening a card requires no Futmondo request.

`league_fixture_score_check()` identifies the next kickoff or a two-minute check during the first four hours after an unfinished fixture’s kickoff. The worker shortens the calendar’s validity and advances its own due time only when earlier than the normal sweep. Final fixtures leave the accelerated schedule. Worker availability, queue delay and Futmondo’s publication time determine when a change reaches the screen.

## Checking an individual match · 2026-11-28

Opening a current or past fixture after kickoff requests a check. The scoreboard keeps the last published score and minute visible, with the kickoff and score observation times below. The two lists show points by club and scoring mode. **Update now** checks the selected match directly in the interactive HTTP lane. The footer stays visible as the lists scroll. A future fixture shows its kickoff and waits until kickoff to acquire details. The reported phase still determines whether a zero score can be shown.

`lineup_match_check()` reuses complete fresh worker details or reads the indexed private match record. When a source check is due, `lineup_match_fetch()` sends the same read observed in the official client, with an empty JSON object in the request's `answer` field. A manual update skips the freshness check. The callback validates the fixture, renders the returned points and score, then saves asynchronously. Duplicate clicks during a pending request share the check. Closing the dialog or changing the selected context prevents a late result from updating the screen. A failed save offers **Retry save** for the displayed observation.

`lineup_match_store()` addresses a single row in `lineup_match_details` by account, championship, competition, season, scoring version, round and match. The payload includes both club IDs, kickoff, source update time, observation time and completeness. The database keeps the newer observation on concurrent writes. Complete live data is fresh for 30 seconds. Partial foreground responses can be reused for 15 seconds. Complete finals are fresh for six hours, or a year when observed at least 48 hours after kickoff. Explicit updates remain available throughout.

## Player badges and saved Elche identities · 2026-11-28

`live_sub_xi_badge()` renders the same player status in Lineup and the owned Classification pitch. `round_lineup_pitch_ui()` accepts an optional bench control so the fantasy substitutes can show the same saved verdicts as the starters. An empty slot has no badge.

`club_xi_restore_links()` reconciles the two verified Futmondo and Striker player ID pairs for Elche. It requires a confirmed saved sheet, the matching club on the proper fixture side and exactly one matching provider row on that side. The row determines the verdict and the original observation time is retained. Existing snapshots can be replayed after deployment, and subsequent acquisitions persist the reconciled result. The November 28 sheet for match 401882793 lists Roy Revivo (3) and Víctor Chust (23) as starters against Atlético. [Revivo’s club profile](https://www.elchecf.es/es/jugadores/roy-revivo) · [Chust’s club profile](https://www.elchecf.es/es/jugadores/v-chust) · [Confirmed team sheet](https://www.comuniate.com/noticias/39397/alineaciones-confirmadas-del-elche-atletico-de-la-jornada-14)

## Player rows in live and finished matches · 2026-11-28

Opening a fixture selects the championship’s recorded scoring mode and custom weights. The selector falls back to the matching official lineup settings when needed. A comparison lasts for that opening. Missing scores in a configured mode display as a dash. Player order starts with the club lineup and can switch to highest or lowest points within each club. Unpublished points sort last in both directions.

Each player shows the match club’s crest when available. **Your XI** and **Your bench** use player IDs from the user team’s official lineup for that round, including effective substitutions. **Sub** describes participation for the real club. A player outside the recorded fantasy XI and four bench slots has no round-selection badge. The pitch and dialog share the same scoped saved round lineup, worker observation and manual readback.

The captured authenticated `POST /2/match/fetchmatch` takes `query.matchId` and supplies individual match statistics at `answer.match.{h,a}.ps[].s.data`. The official client’s `yN` passes the match to `agd`; its `R2` statistics parser maps the provider fields. The public client was checked on November 28 and has the same SHA-256 recorded above. `lineup_match_player_stats()` retains supported numeric and boolean observations, including zero and false. Native player disclosures show the labeled values. The row shows icons for reported goals, assists, own goals, cards, saves and penalty outcomes, with counts for repeated events. [Official client](https://app.futmondo.com/main.dart.js)

Statistics travel with the existing match observation. Older stored results can display during the first statistics-capable refresh. Successful refreshes use the existing durable write and expiry rules. Sorting and expanding players require no source requests. Each club shares one crest URL, and the browser builds statistics rows only when a player is expanded.


## Pre-kickoff substitution eligibility · 2026-12-02

The owner captured a successful official substitution of Koke for Ilaix Moriba in round 23 before Barcelona–Atlético kicked off. The match read reported `st="Not Started"`, `info.min=0`, and `info.date="2026-12-02T20:30:00.000Z"` at 19:40 UTC. The saved round lineup had Koke's `locked=true` at 19:38 UTC. The official `POST /2/userteam/makesubstitution` returned `answer.code="api.general.ok"`; the subsequent `POST /1/userteam/roundlineup` placed Koke at field position 1 with `changed=true` and still `locked=true`. Thus this flag alone cannot mean that a manual substitution is forbidden. Authentication headers and private captures are not included here or in fixtures.

The [official client](https://app.futmondo.com/main.dart.js), inspected again on 2026-12-02, has SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`. `qt` maps `locked` to `dl.fy`. The ordinary round starter handler `aDc.NT` checks the enabled bench, starter membership, round state and nonempty bench; `a8k.p` lists the bench without filtering on `locked`. Its confirmation calls `aM8` → `S_`/`bmf` → the substitution endpoint. The [official manual-coach guide](https://help.futmondo.com/article/158-entrenador-manual), checked the same day, specifies both players' official kickoffs as the cutoff. Client inspection alone would not prove server acceptance; the owner's successful request and readback provide that evidence.

`live_sub_options()` now derives the displayed lock and eligibility from each player's uniquely matched fixture, kickoff and status. It preserves the raw source flag in persisted observations but neither true nor absent `locked` vetoes a verified pre-kickoff pair. Unknown/missing/conflicting fixtures, unknown status, missing permissions, role incompatibility and closed rounds still prevent selection. The live preflight uses the same rule for both players; ownership, competition, pair identity, dispatch deadline, explicit confirmation, single submission and uncertain-response reconciliation remain enforced.

This is a correction to the existing manual action, with no new API reads, database writes, cache invalidations, timers or dependencies. Existing durable round-lineup and calendar observations are reused; kickoff continues to invalidate the pitch at the existing deadline. Offline coverage uses synthetic identities and captures only the evidenced field semantics, not the private response. Production deployment is separate from local verification.

## Match statistics and live player scores · 2026-12-02

The match dialog reads each club’s allowlisted `ts.<field>.total` under `answer.match.h` and `answer.match.a`. The parser adds `club_totals.home` and `club_totals.away` to the existing scoped snapshot. Numeric strings become numbers, blank totals remain unknown and source zeroes survive. The table compares passing, shots, corners, offsides, fouls, saves and cards. Possession is also drawn as a stacked bar when both shares form a valid percentage split. Older snapshots remain readable. The existing worker revisits eligible legacy results within its normal acquisition limit.

The official match model’s `Im` method uses the published `s.po` entries. Its media loop adds only matching weighted entries and its statistics lookup prefers the actual match role. The raw `s.media.ss` rating is distinct from a published fantasy score. LigaRadar now sums available configured entries for provisional match scores and preserves unknown when none are available. A separately shown component is labeled with its mode when the custom calculation cannot be established. A later complete publication replaces the provisional observation. [Official client](https://app.futmondo.com/main.dart.js)


## Combined page · 2026-12-02

Lineup now appears in the single **Lineup & standings** destination. My team includes current/past formations and Next round editing; Rounds and Overall retain their separate standings selections. See [combined-page behavior and interfaces](lineup_standings_module.md). Earlier descriptions of separate menu pages are superseded by this navigation contract.

## League-wide formation unlocks (2026-12-11)

`lineup_available_formations()` uses the Boolean `answer.configuration.aes` from `POST /5/strategy/availables`. If that field is absent or null, it uses `answer.configuration.aes` from `POST /1/userteam/information` with `type: "market"`. Both reads use the existing authenticated envelope and scope `championshipId` and `userteamId` to the active fantasy league and team. An explicit `false` in the strategy response takes precedence. Standard formations, individually bought formations and the current formation retain their existing eligibility. The same normalization feeds the selector and explicit save preflight.

The official web bundle inspected on 2026-12-11 (SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`) passes the strategy response through `cAt`, which parses `strategies[].st`, `strategies[].pro`, `bought[].st` and `configuration`. The shared `uN` parser reads the short `aes` field used by the formation selector. The admin editor writes `allowExtraStrategies` in its update data. Local team-information captures corroborate the Boolean `configuration.aes` read field. The strategy-response mapping is based on the public client and offline fixtures. [Official Futmondo client](https://app.futmondo.com/main.dart.js)

The existing worker replay reads the same four stored responses. The normalized allowed list is saved in `team_lineup_snapshots` with its existing account, league, team, round, season and scoring scope and the original source clocks. Previously produced lists are recomputed on the existing refresh path or after their normal expiry.

## Lineup editor language · 2026-12-11

Coach status, the round and deadline, save validation, the XI points summary and pitch labels in the editor use the shared browser catalogue. The points summary uses Spanish singular and plural forms and locale-aware numeric formatting. The deadline retains the account-local time and source round number. A stale draft can contain players who left the squad. The captain selector uses starters still in the editor roster, and the save warning identifies the stale selection without changing the draft.

## Position and player status on the upcoming pitch · 2026-12-11

Manual opening-round edits and explicit saves allow a player in any starting slot. A warning triangle stays on each affected player after a selection or swap. `lineup_starter_fit()` compares the assigned slot with the roster's primary role and secondary role when the round has multiposition. The XI total uses the official zero for a confirmed mismatch and withholds the total if a selected starter's role eligibility is unknown. The player's historical average remains available separately. Bench slots accept every role. Formation changes, Optimize and scheduled-save preflights still use their existing role-matching logic. Reopening rules still require a matching position for a replacement, and in-round substitutions retain their separate checks.

Each occupied editor tile has a status button that shows the player's full name and explanation on hover, keyboard focus or tap. It combines position and source status when both apply. Injuries, long-term injuries, red cards, two yellows, doubts, suspensions and unconfirmed availability have distinct explanations. A clear check describes a ready starter in their assigned position or a ready substitute. The status uses persisted squad fields and the existing source icons. A two-yellow display reports the source status without inferring a future suspension. A pending departure continues to appear on the affected player. Former squad members in a stale saved XI can be replaced individually. Those slots stay invalid for saving until replaced.

The public client was inspected on December 11 (bundle SHA-256 `08202076259d1678c7557478771d3aa38b5099f42044630569c704fdb7a7cd1c`). The opening round still uses the existing authenticated `POST /5/userteam/multichanges` envelope. The player ID and zero-based slot identify the move, including an out-of-position selection. The readback remains the confirmation of the player's slot. The officially documented zero and reopening rules were used for offline fixtures. An authenticated out-of-position submission was outside verification. [Official client](https://app.futmondo.com/main.dart.js) · [Out-of-position rule](https://help.futmondo.com/article/93-puedo-poner-un-jugador-fuera-de-su-posicion) · [Multiposition rules](https://help.futmondo.com/article/161-que-es-la-multiposicion-de-jugadores-y-como-puedo-activarlo) · [Reopened round rules](https://help.futmondo.com/article/228-procedimiento-en-partidos-aplazados)
