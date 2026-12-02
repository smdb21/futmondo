# Information and error disclosures

## Independent balance summary and squad capacity — 2026-11-16

This supersedes the combined `round_countdown` placement described below. The root
`account_finance_summary` is the first content output on Today's market, My Team
and Players. One boolean `account_finance_visible` projection owns visibility and
keeps the same **Balance summary** shell mounted between those pages. The shell
reads no league, schedule, financial or transfer resource and is unsuspended so
an initially empty/hidden output cannot prevent its first display.

Independent child outputs own `round_countdown` (schedule only),
`round_finance_amounts`, `account_squad`, `round_clause_pending` and
`round_finance_status`. Static pending markup includes all financial and squad
labels. Context validation produces Loading; settled financial projection errors
produce Unavailable while the independent status retains their diagnostic.
`round_finance_amounts_UI(finance=NULL)` formats the existing ledger without
changing amounts, signed cash, commitments, reservations or preflight rules.
A NULL card means pending; an empty card means unavailable. Known source amounts
remain displayed while other reads are pending/failed. When the offer count and
amount are both zero, the financial row shows only **Balance** and **Can spend**.

The `.fm-summary-output` marker excludes the shell and factual child outputs from
error-disclosure adoption and pending-marker hiding. Only their actual information
details enter the existing page information panel. Pending schedule/purchase
outputs cannot hide the amounts, counts, heading or shell. Mobile uses two amount
columns below 768px and one below 360px. Desktop gives each visible amount an equal column. The box is at the top
of content, with no dismiss control or additional sticky behavior.

`account_squad_display(roster_state, transfers, team_state, active_offers,
reserved_slots)` projects existing observations through `team_effective_squad_count()`
and `effective_squad_count()`: actual ownership, effective ownership after observed
arrivals/departures, the configured `maxPlayersInRoster`, and offer reservations.
The purchase-capacity sentence reports the configured limit less effective ownership,
active offers and unreconciled purchase reservations. When either consumes capacity, the summary displays its slot count. The scheduled purchase disclosure
appears for pending jobs or unavailable job data. **No squad slots free for new offers.**
appears when effective ownership alone reaches the known limit, or when known
effective ownership plus offer and purchase holds reaches it.
Unknown evidence cannot become zero, a fabricated limit or permission to buy.
Existing-offer edits and final manual-action preflights retain their rules.
`account_squad_UI(state=NULL)` renders those counts and explanation; the separate
`account_squad_checked` output updates source times without repainting the card.

The existing root roster/transaction readers and bounded two-summary transfer
queue now serve all three summary pages as well as Lineup. Today/Players entry
can demand these existing prerequisites earlier; moving to My Team/Lineup reuses
the same source and queue. Successful reusable source observations continue to
use the existing account/league/season/scoring-isolated durable database stores,
original source deadlines and completeness metadata. Failed writes remain
retryable; memory is only a bounded accelerator. No derived count store, schema,
package, environment variable, timer, background collection or transaction is added.

## Title-free notes — 2026-11-16

All page and dialog information panels display each note's original message
without an added source heading. The shared browser registry no longer infers
headings from output IDs or section titles, creates label elements, or retains
label references. Explicit `fm_info(source=...)` metadata remains available as a
non-visible `data-fm-info-source` attribute; it does not render a title.

Reviewed all shared note producers: balance/offer clocks, background sync, coach,
transfers, roster/capacity, history/charts, standings/lineups, awards, preferences,
login and administration. Their self-contained messages retain source timestamps,
coverage and actionable errors. Descriptive field labels within message content
(for example the per-team update-time list) still supply necessary context.
Separators, error colors, native keyboard access, Retry binding, source-output
identity, context reset and empty/pending suppression retain their contracts.
This reduces presentation only; it adds no capability or login-tier entry.

## Coach control and account summary placement — 2026-11-15 Pacific

The original Today layout grouped the coach checkbox and `coach_status` output in
`.fm-coach-control`. A two-column CSS grid places the information trigger beside
the checkbox label; expanded details span the next row. Native disclosure
keyboard behavior, pending/empty suppression and coach hiring checks are unchanged. The group moved to Lineup on 2026-11-24, where the status appears in the page information panel.

The root `round_countdown` output is the first content output, above startup
and preference notices and each page body. Its existing server visibility rule
shows the account/selected-league finances on Today's market, My Team and Players.
The redundant client conditional wrapper is removed. Balance, active offers,
after-offers balance and spending allowance remain immediately visible; only
source/error details use a disclosure. The root browser fixture
reproduced the output retaining `fm-info-waiting` after Shiny removed its typed
pending error class. The observer now clears the leftover marker on recovery,
and CSS hides an output only while that marker and its actual pending error
class both exist. Success can paint immediately without waiting for observer
delivery; a leftover marker cannot hide/suspend the recovered summary. Real
settled failures and empty/pending icon suppression retain their behavior.

Both changes present existing capabilities. Account/league isolation, durable
successful API observation reuse, original source/freshness/completeness metadata,
and manual-action eligibility remain unchanged. No API/database request, timer,
persistence schema, dependency or environment setting is added. The fixed grid
and existing wrapping finance row remain bounded on mobile.


## Empty and pending visibility — 2026-11-14 Pacific

`fm_info(..., error=FALSE, class=NULL, pending=FALSE)` now returns `NULL` for explicit pending states and recursively empty content (including empty nested tags/lists/whitespace). `fm_info_content(x)` distinguishes meaningful content from dynamic Shiny text/HTML placeholders. Dynamic disclosures start with `fm-info-empty`, so an empty information icon cannot paint before its output binds. The client reveals them only after their nested output values settle and the body has content, and hides them again when emptied or recalculating. Confirmed failures retain red disclosures and Retry actions. The red departure legend is replaced by a native tooltip on affected player names, preserving the club tooltip and updating when departure metadata changes. All selectable player/rival tables hide Reactable’s `.selection` column while retaining the selection model, row clicks and card navigation. Player-card headers omit the redundant Market: prefix. These are presentation changes to existing facts and controls, with no new data capability. No error text is guessed to be loading.

Pending reads use the existing explicit `fm-loading` validation class in the factual adapter and worker provider. Notification refresh preserves that pending condition instead of setting a false failure. My Team, header, Today, player cards/history, standings/lineups, awards, Rivals, Login and Admin pass explicit pending flags. Saving/transaction preflights and factual availability remain unchanged. Existing loading visuals continue to show progress; pending information icons are omitted.

The screenshot’s empty transfer box came from an unpopulated nested source-clock output. The incoming/outgoing/offer clocks, header finance clock and worker status text now use `suspendWhenHidden=FALSE`: they format already-loaded shared state even inside a closed/hidden disclosure. This breaks the hidden-output visibility deadlock without acquiring data. Their existing resource projections still prevent metadata-only whole-panel replacement. Values arriving before their DOM node binds are handled safely.

`www/info-disclosures.js` watches inserted/changed local subtrees, character data and pending classes, deduplicating affected panels with a temporary Set. An output-element WeakSet tracks settled bindings; the existing WeakMap preserves open panels across UI replacement. There is no polling or full-document scan per clock update. Only read-only metadata text is unsuspended, adding bounded changed-value WebSocket delivery; no HTTP/API/database request or cache/persistence policy changes. CSS hides empty/pending/recalculating panels before paint, including inline transfer icons.

Passed focused empty/pending/ready/failure and notification transition tests, existing disclosure/offer/transfer and worker-stability checks, six Chromium layouts (320/390/1440px, light/dark), and the offline lifecycle harness. Browser tests cover filling/clearing hidden information, delayed success/error, keyboard toggles, retained open panels, no overflow and zero source/database I/O. Measured 1,000 nested renders at 0.200s, browser heartbeats 61–62ms and mutation gaps 10ms. Production hosted acceptance remains separate; no dependencies, environment variables or schema changes.

Data availability, query/source explanations, database/cache status, update times,
settled diagnostics and calculation coverage appear behind a small round `i`.
Panels start collapsed and expand in place on click, Enter or Space. A red icon
identifies confirmed errors; ordinary information uses the muted theme color. Waiting and empty information icons remain hidden.
The accessible names are `Information` and `Error details`.

This is presentation only. Known figures and football facts remain visible;
missing values remain missing. Original source clocks, completeness, persistence
acknowledgements, context isolation and preflight/action checks are unchanged.
An error does not become a successful operation when its explanation is
collapsed. Explicit Retry controls remain inside the corresponding disclosure.
Consent and transaction-confirmation controls retain their existing behavior. Failed market bids and direct-owner offers are an explicit exception: `.fm-offer-error` notifications keep their full message visible until dismissed, including when Shiny reuses a previously compact notification ID. These actionable submission failures do not require opening an information icon.

## Interfaces and coverage

- `fm_info(..., error = FALSE, class = NULL, pending = FALSE)` in `data_contracts.R` returns a
  native closed `details` element with a round summary icon and an escaped/tagged
  content body, or `NULL` for empty content. It introduces no Shiny input, timer,
  network call or stored preference. Put block content in the body; do not nest
  the helper under a paragraph or inline text tag.
- `www/custom_style.css` provides the compact trigger, keyboard focus, theme-aware
  red state and wrapping for long diagnostics on phones. `ui.R` loads
  `www/info-disclosures.js`; its new asset is listed in the deployment manifest.
- The JavaScript handles Shiny-generated error/warning notifications and output
  validation errors, which do not pass through an R UI helper. It moves existing
  content into a disclosure rather than discarding or reinterpreting it. Notification
  dismissal keeps its own touch target; Shiny's generated `Error:` prefix is
  suppressed only when the red disclosure is present. Explicit
  `errorClass = "fm-loading"` validation remains hidden while waiting. Only inserted subtrees
  and changed notification/error containers are inspected; class changes catch
  severity added after asynchronous insertion, with no polling or text matching.
- Open panels survive replacement of their containing Shiny HTML output through
  an element-keyed `WeakMap`. Independently rendered source-clock text stays
  inside the existing panel. Opening a panel can resume an existing hidden Shiny
  output, but does not request refresh or initiate source acquisition.
- The header retains its numerical amounts; the former cached/unverified suffixes,
  financial status explanation and source clocks share a disclosure. Worker
  status projects an explicit `error` flag separately from message and timestamp,
  so successful timestamp changes do not replace its panel.
- Today, My Team, player tables/cards, Lineup, Rivals, Classification, Round Awards,
  Plots, Notifications, Login, preference feedback and Admin use the same helper.
  Access-setting polling notes and official-lineup provenance/legend are included.
- `rivals_status_message(message, loading = FALSE, error = FALSE, details = NULL)`
  displays pending progress inline above the standings, including the first page load.
  Settled status, errors and source details use the page information panel.
  `rivals_update_details(rows, timezone = "UTC")`
  displays per-team source times in that full-width panel; the former timestamp
  table column is hidden rather than forcing expanded text into a narrow cell.
- `plots_empty(message, error = TRUE)` attaches `fm_info` to its plot result.
  One reactive plot result feeds the plot and adjacent status output, avoiding
  duplicate reads/builds. `player_trend_information(history, player,
  matches = data.frame())` moves player-chart diagnostics out of Plotly annotations
  while preserving traces, signed points, axes and source/round associations.
- Lineup notice severity is tracked explicitly beside its existing message. Save
  eligibility, departure checks, final preflight, readback and uncertain-result
  reconciliation remain unchanged.

## Persistence and performance

No new API result or cache is introduced. Successful factual observations still
use the existing durable database persistence/reuse contracts across sessions and
restarts, with their original context, source times, freshness and completeness.
Failed writes remain retryable. Bounded process caches remain accelerators.

Native toggles need no server-side action. Source clocks remain separate outputs;
plot/status consumers share computed results. The browser observer has no timer,
retains no growing list of elements and never rescans the document on a normal
clock update. Rendering adds small markup wrappers and reduces default visible
text and chart margins. No dependency, environment variable, schema change,
worker schedule or rate change is required.

The focused R fixtures cover concealed diagnostics, real offer links, unknown
values, neutral loading, red failures and shared plot reads. The browser fixture
uses production CSS/JavaScript with synthetic data and blocked backend I/O. See
`data_review_results.md` for executed checks, timings and remaining limits.


## LigaRadar branding

All app-owned headings, buttons, source labels, notices and errors use LigaRadar.
The login notice remains: “Log in with your Futmondo account to authenticate
directly with the official Futmondo server.” API hosts, source identifiers,
authentication fields, browser preference keys and stored provenance retain their
existing contracts. User-supplied team/player names remain source data. Legacy
labels without identity use exact brand-alias matching in the view only.

`offer_bidder_label(name=NULL, source=NULL, bidder_id=NULL)` renders current and
previously saved system offers as LigaRadar without editing their canonical
`bid_user`, bid IDs or source. Player-card banners/confirmations and shared-table
tooltips reuse it; explicit rival identity and unknown bidders stay intact.
Notifications label the existing Futmondo filter option and source as LigaRadar
while keeping its submitted value. `rivals_cash_history_rows()` projects saved
system-counterparty labels in its view only; the shared accounting ledger and
balances remain unchanged. Existing saved observations require no migration or
refetch. No new dependencies, configuration, requests, timers or persistence.

## Consolidated page and dialog panels — 2026-11-15

`fm_info_page_UI(title, ...)` renders one stable native information disclosure
beside the page heading and removes a matching former `h2` while preserving
HTML dependencies and tag-list classes. All eleven application pages use it.
Expanded details span the available width below the heading. Dialogs acquire
one panel beside their existing title when they contain passive information;
untitled player dialogs receive a Player details heading. Inline player views
contribute to their enclosing page. Empty panels remain hidden.

`fm_info(..., source=NULL, inline=FALSE)` retains optional non-visible source
metadata. `inline=TRUE` returns visible status/alert text without an icon for
amount validation, lineup action failures and action-blocking preflights.
Pending and recursively empty content still returns `NULL`. The numerical
account summary, coach checkbox, factual rows, confirmations and official inbox
events remain visible. Shiny action-result notifications retain their full
message and dismissal button in the scoped application, including uncertain
transaction outcomes; they are not passive source entries.

The browser owns a bounded, page-local presentation registry in
`www/info-disclosures.js`. It adopts the **original** source disclosure elements
into the page/dialog panel and hides their individual summaries without adding
source headings. It never clones bound inputs, copies source HTML, or invents input IDs.
Origin markers retain ownership; explicit `source` metadata remains on each
original element. Global statuses are
shown on the active page; page entries and dialog entries remain separate.
Failed sources color the aggregate icon red, with only failed messages red.
Healthy text and explicitly neutral finance/worker timestamps use the normal
text color. Confirmed nested output failures also set aggregate severity;
pending/empty entries cannot suppress healthy entries. Error recovery clears
aggregate severity when no failures remain.

Before Shiny replaces or unbinds an owning output, `shiny:value`, `shiny:error`
and `shiny:unbound` restore its source elements to their original binding
scope. Freshly rendered controls finish binding before adoption. Subtree
removal disposes orphaned adopted elements and their bindings. Registry maps
are pruned on removal, updates are coalesced with `requestAnimationFrame`, and
native toggles preserve the page's open state across source replacements.
Independent text outputs keep their existing identities and update without
replacing the source or page panel. No timer or normal-update document scan
is added. Standalone disclosures outside page/dialog scopes retain their
existing behavior.

Account/league changes increment the server's presentation-only
`session$userData$information_context_revision` and send `fm-information-reset`.
`fm_info` includes that revision in reactive source markup, ensuring even
identical successful metadata republishes after reset. The browser clears old
dynamic entries and dialog information immediately, closes panels, and retains
static page help. This counter contains no account data or credentials and
creates no factual cache, source request or persistence operation.

No API/database contract, dependency, environment variable, schema, worker rate
or acquisition policy changes. Existing successful factual observations retain
durable database persistence/reuse, original context, freshness/completeness
and source timestamps; failed persistence remains retryable. Performance and
executed checks are recorded in `data_review_results.md`. Hosted deployment
and authenticated production appearance are separate from local verification.
