# Players Table Module Documentation

## Latest-round average control

The Market and League Players tables share the translated label and round-count input. On phones, the label can use the full width of the table card content so it stays on one line when it fits. Longer translations wrap naturally.

## Sorting player columns

The shared table projection `players_table_sort_data()` converts availability, listing expiration, clause expiration and clause transfer dates to numeric instants. A date keeps its account-local label or countdown and missing dates sort last in either direction. Prices, bids, ratings, averages and counts use numeric values, including older rows that encode numbers as text. **In market** uses the listed asking price when available. **Latest 5** compares the first displayed score, then successive scores to break a tie, and keeps the original sequence visible and filterable. The widget uses a copy of the rows so player selection and manual actions retain their source data.

## Clause expiration countdown (2026-11-28)

Where player tables include **Clause Expiration**, `clause_expiration_column()` formats the saved `clause_date` against one timestamp per table render. A wait of at least 24 hours shows days and hours. Shorter waits show hours and minutes, minutes, or `<1m` in the final minute. An elapsed deadline shows **Expired**. A missing or unreadable deadline leaves the cell blank. Hovering over a dated cell reveals its day, month, year and time through seconds in the account’s display timezone. The table keeps the source value for sorting.

## Compact filter layout (2026-11-27)

The standard and squad layouts share one collapsible filter panel. Selectors and amount limits appear first, with validation beside the relevant amount. A divider separates these fields from the checkboxes and **Clear Filters**. The grid fits its container, including the narrower panel beside the squad breakdown. On phones the fields and options fit in pairs, with wrapping labels and 40 px checkbox targets.

## Real Club filter (2026-11-23)

The shared player table’s **Clubs** dropdown lists the clubs represented in the loaded market, catalog or roster, ordered by club name. Each available crest appears in the option and beside the selected club. **All clubs** is the default and includes players whose club is unknown. The selected club combines with the fantasy **Team Owner** and other filters. **Clear Filters** resets the club. A changed league or team context clears the selection. Ordinary snapshot updates preserve a club that remains available.

`players_table_clubs()` projects club keys and choices from the existing unfiltered player snapshot. It uses the real `teamId` when present, accepts the observed `team` name when there is no ID, and joins those forms only when the snapshot establishes an unambiguous name-to-ID mapping. It takes a usable `logo` from the matched club rows and leaves an option text-only if no observed crest is usable. The roster capture contains `teamId`, `team` and `logo`; market captures contain `team` and `logo`; catalog enrichment already joins the player’s `teamId` to `id`, `name` and `logo` from the real-club catalog. The filter uses these existing saved snapshots. It adds no acquisition, persistence or cache layer.

`players_table_club_filter_UI()` renders escaped names and lazy decorative crests in the single-selection control. Selecting or searching options does not rebuild the dropdown. The table applies a row mask to the loaded rows, and snapshot changes that leave club choices equal do not replace the control.

## Status beside player names (2026-11-22)

The Name cell shows Futmondo's reported injury, doubt, suspension or unavailability
with an icon, hover label and accessible name. The raw `status` field stays in the
display projection so a changed observation updates the cell. The Name column
still sorts and searches by the player's name. A missing, blank, `ok` or `fit`
status has no glyph. An unfamiliar nonempty status gets a question-mark icon
labeled **Status unconfirmed**. The separate Status column is hidden.

The existing authenticated JSON POST envelope uses `header.token`,
`header.userid`, `query` and an empty `answer`. Captured market responses from
`/1/market/players` carry the scalar `answer[].status` and use the fantasy
`championshipId`, `userteamId` and `type: "market"` query. Catalog responses from
`/5/league/championshipplayers` carry `answer.players[].status` and use fantasy
`championshipId`. The roster adapter reads `answer[].status` from
`/1/userteam/roster` with the fantasy `championshipId` and `userteamId`.
The market and catalog captures contain `ok`, `doubt`, `injured`, `injured2` and
`redcard`. These fields already pass through the existing parsers and persisted
worker observations. The formatter builds each distinct icon once per table
render from the observed scalar. See the [official comparison](feature_comparison.md).

On 2026-11-23, `player_status_icon()` switched regular injury to a solid red medical cross and distinguished red card, two yellow cards and generic suspension. `redcard` has one filled red card. `yellowcard` has two overlapping filled yellow cards, matching the official status asset. `suspended` has a gavel and its own label. The source status is displayed without inferring a match incident or suspension from the yellow-card icon. The formatter uses the existing status field and stylesheet for the player table, portrait, My Team and lineup views.

## Maximum clause input — 2026-11-22

In All Players, **Max Clause (M)** accepts a non-negative amount in millions, with a decimal point or comma and an optional `M` suffix. `players_table_clause_cap()` converts the amount to euros. The filter uses the same observed `clause_price` shown by the **Clause Price** column and includes the exact boundary. Blank input and **Clear Filters** remove the cap. Invalid input displays a correction prompt and withholds results until the amount is corrected or cleared. If **Clause within cash balance** is enabled, the lower of the supplied limit and the current **Balance** applies.

As of 2026-11-23, All Players passes the observed cash balance through `available_cash_RV`. It reads `answer.budget` from the same persisted `get_user_team_info()` observation as Balance summary. The source is the existing authenticated `POST /1/userteam/information` with the fantasy `championshipId`, `userteamId` and `type: "market"`. Captures contain both numeric `budget` and `maxBid` fields with distinct values. The cap uses raw cash before offers and reservations. Positive clauses at or below that amount qualify, so zero or negative cash yields no matches. A missing or stale balance shows an unavailable status and withholds matches. The filter is for browsing. The separate Market valuation filter and purchase preflights continue to use their existing financial contracts.

Changing the cap reuses the normalized player rows from the existing database-first catalog. Parsing is reactive to the cap text and the price comparison uses one row mask, including when both clause limits are enabled.

## Filter label icon placement — 2026-11-17

`players_table_filter_label(text, icon_name)` renders the visible text followed
by a space and its decorative `aria-hidden` icon. All shared filter labels use
this order in both table layouts, including optional own-team, funds and bid
filters. The Clear Filters button uses the same helper, so its eraser follows
the label too. Accessible text, input IDs, defaults, selection/debounce logic
and clearing behavior are unchanged.

This is a rendering-only change: no source/database requests, cache changes,
timers or new reactive work. Tests cover all 13 labels/actions and phone/desktop
geometry in both layouts and themes; see [review results](data_review_results.md).

## Own-team inclusion and effective squad count — 2026-11-14 Pacific

`players_table_UI(..., filter_by_own_team=FALSE)` and `players_table_Server(..., filter_by_own_team=FALSE)` opt into the **Include my team** checkbox. Only All Players in Championship enables it. It starts unchecked, excluding rows whose normalized `owner_team_id` matches the current explicit `user_team_id`. Checking it includes those rows alongside other owners; owner/position/active-clause/value and other filters still intersect. Missing owner identity stays unknown, not implicitly owned or free; a missing current team produces typed pending validation. Context changes compare the new immutable team identity, not display names. Clear Filters resets the checkbox off. Other tables retain their existing behavior.

The server's optional `effective_squad_source` function returns `list(count=<integer or NA>, status=<ok|observed|loading|unavailable>, detail=<tooltip>)`. When supplied, the position card groups **Total: N Players** and **Effective: N Players** beside each other, wrapping on narrow screens. The actual total and primary/secondary position counts continue to use the complete current roster, independently of filters. Complete empty rosters display zero; pending effective data says **Checking…**, and incomplete/error data says **Unavailable**. The effective badge's native tooltip explains current + bought awaiting arrival − leaving and the observed-data qualification. Tables without this source get no extra badge.

Both features project existing shared data. Filter changes operate on enriched in-session rows; they do not fetch catalog/history again or invalidate database observations. The effective count uses the existing persisted roster/transfer observations via My Team, with no new request, timer, database write or separately cached result. Successful reusable API results remain in the established context-isolated durable database stores; memory is only an accelerator.


This document describes the `Players_Table_Module.R` Shiny module, which renders a data table of players with filtering and position breakdown capabilities.

---

## 1. Overview

On Market, **Max Value (M)** caps the **Valuation** column using the player row's `value` in euros. The input is in millions, includes the exact boundary and starts blank. Listing prices and clause prices have their own fields (`price` and `clause_price`). The captured `POST /1/market/players` response in `app.futmondo.com.market.har` contains numeric `value` and `price` fields on all 163 rows. The existing worker snapshot preserves these fields for database-first browsing. Filtering runs over the already-enriched rows and does not refresh the source.

The Players Table Module provides two exported functions:
* `players_table_UI(id, show_position_breakdown = FALSE)` -- Renders the player table UI, including optional position breakdown card.
* `players_table_Server(id, data, ...)` -- Processes player data, applies filters, and renders the reactive table.

---

## 2. Parameters

### `show_filters`

The Rivals Current team tab passes `show_filters = FALSE` to both
`players_table_UI()` and `players_table_Server()`. This omits the filter panel,
table search and column filters, and skips the owner and club filter updates.
Sorting, player cards and the recent-round average setting remain available.
The default for other tables is `TRUE`.

### `show_position_breakdown`

Boolean parameter in `players_table_UI()`. When set to `TRUE` (enabled on Your Team page), renders a 2-column header layout with a Squad Position Breakdown card next to the filter controls.

When `FALSE` (default), only the filter controls and player table are rendered.

---

## 3. Squad Position Breakdown Box

When `show_position_breakdown = TRUE`, the module calculates and displays position counts for the squad:

| Position | Calculation |
|---|---|
| Goalkeepers | Count of players with `role` or `role2` matching goalkeeper |
| Defenders | Count of players with `role` or `role2` matching defender |
| Midfielders | Count of players with `role` or `role2` matching midfielder |
| Forwards | Count of players with `role` or `role2` matching forward |
| Total Squad | `nrow(df)` representing unique actual players |

The position breakdown card checks both the primary `role` and secondary `role2` fields to ensure accurate counting of players with dual-position classifications.

---

## 8. Configurable Recent-Points Average

Every shared players table includes **Average points: latest rounds**, initially 5 and constrained to 1–20. Today, Your Team, and All Players use the same implementation. Changing N updates `Avg Last N` locally from the league's shared round-score matrix; N is absent from all request keys.

`add_recent_points_average(players_df, history_df, n=5L)` accepts player `id` and history `player_id`, numeric `round`, and `points`. It returns `recent_points_avg`, `recent_points_count`, `recent_points_required`, and `recent_points_status`. The baseline ends at the latest observed round in the current league, season and scoring scope. Normal windows use consecutive round numbers. When the shared fixture calendar shows a round played out of order, `recent_points_calendar_order()` and `recent_points_window()` select the last N distinct rounds by kickoff group. `recent_points_calendar_windows()` carries the complete saved home and away fixture schedules. During a staggered ordinary round, a club with an identifiable fixture stays on its previous window until kickoff, even after scores from the first match arrive. For split rounds, each club counts the round at its own fixture group. For example, after J15, early J23 clubs use J14/J23/J15 and later J23 clubs use J13/J14/J15. When J23 reopens, the early clubs retain its original date. Clubs with unresolved fixture identity retain the league window. Market listings may omit `teamId`. The shared recent-points controller publishes a bounded player-ID-to-club-ID map from the scoped, persisted championship catalog it already loads. Existing row club IDs take precedence. Catalog club changes can update the average without rereading scores. Filtering the table preserves the calendar and score anchor. Every score must exist and be finite before an average is calculated. For example, rounds 10/9/8 with 18/19/7 points give 44/3; eight known scores give their sum divided by eight. Zero and negative scores remain in the denominator. A missing score displays coverage such as `7/8 rounds`, and does not become zero or a shorter-window average.

A split or staggered window requires the numbered round scores for each player. A currently staggered round also blocks assigning a shared numbered round to unlabelled fitness and persisting it until the applicable scheduled kickoffs have passed. For an ordinary window where explicit numbered history is incomplete and N is at most five, `average.fitness` supplies the requested trailing N source scores. The parser preserves the source sequence and unavailable positions; all N selected scores must be finite. These results have `recent_points_status="reported"` and an N-score count, without assigning round numbers or acknowledging a full-history fetch. Captures confirm that the sequence may preserve source order even when older numbered rounds are out of order. Complete explicit numbered history takes precedence. For N=5 only, `average.averageLastFive` remains the final scalar fallback; it cannot supply any other N. For N>5, including eight, the controller requests and reuses explicit round history, and the average requires every score in the N-round window. Zero and negative scores remain in the calculation. Finality does not exclude an observed numeric score.

`recent_player_points_source(session, login_token, championship_id, user_team_id, players_RV, is_active, refresh_trigger)` owns optional active-session acquisition and exposes reactive `history`, `status`, `states`, `sources`, and `pending` values. It starts after the primary page data settles, without a financial snapshot dependency:

- `read_league_round_points(championship_id)` retrieves one logical league batch from the latest-observation view. Pagination and coverage limits are documented in [round_points_matrix.md](round_points_matrix.md).
- Cached league-player and lineup resources provide the finite player catalog and scoring context. Current table rows receive priority. At most two asynchronous player-summary reads are pending; the catalog is capped at 2,000 distinct players.
- `get_player_recent_points(login, championship_id, user_team_id, player_id, scoring_version)` uses the existing player-summary endpoint, normalizes its explicit round/point records, and preserves the source season. Source responses and matching stored rows are reused for every N. A successful current source establishes the exact season/scoring scope and latest source round. `recent_points_saved_players(stored, context, acquired, now)` reuses recently observed players only when their saved rows include that round. Earlier gaps do not invalidate the whole player history. The freshness window is 24 hours for a known season/scoring context and one hour for an unknown context; neither window supplies a season identity. A partial latest-round DB fill cannot hide other players still missing that round.
- Changed observations are passed through the existing `player_card_history` persistence path, comparing prior matrix rows. Pending saves and failures remain visible; fetched does not mean acknowledged. Completion signals pause acquisition at 20 account jobs, 190 global jobs, or 14 MiB of queued payloads, below existing queue limits. There is no queue polling timer. The matrix is read once more after the finite fill and queued saves settle.
- Leaving the active view cancels outstanding generations and publication timers while retaining completed, empty, and failed acquisitions for that same account/league/team. Returning resumes pending work without resetting the completed-player counter or replaying completed summaries. Obsolete or closed-session responses do not update the UI or record points. Changing identity or an explicit refresh clears the acquisition state; refresh invalidates the current league's outer score resources and raw summary caches. For that finite refresh pass, current table IDs bypass saved-row reuse so corrected or previously omitted scores can be checked again; other catalog players remain eligible for reuse. The flag survives primary-page loading temporarily making the table inactive. N-specific caches do not exist.

Coverage remains factual. A summary can omit older rounds; the app saves every returned score but cannot manufacture omitted values or assume an undocumented older-round endpoint. Unknown season/scoring scopes remain separate from known scopes, and complete cross-session reuse cannot be guaranteed until that identity is established. The latest observed round is not a claim that every player's current or historical score is available. Source finished-flag semantics still await the user's HAR evidence.

Acquisition and table publication are separate. The exposed `history` contains only the current table's player IDs, together with the latest league-round anchor. Ordinary updates publish at most once every five seconds while acquisition is busy; the initial matrix, a context/table identity change, and completion of the visible player group publish immediately. Completing other league players with the same round anchor does not invalidate the table. An off-table source that establishes a newer round updates the window without inventing scores. Only one cancellable publication timer exists per active controller, with no idle polling.

The progress message uses a stable text output below the average input, with mobile wrapping and no Shiny recalculation dimming on that text. It reports retrieval and queued saving separately; successful retrieval is not a save acknowledgment. The explanatory paragraph was removed from the frequently changing status. Coverage and reported-average provenance remain in their table cells.

Performance review: database reads remain batched independently of N, API concurrency stays at two, and persistence backpressure and memory/catalog bounds remain unchanged. The source-season reactive changes only when its value changes, rather than on every player response. Reconciliation is restricted to table players when a snapshot publishes. In an actual Shiny browser fixture with three table players and an 83-player league catalog, an identical 15-second sample changed table update events from 72 additional updates before the fix to two after it; all 83 histories finished in the fixed run. At 390 pixels the sampled progress opacity was one and the text stayed within the viewport; the stable text output has recalculation dimming disabled. These local delayed-source measurements are not hosted response-time guarantees. No dependency, environment variable, database migration, or unattended worker was added.

Verification: `test/test_recent_points_average.R` passed 9 checks; `test/test_recent_points_async.R` passed 33 checks, retaining exact N3/N8, sparse/signed/NULL handling, backpressure, close/refresh behavior, and adding zero invalidations for 28 off-table completions, batched publication for 30 visible responses, timer publication, navigation/empty-result retention, exact-context freshness, partial latest-round DB coverage, off-table round-window advancement, and targeted table refresh without replaying other catalog players. The mandatory offline lifecycle passed 13 checks plus eight retained pages with zero external HTTP/live database mutation attempts. The primary agent ran the browser comparison above. Live Futmondo retrieval, actual save success, production concurrency, and hosted timing were not exercised.

---

## 9. Immediate Player-Card Opening

Selecting a player sends the modal shell to the browser before enabling the
selected-player reactive. The module uses `session$onFlushed(..., once=TRUE)`
to start summary and history requests in the following reactive
cycle. Until then, the card displays a loading message. This keeps API latency
from delaying click feedback while retaining the selected player ID and table
context checks.

## 10. Team Owner Filter

The **Team Owner** selector is built from every league team, even when the
player feed omits the team display name. Its labels are team names, but its
submitted values use the stable `team:<team_id>` form.

`players_table_normalize_owner(players_df, teams_df = NULL)` accepts a player
data frame plus the league-team data frame. It reads common normalized owner-ID
fields (`owner_team_id`, `user_team_id`, and Futmondo aliases), coalescing them
row by row when an earlier alias is empty. It resolves an empty player owner
name from the league-team ID/name mapping, and returns
`owner_team_id`, `user_team_id` (the same resolved ID), and `userTeam` columns.
Keeping both ID columns consistent lets selected-player cards and action handlers
recognize the same owner as the filter. Empty owner IDs remain free agents.

`players_table_owner_choices(teams_df)` returns named select-input choices for
`All`, `Free agents`, and every named league team. New selections filter by
immutable ID; saved name-only selections retain a display-name fallback.

```r
teams <- data.frame(teamid = "team-7", teamname = "Aurora")
players <- data.frame(user_team_id = "team-7", userTeam = "")
players_table_normalize_owner(players, teams)$userTeam
# [1] "Aurora"
players_table_owner_choices(teams)["Aurora"]

## Market access through Today

Today is the sole market-listing page. Its shared players table includes both Your Bids Only and Bidded Only filters, as well as the existing player-card/manual actions. The redundant Market navigation/tab/server instance has been removed. Filters operate on already-loaded rows and do not add requests.

## Optional filters and initial page defaults (2026-11-01)

`players_table_UI()` accepts `default_active_clause=FALSE` and `default_free_agents=FALSE`. Today opts into Free agents initially; the Players page opts into Active Clause Only initially. Other call sites keep their previous unchecked defaults. Clear Filters continues to clear both checkboxes.

`players_table_filter_fields()` supplies typed missing values for source-optional filter fields. These additions are filter-only: the table projection removes newly added placeholders, preserving each endpoint's original displayed columns plus intentional owner/average columns. Missing roles, favorites, offer counts and clause metadata therefore cannot crash the unguarded schema observer, and unknown values are not converted to zero. A genuine zero-row source and a zero-match filter combination retain a renderable empty table and recover when filters change.

`players_table_active_clause(rows, now)` requires a positive observed clause price, an available transfer state (or an explicit normalized clause flag when the transfer field is absent), and no supplied future lock. Missing/empty lock dates mean no supplied lock, matching the Futmondo payload contract; malformed nonempty dates remain ineligible. UTC/offset timestamps use the shared parser. This does not change transaction submission checks or the separate Today clause helper.

Ownership normalization also produces an internal `is_free_agent` mask shared by the owner dropdown's Free agents choice and the checkbox. A populated owner ID alias or owner name takes precedence over `computer`. An explicit computer FALSE with unknown ownership is not treated as free; computer TRUE can establish a free agent when owner fields are absent. The internal mask is hidden from rendered columns.

## Points-to-price ratios

Today passes `points_ratio_basis="value"`; Players passes `"clause_price"`. The numeric column immediately after Avg Last N divides that same displayed average by the selected amount in millions of euros (points per €1M). Market value is `value`, not the listing asking price. Missing/nonpositive denominators and missing averages produce blank cells; zero and negative averages remain numeric. Both ratios can be sorted, and default ordering remains Avg Last N descending. Other tables omit the ratio. Ratios use the existing rows/history without requests or persistence; JavaScript formatting lets history-only updates refresh both numeric columns in place without recreating the table.

## Numeric metric color scales (2026-11-01)

Avg Last N has a continuous red (`#FF6B6B`) → yellow (`#F4C95D`) → green (`#7CFF9B`) background in every shared player table. Points-to-price columns use the same palette where already enabled. Each column has its own finite min/max over all loaded source rows, before any application filter, client search, sorting or pagination. The numeric midpoint is yellow; an equal-valued column is yellow throughout. Zero/negative numbers participate normally; unavailable/nonfinite cells remain uncolored. Dark cell text retains contrast across the palette; values remain numeric and sorting stays unchanged.

`players_table_enriched_RV` computes ownership, the N-round average and an optional ratio once per source/history/N update. Filters consume this prepared frame. `players_table_metric_ranges(rows)` returns named `list(min, max)` domains, with NULL bounds when no finite observations exist. `table_color_meta()` supplies `list(playerMetricRanges=<domains>)` to Reactable. `players_table_metric_style()` is a shared JavaScript column-style callback reading only the cell value and `state.meta.playerMetricRanges[column.id]`; it does constant work per cell and never scans visible client rows.

Initial widgets receive metadata; history updates send numeric data and metadata together through `updateReactable()`. Metadata is compared independently of displayed rows, so a changed filtered-out player recolors visible cells even when their values are unchanged. Such updates preserve the existing widget, page and selection. Changing N rebuilds the existing header/schema as before. No additional requests, timers, persistence, dependencies or browser asset are introduced.

Metric presentation update: color is now passed through a cell CSS variable to a padded 7px-radius badge around the value. The cell keeps its normal background; badge text is dark instead of inheriting the table's forced green text. Both metric headers use explicit line breaks and scoped wrapping to remain readable on narrow screens. Numeric data, global domains and update behavior are unchanged.

The Points column also uses the shared numeric badge renderer and its own finite min/max over the full loaded player dataset. Filtering and pagination do not change this scale; points remain numeric and sortable.

Filter layout: checkbox controls and Clear Filters are inside the same bordered panel as dropdown/numeric filters, in both shared layouts. My Team enables only Position and Active Clause Only in that panel; the average-round count remains a calculation control outside it.

### Positive-only metric scale (2026-11-02)
Points, Avg Last N and value ratios use compact pills from the active `--fm-surface` background at the source minimum to green at the maximum. Equal domains remain neutral. The callback reads the theme surface and chooses black/white text by mixed-background luminance (4.5:1 contrast); source-wide domains and numeric sorting are unchanged. The current app theme remains fixed dark; this does not introduce device-theme switching.

Position pills show GK, DEF, MID and FWD, retaining full names in tooltips and original data for filters and sorting.

Shared table headings now wrap at words (and within long labels when necessary), including Reactable rt-text-content. Offer, My Offer and Offers by Others have 180px minimum widths. Price fields are hidden only when their numeric values and missingness match another price field across the full loaded source; filtered subsets do not change this decision.


## Recent averages and compact identity columns — 2026-11-06

The five-round scalar fallback previously masked the absence of numbered history, while changing to two discarded the already available recent-score sequence. The local source-window calculation now fills that gap without changing acquisition, anchoring, persistence acknowledgements or the 1–20 input range. Wider windows continue through shared labelled history; N=8 never extrapolates the five-score source array. See the independent source-window test and the table ratio regression for known answers and warm reuse.

`get_reactable_columns_for_players(table)` keeps Name as a plain sortable/filterable value and renders the existing club crest beside it, using the source logo and existing club-name fallback. Team and logo remain hidden metadata for the name formatter. Club text appears in the crest alt text and name tooltip, long names wrap, and images retain lazy loading/async decoding and hide on error. `players_table_Server()` orders the visible identity/metric columns as Name, Position, Avg Last N, then the optional average/value or average/clause ratio. The removed Team column adds no image request: the existing crest moves into Name.

Performance: source fallback parses at most five values per affected player only when data/history/N changes; filters reuse enriched values. It introduces no HTTP/database call, timer, cache, extra stored observation or additional reactive publication. Crest markup uses the existing 22-pixel image and name cell. Local measurements and browser checks are recorded in data_review_results.md; they do not establish authenticated hosted behavior.


### Wider recent-round demand — 2026-11-06

A durable `scores` or `empty` check proves that a source request succeeded at its original time. It does not prove that its stored rows cover a later request for eight rounds. For active table clients requesting N>5, `availability_for()` compares the demanded numbered window with the stored/live matrix even when an old check exists. Only missing visible IDs enter the existing two-slot acquisition queue; already covered players and offscreen catalog IDs remain reusable. If the same session previously fetched only a short window, a wider request can recheck that player once. A successful wider source response then prevents further automatic replay for N changes or navigation in that session. A genuinely sparse response stays unavailable rather than inventing older scores.

`recent_points_covered_players()` now requires the league's latest labelled round to be at least N; a seven-round season cannot report complete eight-round coverage. Pending wider demand no longer counts as a completed player. The visible completion signature resets when the targeted request starts so newly retrieved scores publish immediately when all affected visible requests settle. Source observations still persist before the success check; a fresh session reuses all eight recorded rounds without a source replay. Explicit Refresh remains available for later corrections.

The existing check table does not store the requested N or a source revision token. A fresh session may recheck an old sparse/empty marker when it asks for a wider missing window; bounded in-session acquisition and completed-window reuse prevent a request loop. Current captures establish that player summary responses can return seven labelled rounds without an N parameter, but they do not prove any specific user's current source has eight. If the authoritative response has fewer than eight recorded scores, the cell stays blank.


## My Team asking price — 2026-11-07

My Team supplies a numeric `selling_by` projection using the authenticated manager’s listing price, with existing roster price aliases as fallbacks. `get_reactable_columns_for_players()` labels it **Selling by** and hides `market_inMarket`, `price`, `market_price`, `effective_market_price` and `market_asking_price` only when this projection is present. Raw values remain in row metadata for manual player-card actions. **Offer** continues to represent a received bid; the new My Team summary shows the full received set instead of only that highest-per-player value. Other table pages retain their existing listing-price display. Bid source/immutable bidder IDs are internal metadata. This projection adds no HTTP/database request or history work and preserves numeric sorting.

## Shared display columns — 2026-11-09

`table_display_data()` omits `clause_suggestedClause`, `fav` and `owner_team_id` for every player table. Filtering and player actions retain these fields in the full row source; hiding them never rewrites the source data. Renewal settings no longer govern whether Suggested Clause is displayed. The shared Reactable definition labels `average.fitness` as **Latest 5**, keeping the field key and values unchanged.

Performance: fewer displayed/payload columns and no new requests, database work, persistence, observers or calculations. Removing the old conditional visibility branch also removes a settings dependency from display-schema rebuilding.

## Minimum valuation filter removed — 2026-11-09

Both table layouts omit the minimum market valuation control. The server no longer resets or reads `min_value_filter`, so obsolete browser values cannot constrain the displayed players. The existing `filter_by_value` UI option now controls the Max Val input. This shared module serves Today, Market, My Team, Players and rival squad tables.

Performance review: one fewer input/binding per table and one fewer valuation-filter pass, with no new requests, database/persistence work, observers, dependencies or timers. Existing row acquisition and other filters reuse their current state.


## Compact Position, Bids and Points columns - 2026-11-10

Shared player-table defaults are 112px for Position (including primary/secondary position columns), 64px for Bids and 84px for Points. Each starts at its minimum width, with explicit column-level resizing enabled and no fixed-width setting or maximum-width cap, so users can widen columns with the existing resize handles. Position still accommodates two abbreviated badges on one line. The Points metric override retains the same width as the base definition; numeric values, badges, sorting and filtering are unchanged. These presentation settings add no data requests, persistence, reactive work or timers.


## Desktop recent-average hover — 2026-11-10

Hovering an **Avg Last N** numeric pill shows a native multiline tooltip, one `- round 13: 5` entry per contributing score, newest round first. `add_recent_points_average()` produces the hidden `recent_points_details` text from the exact deduplicated N-round window used for the average; zero, negative and decimal scores keep their source values. The tooltip follows N, source corrections and the history's latest-round anchor. Missing averages remain empty.

The unlabelled `average.fitness` fallback lists its contributing scores newest first and explicitly says round numbers are unavailable; it never derives round labels from an unresolved anchor. The scalar-only five-round fallback explains that individual scores are unavailable. Complete numbered history replaces both fallback average and details together when acquired through the existing shared, durably persisted history path.

`players_table_metric_cell(digits=1L, title_column=NULL)` optionally reads a row field into the pill's React `title` property. Only the recent-average column opts in with `recent_points_details`. This field is hidden, unsearchable and unfilterable; its changes are excluded from the R-formatted schema signature so `updateReactable()` refreshes details even when the average stays equal. Native browser tooltips avoid clipping in the horizontally scrolling table; phones retain their existing layout.

Performance: at most 20 detail entries per player, prepared only with the existing source/history/N enrichment. Filters reuse those rows, the browser reads one string per average cell and hovering issues no requests. Existing database persistence/reuse and source acquisition are unchanged; no new cache, timer, dependency or browser asset.


### Compact rating, statistics and listing widths — 2026-11-11

`get_reactable_columns_for_players()` now starts Rating and Played at 72px; Avg Points, Home Avg and Away Avg at 84px; Avg Last 5 and Sum last 5 at 90px; and Selling by at 125px (previously 150px). Acquisition Price retains its existing defaults. These are minimum/default widths with resizing enabled, without fixed widths or maximum caps. Numeric values, formatters and filters are retained.


## My Team departure tint — 2026-11-14

My Team labels the pending clause transfer date **Leaving on**.

`players_table_Server(..., departing_player_ids=NULL)` accepts an optional reactive of departure IDs for `own_squad=TRUE`. It maps those IDs to the filtered source row indexes in `meta$departingPlayerIndexes`; `players_table_departure_class()` applies `fm-departing-before-round` using Reactable's original row index, including after browser sorting and filtering. The shared CSS uses theme-aware reddish backgrounds in both themes, with a narrow accent. A native tooltip on affected player names explains the departure; no separate legend is shown. Other player tables retain their prior appearance. Metadata updates reuse the mounted table and preserve selection/pagination; they do not invalidate roster/history enrichment, add columns or fetch data. The My Team projection suppresses timestamp-only updates.


## Collapsible filter boxes — 2026-11-15 UTC

Both `players_table_UI()` layouts render their existing filter controls inside a
native `details` element, initially closed, with a **Filters** summary and a
right/down arrow. Each disclosure has a namespaced `filters` ID. This applies
to Today, Market, Players, My Team and rival squad tables. Click, Enter or Space
toggles the panel; the whole summary is a minimum 44px touch target with a visible
keyboard focus outline. The decorative arrow is hidden from assistive technology.
Its centered SVG path and font-relative vertical alignment keep it level with
the visible label text in both expanded and collapsed states.

Controls remain mounted and bound while closed, preserving their defaults and
selected values. Collapsing does not clear or disable active filters. The squad
position breakdown, recent-round average control and table remain outside the
disclosure. Expansion state belongs to the mounted browser panel and starts
closed when a new panel is created. No JavaScript handler, Shiny observer, API or
database request, cache, persistence write, timer or dependency is added. Existing
data acquisition and durable database reuse are unchanged.


## Average points × euro trend — 2026-11-15 UTC

Tables with `points_ratio_basis` enabled (Today and Players) now place **Avg N ×
Trend (€M)** directly after the existing average/price ratio.
`players_table_points_trend(rows)` adds numeric `recent_points_trend`, multiplying
the exact `recent_points_avg` by the observed euro-valued `change` field. The
calculation uses the unrounded average; the badge displays millions with exactly three decimal places. This is
the displayed Trend amount, not its percentage or a forecast. For example, an
average of 10 and trend of €250,000 produce 2,500,000, displayed as `2.500`. Zero and negative operands
retain normal multiplication semantics, including a positive result for two
negative operands. Missing/nonfinite operands or an overflowing product remain
blank; unknown trend is never treated as zero.

`players_table_metric_cell(digits, title_column, divisor=1, fixed=FALSE)` scales
only the display and optionally retains trailing zeros; this column uses
`digits=3`, `divisor=1e6`, and `fixed=TRUE`. Other metric formatting is unchanged.
The product reuses the existing metric badge with a zero-centered signed scale.
Its symmetric extent is `M = max(abs(source_min), abs(source_max))` over finite
products across all loaded source rows before filtering. Zero uses the theme
surface; negative values mix toward red (`#FF6B6B`), positive values toward green
(`#7CFF9B`), at intensity `min(1, abs(value) / M)`. An all-zero domain stays
neutral; single-valued nonzero and one-sided domains retain their actual sign.
Missing/nonfinite products remain blank. Text color still follows background
luminance for at least 4.5:1 contrast. Other metric palettes are unchanged.

As of 2026-11-15, the default trend-column width is 104px (formerly 145px), with
Avg N, × Trend and (€M) on separate header lines. The column remains resizable.
Sorting remains numeric and the default average-descending order is unchanged.
The column follows N and observed history/trend updates; history-only updates
reuse the mounted widget through `updateReactable()`. Its header wraps and the
existing table scroll container accommodates the extra column on phones.

Calculation and range extraction add bounded linear work during existing
source/history/N enrichment; filters reuse that result. No additional source or
database acquisition, persistence, cache, observer, timer, dependency or schema
is introduced. Successful underlying observations retain existing durable
database reuse and their source/context metadata.


## Championship asking prices and clause transfer dates (2026-11-14)

`championship_market_prices(players, market_state)` projects `effective_market_price`
from the shared market list's `price`, matching opaque player IDs without changing
catalog row order, ownership, valuation or clause prices. The championship API
has no asking-price field. Nonlisted players keep missing asking prices; valuation
and buyout prices are never substituted. Duplicate/invalid market IDs are not
matched. Only a complete successful current market list establishes nonlisting;
loading, failed, stale and partial evidence cannot establish absence.

`players_in_championship_Server()` reads market data through a state-only shared
factual adapter alongside its existing catalog adapter. The catalog renders while
market data loads, and updates when prices arrive. Loading, safe source failures
and stale observations have separate status feedback; explicit Refresh retries
through the existing scoped adapter. No per-player market request is made.
Existing account/league/team/season/scoring worker snapshots provide durable DB
persistence and restart reuse with original source times/completeness; the join
adds no cache or persistence acknowledgement and never changes source freshness.

`clause_transferDate` is displayed as **Clause Transfer Date**, using the existing
user-timezone date formatter; absent/malformed values say **Not reported**. This
is separate from `clause_date` (**Clause Expiration**, the buyout lock). Captured
championship responses provide transfer dates only for pending clause transfers.
The default **Active Clause Only** filter excludes those transferred players;
turn it off to see their reported dates. A short information disclosure explains
both conditional fields. This repairs existing columns; no new advertised/login
capability, transaction behavior, acquisition permission or dependency is added.


## Pinned crest and recent average while scrolling — updated 2026-11-15

The shared Today, Market, My Team, Players and rival-squad tables display the
existing `team` field as a 36px crest-only column before Name. Crest and Avg Last N
(`recent_points_avg`) use Reactable's native `sticky="left"` support, including their
headers and filter cells. Name and Position (`role`) scroll normally. The crest/name boundary has no border,
uses matching row backgrounds and compact spacing, so the two columns initially
look like one cell. Once Name and Position scroll away, Avg Last N settles beside
the crest. `players_table_recent_average_column(n=5L)` starts at 84px (previously
110px), retaining its wrapped heading, numeric badge, score-detail tooltip and
resizing. Changing N preserves the compact pinned-column definition.
The crest column has an accessible Club heading, source club alt/title text, no
sort/filter/resize handle, and remains searchable through its original club value.
Position keeps its 112px minimum and resize control; Name keeps its 180px minimum.
The default pinned area is 120px, leaving more room for scrolling statistics.

`get_reactable_columns_for_players(table, show_sale_profit=FALSE,
separate_crest=FALSE)` accepts the new optional presentation flag. The shared
module passes `separate_crest=TRUE` and orders `team`, `name`, `role` before its
existing metrics. The default retains the combined crest/name formatter used by
Best XI cards. Both variants share one source-logo/club-fallback formatter; missing
crests stay absent and player names remain escaped text. No new data fields,
requests, persistence, score transformations or context changes are introduced.

Pinned cells paint opaque theme-aware backgrounds so scrolling values cannot
show through. Stripe, hover, selection and departure tints remain visible. Native
sticky offsets follow column resizing without scroll handlers or server work.
See `data_review_results.md` for measured browser/lifecycle checks and limits.


## Suppress equivalent snapshot repaints — 2026-11-15

`table_display_snapshot` publishes one atomic visible projection containing
normalized widget rows, source row IDs, metric/departure styling, account/league/
team/competition/season/scoring context and the selected recent-round count.
Only a changed projection reaches the schema/update observer. Identical player
values with new source timestamps, freshness flags or history progress therefore
send neither a widget render nor `updateReactable()`. Source data and selection/
action snapshots retain their original metadata and strict verification rules.

`table_display_data()` normalizes ordinary numeric columns to doubles before
comparison; integer/double changes from native JSON versus durable worker replay
are equivalent display values. Date/time/duration classes remain intact.
`players_table_metric_ranges()` likewise normalizes numeric range endpoints so
styling metadata cannot force an otherwise identical update. Signed/zero points,
missing values, metric domains, row identity, filtering, recent-N changes and
R-formatted cell updates retain their existing behavior. The snapshot is bounded
by the loaded table and reuses the existing shared observations; it introduces no
API/database request, timer, persistent cache or source invalidation.


## Multiple position selections and debounce — 2026-11-16

`players_table_position_filter_UI(input_id)` supplies both shared table layouts
with one multi-select Position control. Today, Market, Players, My Team and rival
squads therefore share the same behavior. **All** is selected initially; selecting
a concrete position removes All, and selecting All removes every concrete
selection. Clearing the final chip restores All. Clear Filters also selects All.
The control keeps its dropdown open for successive choices and wraps its chips
within its existing responsive width.

`players_table_Server()` debounces only position selections for 300 ms. Chips
change immediately, while the table uses the last settled selection until the
user pauses. The filter matches the union of selected positions against `role`
and `role2`, retaining each source row once. All includes unknown/missing roles;
concrete choices do not match unknown roles. Other filters still apply normally.

Position changes reuse enriched rows and existing durable source observations;
they add no API/database requests, acquisitions, cache invalidations or writes.
The existing persistence/context/freshness contracts are unchanged. One bounded
debounced reactive per table replaces the direct position-input dependency; no
polling timer, dependency, environment variable or schema change is introduced.


## Filter label icons — 2026-11-16

`players_table_filter_label(text, icon_name)` returns a decorative Font Awesome
icon and the existing visible text for shared input labels. Min Trend uses
`arrows-up-down` in both layouts. Position/owner/value use user-tag/users/coins;
own-team, active-clause, clause-ceiling and available-funds filters use
house-user/lock-open/file-contract/wallet. Favorites, free agents, own bids and
all bids use star/user-plus/hand-holding-dollar/gavel. All input IDs, label
associations, defaults, tooltips and filtering/debounce behavior are preserved.
Icons are hidden from assistive technology so the original text remains the
accessible name. Existing responsive label wrapping and icon assets are reused.

## Player row height

The shared player table centers body cells within a 46 px minimum row height. Position badges stay side by side. Wrapped player names and two-line offers use the space inside the row. Taller content can still expand the row, including after column resizing.


## Player table total average — 2026-12-02

A blank latest-rounds input (the default and reset state) uses the source season `average.average` as **Total average**. Entering 1–20 switches to the existing exact-window calculation; clearing it restores the total. Derived value and trend metrics follow the same displayed average. Missing source averages stay blank. Spanish headings use shorter round labels. The total mode does not subscribe to round history. The label uses the available row width while the input remains compact.

### Localized position input (2026-12-02)

`players_table_position_values()` maps the authored Spanish position choices to the stable filter values before applying the shared delayed position filter. Unknown values are not silently treated as All. The position options and source player names are unchanged.

### Table filter reset (2026-12-02)

**Clear Filters** resets the mounted table's global search and column filters as well as the Shiny controls above it. The button identifies its own table by the module's namespaced output ID. The existing widget scanner marks search and column filter inputs to opt out of browser autocomplete and LastPass autofill, including when a refreshed widget recreates the inputs.
