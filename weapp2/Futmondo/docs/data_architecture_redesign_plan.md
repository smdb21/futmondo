# Futmondo data architecture redesign plan

## Market spacing and mobile average label · 2026-12-10

The Market heading and balance card use matching insets. On phones, the Market and League Players average label uses the full card content width. [Local verification](data_review_results.md#market-spacing-and-mobile-average-label--2026-12-10)

## Desktop welcome animation · 2026-12-09

The welcome animation grows to 540 CSS px on desktop and scales down on short windows. The phone layout keeps its 180 CSS px cap. [Local browser checks](data_review_results.md#desktop-welcome-animation--2026-12-09)

## Top bar theme switch · 2026-12-09

The top bar provides direct access to System, Light and Dark beside the language selector before and after sign-in.

## Home squad summary rows · 2026-12-09

Home now gives the squad summary enough width to show player value and transfers on one line each.

The Market row uses short bilingual labels for listed players and players with offers.

Round schedule, Balance and Squad size share three equal columns when the Home content area exceeds 900 px and stack at equal width below that threshold, including at 900 px.

## Resumed Rayo–Athletic match · 2026-12-09

Production verification confirmed the Round 8 closure, recorded standings and lineup revisions, and a final Best XI/MVP refresh. Championship player history and independently evidenced reward settlement remain open. [Production observations and checks](data_review_results.md#resumed-rayoathletic-match--2026-12-09)

## Lineup round points and status · 2026-12-08

Show the official team total and the selected round's completion above the lineup pitch. Keep a closed round visible as finished when its postponed fixtures or a future subround remain. Reuse durable lineup, calendar and team-history observations. [Display and persistence contract](lineup_standings_module.md#round-totals-and-status) · [Local checks](data_review_results.md#lineup-round-points-and-status--2026-12-08)

## Broadcast coverage and player movement · 2026-12-04

Implemented touchline coverage of passing lanes, cuts on the finish and player reactions, and varied routes with figures turning into each pass. [Local replay and rendering checks](data_review_results.md#broadcast-coverage-and-player-movement--2026-12-04)

## Ground and lofted welcome passes · 2026-12-04

Enlarged the welcome ball and added alternating ground and lofted passes. The camera and trail follow the arc to the receiving boot. [Local replay and timing checks](data_review_results.md#ground-and-lofted-welcome-passes--2026-12-04)

## White pitch markings · 2026-12-04

The animated and static welcome pitches now use white lines and penalty marks in both themes. [Local verification](data_review_results.md#white-pitch-markings--2026-12-04)

## Welcome figures, goal nets and penalty marks · 2026-12-04

Implemented separate limbs and modeled kits for field-level views, sagging diamond-mesh nets with local impact motion, and two perspective-correct penalty marks in the welcome scene. [Local verification](data_review_results.md#welcome-figures-goal-nets-and-penalty-marks--2026-12-04)

## Goalkeeper gloves · 2026-12-04

Added oversized gloves to both foosball keepers for the welcome animation. [Browser checks](data_review_results.md#goalkeeper-gloves--2026-12-04)

## Pitch-level welcome camera · 2026-12-04

Implemented possession tracking, a two-player goal celebration and a close-up of the conceding keeper in the existing Canvas 2D welcome scene. [Local rendering and timing checks](data_review_results.md#pitch-level-welcome-camera--2026-12-04)

## Foosball gestures and team dugouts · 2026-12-04

Linked the ball carrier’s kick and receiving wobble and the opposing keeper’s late lunge to the existing play. Added two covered, kit-colored dugouts on the near touchline. [Rendering and matched performance checks](data_review_results.md#foosball-gestures-and-team-dugouts--2026-12-04)

## Goal-end stand and shots · 2026-12-04

Extended both tiers around the left corner into the goal end. The welcome scene alternates team passing and a forward’s shot into the opposing net. [Rendering and timing checks](data_review_results.md#goal-end-stand-and-shots--2026-12-04)

## Stadium-scale welcome scene · 2026-12-04

Implemented a full-length lateral stand with 48 seat rows, a common metre scale for play and a wide-to-close camera move. [Local rendering and performance checks](data_review_results.md#stadium-scale-welcome-scene--2026-12-04)

## Welcome stadium grandstand · 2026-12-03

Implemented the open lower deck, covered upper deck and central players’ tunnel in the shared welcome pitch. The seats follow the first club’s kit. [Rendering and performance checks](data_review_results.md#welcome-stadium-grandstand--2026-12-03)

## Provisional match points and club statistics · 2026-12-02

Implemented and checked locally. The match dialog projects available custom score components during play and displays both clubs’ published totals from the same stored observation. [Capture and performance checks](data_review_results.md#provisional-match-points-and-club-statistics--2026-12-02)

## Selected team’s round lineups · 2026-12-02

Implemented and verified in offline Shiny and Chromium. Classification opens the selected team at the standings round and lets the manager switch between its published rounds inside the dialog. The outer standings retain their selection. [Verification](data_review_results.md#selected-teams-round-lineups--2026-12-02)

## Live round standings · 2026-12-02

Implemented the single-round standings correction and verified the saved ranking read and offline worker path. Production recovery for Jornada 23 requires a successful post-kickoff publication. [Verification record](data_review_results.md#live-round-standings--2026-12-02)

## Current lineup between matches · 2026-12-02

Corrected the current-round selector for Futmondo’s `Not Started` fixture status and kept idle-round feedback visible on the tab. A replay of the December 2 calendar and local phone and desktop checks passed. [Verification](data_review_results.md#current-lineup-between-matches--2026-12-02)

## Desktop Games sidebar · 2026-12-02

Implemented and verified the desktop sidebar hierarchy using the existing Games parent in the page registry. [Verification](data_review_results.md#desktop-games-sidebar--2026-12-02)

## Saved round history and My Team language · 2026-12-02

Applied the latest-check read optimization in production. My Team uses the shared language catalogue for round-history progress and failures, squad arithmetic and observation times. [Incident and verification](data_review_results.md#saved-round-history-and-my-team-language--2026-12-02)

## Compact balance summary · 2026-12-02

The balance summary shows **Balance** and **Can spend** when the saved market observation records zero outgoing offers. Active offers keep the detailed breakdown. [Verification](data_review_results.md#compact-balance-summary--2026-12-02)

## Current round and postponed fixtures · 2026-12-02

Lineup follows the active fixture group through breaks and resumed play. The existing persisted calendar supplies the dates and match statuses. [Verification](data_review_results.md#current-round-and-postponed-fixtures--2026-12-02)

## Scheduled lineup notice · 2026-12-02

The upcoming lineup editor shows the saved schedule for its current opening window. A previous round’s saved plan no longer triggers a notice or a lineup reload. [Verification](data_review_results.md#scheduled-lineup-notice--2026-12-02)

## Game configuration tile · 2026-11-30

Pick of the Round, Squad Duels and Stats Round use the shared **Configuration** tile label for game settings in English and **Configuración** in Spanish. [Game navigation checks](data_review_results.md#game-configuration-tile--2026-11-30)

## Stats Round kickoff and pick availability · 2026-11-30

Stats Round shows the first kickoff in both the game menu and **Make picks**. The factual worker checks for the next round when its fixture calendar, player list or club directory is saved. League members can choose players up to the first kickoff, including when match reports for a previous round are unavailable. [Game rules](stats_round.md) · [Verification](data_review_results.md#stats-round-kickoff-and-pick-availability--2026-11-30)

## Responsive game sections · 2026-11-30

Pick of the Round, Squad Duels and Stats Round keep desktop navigation above the selected section. Phones open one section at a time and provide a return to the same game menu. [Navigation layout](page_preferences.md#home-and-saved-pages) · [Local verification](data_review_results.md#responsive-game-sections--2026-11-30)

## Pick of the Round membership and Configuration · 2026-11-30

Applied the league administration migration in production. Reload can now register the visit, read the saved role and open Configuration for eligible managers. [Production and browser checks](data_review_results.md#pick-of-the-round-membership-and-configuration--2026-11-30)

## Desktop game tile widths · 2026-11-30

The Games directory and the section menus in all three games use Home’s desktop tile width. [Navigation layout](page_preferences.md#home-and-saved-pages) · [Verification](data_review_results.md#desktop-game-tile-widths--2026-11-30)

## Consistent game summaries · 2026-11-30

All three games use a persistent, responsive summary for status, local round timing and applicable player activity. [Verification](data_review_results.md#consistent-game-summaries--2026-11-30)

## Squad Duels draw availability · 2026-11-30

The game summary tracks the next draw window and first kickoff alongside any ongoing duel. [Checks and timing](data_review_results.md#squad-duels-draw-availability--2026-11-30)

## Stats Round loading and league configuration · 2026-11-30

The game opens from the signed-in league context and reads the saved role with its summary. League administrators can open Configuration while the game is inactive. [Verification](data_review_results.md#stats-round-loading-and-league-configuration--2026-11-30)

## Stats Round production database rollout · 2026-11-30 UTC

All three game migrations are live. Production verification covered saved-page persistence, league-owner configuration, regular-member restrictions, the disabled four-pick default and the two-point taker award. [Migration versions and checks](data_review_results.md#stats-round-production-database-rollout--2026-11-30-utc)

## Sign-in banner translation (2026-11-29)

The Home startup banner uses the shared English and Spanish catalogue for league and market loading, the slow-loading notice and startup outcomes. The short Spanish notice reads “Aún cargando los datos de LigaRadar...”. [Login behavior](login_module.md#public-welcome-and-signed-in-home-2026-11-25)

## League ownership and round administrators (2026-11-29)

Each league has one owner and transfers require the nominee’s acceptance. Pick of the Round supports fixed and rotating administrators, with a kickoff, personal submission status and saved-manager count above the game menu. The super admin can manage a league outside their own memberships. The production database migration was verified on 2026-11-30. [League roles](admin_module.md#league-administration) · [Game roles](pick_of_the_round.md#enrollment-and-permissions)

## Per-round position rules (2026-11-29)

Round setup supports one admin-selected primary position or any position. An optional one-per-position entry requires exactly four picks. Drafts store the choice and publication freezes the pool and count. The production migration and existing round data were verified. [Round configuration](pick_of_the_round.md#round-position-rules) · [Verification](data_review_results.md#per-round-position-rules-2026-11-29)

## Browsing past league periods (2026-11-29)

Members can select the active period or any registered earlier period across Standings, Rivals, My Team and League transfers. The hosted database has the archive reader and historical team-name column. Local checks cover two successive restarts, private financial evidence, squad capture and browser navigation. Production app and worker rollout is unverified. [Period browsing](league_play_periods.md#viewing-a-previous-period) · [Verification](data_review_results.md#browsing-past-league-periods-2026-11-29)

## Pick of the Round club map (2026-11-29)

Implemented locally. The published pool drives an expandable city map, club and position filtering, saved-entry comparison and occupied-position indicators. The existing round JSON carries new player presentation fields. [Game contract](pick_of_the_round.md#map-and-player-selection) · [Verification](data_review_results.md#pick-of-the-round-club-map-2026-11-29)

## League play periods (2026-11-29)

An administrator can record multiple points-and-money restarts in one championship season. Manager standings and finances use the active period, and individual player history spans every period. The additive migration is installed on the hosted database with an empty registry. App and worker behavior was verified locally. [Period contract](league_play_periods.md) · [Verification](data_review_results.md#league-play-periods-2026-11-29)

## Table sorting and UTC storage (2026-11-29)

Reviewed the sortable tables across the application. Transfers, the rival ledger, shared player tables and award coverage use source instants for chronological ordering. The hosted database migration converted the remaining operational kickoff stored as text to a timestamp with time zone. The account timezone applies when displaying the result. [Verification and performance](data_review_results.md#table-sorting-and-utc-storage-2026-11-29)

## Game eligibility and instructions (2026-11-29)

Round setup uses the persisted championship directory to select eligible clubs, filters player exclusions immediately as clubs change and validates them again on save. A bilingual Instructions tile explains entries and scoring. [Game contract](pick_of_the_round.md#clubs-and-player-exclusions)

## League transfer translations and price sorting (2026-11-29)

League transfers now localizes its column headings and transaction types and sorts prices by their numeric amount. The project instructions cover translation of new interface text and table content. [Table behavior](today_module.md#league-transfers-2026-11-29)

## Game navigation (2026-11-29)

Pick of the Round opens a color-themed menu for standings, entries, revealed picks and game administration. The floating Games shortcut opens the directory from signed-in destination pages. [Game navigation](pick_of_the_round.md) · [Floating controls](page_preferences.md#floating-page-controls)

## Independent league transfers page (2026-11-29)

Moved completed league transfers from Today’s market to a dedicated sidebar destination and Home tile. The saved-page preference and page-specific refresh migration was applied to the configured database. [Verification](data_review_results.md#independent-league-transfers-page-2026-11-29)

## Login feature inventory (2026-11-29)

The welcome page now shows each feature as a short title. Its plus control reveals the description and, for league standings and transfer spending, a full dashboard screenshot with real league data in the selected language. [Welcome page behavior](login_module.md#public-feature-inventory)

Removed page refresh, kickoff balance, listings, squad availability, bulk pricing and match player points from the public login inventory. Revised the round standings, lineup optimization, player price trend and rival balance copy in both languages. The Advanced preview now leads with lineup optimization, confirmed signings and capped clause purchases. [Login render checks](data_review_results.md#login-feature-inventory-2026-11-29)

## Launch-season history (2026-11-29)

The player-card fixture warning now follows the selected language for both singular and plural counts and the chart’s round-axis explanation.

Implemented the owner-confirmed single-season rule in player cards and historical storage. Production baselines and relational records were repaired and verified. The database-first player-card path reproduced Chust’s 14 dated round scores offline. [Data contract](general_competition_context.md#launch-season-history) · [Checks and rollout](data_review_results.md#launch-season-history-repair-2026-11-29)

## Notification player card heading (2026-11-28)

The inbox dialog and the loaded card share one toolbar throughout loading, language changes and reopening. [Dialog behavior](notifications_module.md#player-cards-and-club-crests-2026-11-28)

## Notification player cards (2026-11-28)

Implemented the inbox dialog and real-club crests using saved notification identities, league memberships and championship catalogs. [Inbox behavior](notifications_module.md#player-cards-and-club-crests-2026-11-28) · [Verification](data_review_results.md#notification-player-cards-2026-11-28)

## Player table clause expiration (2026-11-28)

Implemented and verified locally. Player tables show the time remaining until the published clause deadline, with the exact local timestamp on hover. [Player table behavior](players_table_module.md#clause-expiration-countdown-2026-11-28)

## Current-round lineup locks (2026-11-28)

The owned-team pitch in Classification and Lineup shows a lock at kickoff or when Futmondo locks the player. Team-sheet labels appear after a fixture check. [Verification](data_review_results.md#current-round-lineup-locks-2026-11-28)

## Olasagasti player card (2026-11-27)

Classification MVP cards now resolve player details from the saved catalog and championship summary, and can date a newly scored match using the exact fixture ID in the Best XI. Verified locally against the reported player's stored observations and a mobile browser fixture. [Card behavior](selected_player_module.md#player-details-from-classification-2026-11-27) · [Checks](data_review_results.md#olasagasti-player-card-2026-11-27)

## Page refresh (2026-11-27)

The floating Refresh button advances the existing factual jobs that supply the current page. Classification passes its selected round. The Lineup editor follows new published observations and retains local edits. [Page mapping](database_first_sync.md#refreshing-the-current-page) · [Verification](data_review_results.md#page-refresh-2026-11-27)

## Round 14 scoring verification (2026-11-27)

Compared the two reported scores with successive database observations and the championship’s configured scoring system. The later publication reached the expected Classification projection. [Verification](data_review_results.md#round-14-scoring-verification-2026-11-27)

## Award player cards (2026-11-27)

Classification and Round awards open the existing player card from individual award winners. Local implementation and offline browser verification are complete. [Navigation behavior](round_mvps_module.md#player-card-navigation-2026-11-27) · [Verification](data_review_results.md#award-player-cards-2026-11-27)

## Trends round range slider (2026-11-27)

Trends → Points uses one two-handle slider for the published round interval in both Points and Ranks. [Slider behavior](plots_module.md#points-and-ranks-2026-11-26)

## Welcome shortcut order (2026-11-27)

The signed-in Home shortcut grid starts with Lineup, My team and Today’s market.

## Clubs label (2026-11-27)

The shared player filter is labeled **Clubs** and the welcome feature description uses the same terminology.

## Scheduled clause buyouts on Home (2026-11-27)

Home now shows the selected team’s active scheduled clause buyouts below Transfers using the existing reservation list. [Home behavior](page_preferences.md)

## Compact player filters (2026-11-27)

Implemented locally. The shared player table groups selectors and limits together and lays out checkboxes in a responsive grid. [Player table layout](players_table_module.md#compact-filter-layout-2026-11-27)

## Welcome transfer loading label (2026-11-27)

Home uses one “Loading…” label for pending transfer counts. [Home display behavior](page_preferences.md)

## Manual offer submission (2026-11-26)

Implemented and tested locally. The offer button loads its handler from the shared static URL and retains its confirmation across same-context metadata refreshes. [Offer submission](bid_management.md#offer-submission)

## Market bid editor (2026-11-26)

Implemented locally. New and existing market bids share cumulative percentage controls, live premium feedback and below-value warnings. [Bid editor behavior](bid_management.md#market-offer-percentage-buttons-2026-11-26)

## Incoming transfers on Home (2026-11-26)

Implemented locally. Home tracks incoming and leaving transfers independently, including the first database read of the player summaries needed for each direction. [Home display behavior](page_preferences.md)

## Points from a selected round (2026-11-26)

- [x] Start each team at zero before the chosen round and include its score in the interval total. Ranks retain season positions. [Plot behavior](plots_module.md#points-and-ranks-2026-11-26)

## Compact lineup controls (2026-11-26)

Implemented locally. The lineup editor groups view selection, optimization settings and draft actions above a borderless player pitch. [Editor layout](lineup_module.md#lineup-editor-controls-2026-11-26)

## Market offer cancellation (2026-11-26)

- [x] Restore Cancel Bid on market player cards using the saved team market and the current session's acknowledged offer. Verify the native bid before withdrawal. [Offline results](data_review_results.md#market-offer-cancellation-2026-11-26)

## Listing deadlines and Home market counts (2026-11-26)

- [x] Surface the published listing expiry in My Team and Today’s market and the listed and offered-player counts on Home. Reuse saved roster, listing and offer observations. [Data and display contract](players_in_teams_module.md#listing-deadlines-and-home-market-counts-2026-11-26)

## Received offer decisions (2026-11-26)

- [x] Verify the displayed offer against the live player summary on confirmation, use the Futmondo route for its collection, and reconcile stale or uncertain outcomes through the factual worker. Offline verification is recorded in [data review results](data_review_results.md#received-offer-decisions-2026-11-26). Hosted transaction verification remains open.

## Received offer decisions (2026-11-26)

- [x] Verify the displayed offer against the live player summary on confirmation, use the Futmondo route for its collection, and reconcile stale or uncertain outcomes through the factual worker. Offline verification is recorded in [data review results](data_review_results.md#received-offer-decisions-2026-11-26). Hosted transaction verification remains open.

## Points and ranks (2026-11-26)

- [x] Combine cumulative points and ranks in the Points tab. Both views reuse the selected published-round interval and season totals. [Plot behavior](plots_module.md#points-and-ranks-2026-11-26)

## Trends and postponed round scores (2026-11-26)

- [x] Rename the chart destination and reconcile the published round 8 stage against its saved participant ranking and team histories. Verified locally with the scoped league observations. [Trends contract](plots_module.md#published-scores-during-a-postponed-round-2026-11-26)

## Compact player details (2026-11-26)

- [x] Consolidate ownership and market status into one text line and fit scoring and valuation into a responsive summary. [Card layout](selected_player_module.md#compact-player-details-2026-11-26)

- [x] Give the rival offer and clause actions the same visible button boundaries as the market offer on mobile and desktop.

## Home round status and squad trend (2026-11-26)

- [x] Show round progress and closure across split matchdays, and show the squad value and its daily change below cash and the rising and falling counts under the squad size using the existing saved observations. [Home overview](page_preferences.md#league-overview-and-saved-destination)

- [x] Group the active outgoing offer count and total under Balance, and label daily player value changes and pending arrivals and departures under Squad size. Reuse the shared offer and clause-transfer observations.

- [x] Display the Home kickoff label and localized timestamp side by side. Label the countdown below with its purpose and duration units. Omit the saved-schedule notice from the Round card.

## Advanced and resumed rounds (2026-11-26)

- [x] Verify the Round 23 notice and inspect the persisted LaLiga fixture calendar.
- [x] Bind lineup edits and readback to the team’s official round and deadline. Reuse the fixture chronology for match groups, standings, recent points and completion.
- [x] Show the first confirmed point payment under the original round and reconcile the final installment against the same ledger. Keep whole-round bonuses pending until settlement.
- [x] Apply and verify the production scheduling migration for long gaps between fixture groups.
- [ ] Verify Futmondo’s December payment and lineup opening and February reopening when those windows occur. [Contract](lineup_module.md#advanced-fixtures-and-the-editable-lineup--2026-11-26) · [Verification](data_review_results.md#advanced-and-resumed-rounds-2026-11-26)

## Saved Round awards after league metadata expiry (2026-11-26)

- [x] Restore saved MVPs and Best XIs using the verified league and scoring context. Follow new persisted catalog versions while an award view is open.
- [x] Reproduce the reported empty screen and verify corrected rendering, scope isolation and read reuse in the offline Shiny module. [Verification](data_review_results.md#saved-round-awards-after-league-metadata-expiry-2026-11-26)
- [ ] Confirm the screen in a signed-in hosted session after rollout.

## Public welcome and signed-in Home (2026-11-25)

- [x] Align the floating Home and Refresh buttons and show them during mobile scrolling. Keep both available for three seconds after the last mobile scroll. Show immediate feedback on Refresh and report the queue outcome above the button. Verify equal touch targets, idle hiding and keyboard access. [Checks](data_review_results.md#floating-home-and-refresh-controls-2026-11-26)
- [x] Present the responsive pitch animation, Essentials and Advanced feature lists, and the Futmondo credential dialog.
- [x] Open Home after password or remembered login. Provide a direct control for each authorized page, a Home button and an explicit saved-page shortcut.
- [x] Compare feature claims with official sources and verify public and signed-in navigation, the remembered-login lifecycle, and warm return performance at phone and desktop widths. Verification was local. [Feature inventory](feature_comparison.md#welcome-and-home-inventory-2026-11-25) · [Checks and rollout limits](data_review_results.md#public-welcome-and-signed-in-home-2026-11-25)

## Rivals team selection and detail tabs (2026-11-25)

- [x] Show loading progress and use the clicked team as the directory highlight.
- [x] Open the financial history first and keep the complete income and expense breakdown below the table.
- [x] Reuse My Team’s daily value trend on the selected rival’s unfiltered squad.
- [x] Verify the local interaction at desktop and phone widths. Hosted rollout remains unverified.

See the [Rivals display contract](rivals_module.md#rivals-directory-and-team-details--2026-11-25) and [local verification](data_review_results.md#rivals-team-selection-and-detail-tabs-2026-11-25).

## Immediate balance updates for manual offers and clauses (2026-11-25)

- [x] Apply recognized native acknowledgements to the existing Balance summary in the originating session.
- [x] Reconcile delayed market, balance and transfer observations with the session amounts. Reuse saved player summaries for unlisted offers.
- [x] Verify acknowledgement timing, both read orders, scope isolation and offline Shiny lifecycle. See [data review](data_review_results.md#immediate-balance-updates-for-manual-offers-and-clauses-2026-11-25).
- [ ] Verify the summary after an authenticated hosted action following deployment.

## Manual purchase and offer dispatch (2026-11-23)

- [x] Submit manual clause buyouts, market bids and owner offers through one asynchronous native request after checking scheduled reservations in session memory.
- [ ] Confirm hosted latency after deployment. See [manual dispatch](scheduled_clauses.md#manual-offer-dispatch).

## Real club match points below Lineup (2026-11-23)

- [x] Trace the captured official request, identities, completion state and scoring mode through the public client.
- [x] Implement the rolling worker snapshot and clickable upcoming and latest started fixtures.
- [x] Verify the finished capture, synthetic live display, scoped storage, retry cap and offline lifecycle.
- [ ] Verify collection and dialog rendering in the authenticated hosted app after deployment. See [match contract](lineup_module.md#match-points-below-the-lineup-2026-11-23) and [data review](data_review_results.md#real-club-match-points-2026-11-23).

## Compact lineup pitch (2026-11-23)

- [x] Apply single-line names, smaller portraits and crests, a tilted pitch and staggered six-player midfield rows in the phone layout of the editor and round history.
- [x] Verify responsive geometry, lineup interactions and resize reuse. See [data review](data_review_results.md#compact-lineup-pitch-2026-11-23).
- [x] Remove the space after the initial in abbreviated lineup and picker names.
- [ ] Confirm rendering in the authenticated hosted application.

## Manual clause settlement in the balance summary (2026-11-23)

- [x] Project After offers from active offers and display the slots occupied by offers and pending actions.
- [x] Use persisted transfer and balance evidence to reconcile accepted manual clause holds through the existing team-locked RPC.
- [x] Apply the settlement migration and verify the affected production reservation is cleared against saved Futmondo evidence. See [data review](data_review_results.md#manual-clause-settlement-in-the-balance-summary-2026-11-23).

## Clause filter cash balance (2026-11-23)

- [x] Cap the clause browsing filter at the current Balance and reuse the existing team observation.
- [x] Verify the exact cash boundary, missing and stale balances, combination with the typed clause cap, and offline lifecycle. See [data review](data_review_results.md#clause-filter-cash-balance-2026-11-23).

## Real Club filter (2026-11-23)

- [x] Add a searchable club filter with alphabetized names, crests and an All clubs default in the shared player tables.
- [x] Verify context isolation, interaction with fantasy owner filtering, reset, responsive rendering and snapshot reuse. See [player tables](players_table_module.md#real-club-filter-2026-11-23) and [data review](data_review_results.md#real-club-filter-2026-11-23).
- [ ] Confirm rendering in the authenticated hosted application.

## Player injury and card icons (2026-11-23)

- [x] Show a red medical cross for injury, a filled red card and a pair of filled yellow cards with distinct labels.
- [x] Verify the shared status displays, browser preview and offline lifecycle. See [data review](data_review_results.md#player-injury-and-card-icons-2026-11-23).
- [ ] Confirm rendering in the authenticated hosted application.

## Matchday Dream team display (2026-11-23)

- [x] Show club crests, positions and scores in descending order and emphasize the published MVP.
- [x] Verify the saved snapshot path, offline lifecycle and responsive styling. See [classification](classification_module.md#dream-team-display-2026-11-23) and [data review](data_review_results.md#matchday-dream-team-display-2026-11-23).
- [ ] Confirm rendering in the authenticated hosted application.

## Player status indicators (2026-11-22)

- [x] Show reported non-fit statuses beside player names and portraits and suppress the fit indicator.
- [x] Add a conditional Players not fit box after Leaving players in My Team using the existing saved roster and player card.
- [x] Verify the affected offline paths and review rendering and data-access costs. See [verification](data_review_results.md#player-status-indicators-2026-11-22).
- [ ] Confirm rendering in the authenticated hosted application.

## Market offer button emphasis (2026-11-19)

- [x] Give the player card's **Make Market Offer** control a distinct border, tint and stronger label.
- [x] Verify the control with the actual offer dialog in both themes at phone and desktop widths. See [data review](data_review_results.md#market-offer-button-emphasis-2026-11-19).

## Player-card opening latency review (2026-11-19)

- [x] Trace Today’s market from its Reactable click to modal shell, player name and delayed match details. Record browser timings for phone and desktop layouts with both small and 524-player tables.
- [ ] Measure the reported multi-second wait in an authenticated hosted session. The local browser measurements do not identify that incident’s cause.

This review has no runtime effect. See [the measured stages](data_review_results.md#player-card-opening-latency-review-2026-11-19).

## Player-card clauses and Market offers (2026-11-19)

- [x] Require rival ownership for clause actions and exercise saved free-agent cards, stale confirmation and rival open/locked states.
- [x] Verify Market's **Max Value (M)** against the player valuation, testing different asking and clause prices and reuse of the loaded rows.
- [x] Reproduce the post-confirmation failure when live funds expire during history acquisition. Recheck expired facts once before admission and verify the captured normal-offer envelope.
- [ ] Confirm the affected offer path in an authenticated hosted session. No real transaction was used in local verification.

Contracts are recorded in [player card](selected_player_module.md), [player tables](players_table_module.md) and [scheduled purchases](scheduled_clauses.md). See [data review](data_review_results.md) for verification and performance.

## Market balance card contrast — 2026-11-18

- [x] Restore readable labels and amounts on Today’s market balance and team value cards.
- [x] Verify locally in both themes and record the browser, lifecycle and performance checks in [data review](data_review_results.md).

## Player-card light-mode valuation green — 2026-11-18

- [x] Darken the valuation line and matching left axis to `#15803D` in light mode, retaining the dark-mode green and orange points.
- [x] Verify the existing plot, responsive browser and offline lifecycle checks; record performance and limits in `data_review_results.md`.
- [ ] Hosted visual acceptance after deployment.

Contract: [player-card chart](selected_player_module.md). Palette adjustment only;
no feature-tier expansion, acquisition, persistence or dependency change.

## Player-card calendar labels — 2026-11-17

- [x] Reduce horizontal tick labels to 10px and replace automatic date spacing with the 1st and 15th of each displayed month, preserving the existing date/round distinction.
- [x] Verify the focused plot and phone/desktop browser checks; record performance and validation limits in `data_review_results.md`.
- [ ] Hosted visual acceptance after deployment.

Contract: [player-card chart](selected_player_module.md). Presentation only; no new capability, source acquisition, persistence or dependency change.

## Match crests and filter label icons — 2026-11-17

Status: **implemented and verified locally; hosted acceptance pending**.

- [x] Verify home/away `logo` fields against the official public client and retain them in existing durable calendar evidence and worker snapshots.
- [x] Display both club crests beside the fixture names with bounded, lazy, mobile-safe images; preserve version-1 schedules and original timestamps on failed upgrades.
- [x] Put decorative icons after all shared player-filter labels and Clear Filters, preserving existing controls and behavior.
- [x] Verify source mapping, durable restart reuse, one-time legacy upgrade, failed-upgrade recovery, both layouts/themes, mobile/desktop geometry and the required offline lifecycle; record performance and official-feature comparison.
- [ ] Verify hosted rendering with the deployed application/worker and normal calendar publication.

Contracts: [lineup](lineup_module.md), [player tables](players_table_module.md).
Checks and limits: [data review](data_review_results.md). No schema migration,
dependency, new background job or transaction behavior.

## Official-client API reference guidance — 2026-11-17

- [x] Document the official web app and public JavaScript bundle in `Agents.md` as first-party sources for verifying Futmondo requests and response parsers, with the confirmed match-calendar example and existing data-access boundaries.
- [x] Check the guidance against the recorded fixture contract and implemented adapter; review the scoped documentation diff and record the absence of runtime/performance impact in `data_review_results.md`.

## Lineup save placement and real next-round fixtures — 2026-11-16

Status: **implemented and verified locally; authenticated hosted acceptance pending**.

- [x] Move the existing Save control above Formation/the pitch without changing manual-save safeguards.
- [x] Verify the existing `/2/league/matches` request and home/away/kickoff fields against the current official public client; retain normalized facts in the existing durable calendar evidence and worker snapshots.
- [x] Show the exact lineup target round's fixtures below the pitch, with account timezone, responsive cards, original timestamps and truthful incomplete/stale states; browsing adds no fixture acquisition.
- [x] Verify parser known answers, context isolation, durable restart reuse, one-time legacy calendar upgrade, corrupt-cache recovery, existing lineup actions, 320/390/1440px layouts and the required offline lifecycle; record performance impact and limits.
- [ ] Verify deployment and authenticated next-round fixture completeness after the worker's normal calendar publication.

Contracts: [lineup module](lineup_module.md). Official comparison:
[feature comparison](feature_comparison.md). No schema migration, dependency,
new worker job or transaction permission is introduced.

## Player-card database display and obsolete Retry — 2026-11-16

- [x] Reproduce successful persisted summaries being rejected by the 60-second action gate and stale history being mislabeled as a failed refresh.
- [x] Reuse validated saved ownership/listing facts for display without renewing source/action deadlines; remove production browsing's Retry availability control and guard obsolete events.
- [x] Keep live target/funds checks on explicit transaction entry and preserve final purchase guards; missing/partial/error states remain truthful.
- [x] Verify actual snapshot restoration, restarted-session reuse, context isolation, automatic updates, zero browsing source calls, manual guards and required offline lifecycle. Checks and performance limits are recorded in `data_review_results.md`.
- [ ] Authenticated hosted acceptance after deployment. This is a local implementation/validation milestone, not a claim that production acquisition errors or missing source data have been repaired.

Contracts: [player availability](player_availability.md), [player card](selected_player_module.md). No schema, dependency, background cadence or feature-tier expansion.

## Independent balance summary and squad slots — 2026-11-16

- [x] Separate the stable first-content summary shell from schedule, amounts, squad, purchase and diagnostic outputs on My Team, Today's market and Players.
- [x] Show actual/effective players, configured squad limit and reserved offer slots through the existing identity ledger; display **No more offers allowed.** at the known limit without treating unknowns as zero.
- [x] Share existing roster/history readers and the bounded transfer queue across summary pages; preserve durable database source reuse, original context/source clocks/completeness and manual preflights.
- [x] Focused regression, phone/desktop browser acceptance, offline lifecycle, deployment contract and performance review; actual checks and limitations recorded in `data_review_results.md`.
- [x] Implementation `90ac68e` committed/pushed; public server fingerprint, new summary output and exact inline CSS/JavaScript verified on the automatic production rollout.
- [ ] Authenticated hosted acceptance of the originally reported missing-box session. Public source fingerprints and synthetic tests do not certify this.

Contracts: [information disclosures](ui_information_disclosures.md). This is an existing-data presentation expansion; no migration, new dependency or transaction behavior.

## Title-free information notes — 2026-11-16

- [x] Remove redundant generated source headings through the shared page/dialog registry; review note producers across the app and retain meaningful message context.
- [x] Preserve timestamps, separators, error severity, Retry controls, output identity, context reset and pending/empty behavior.
- [x] Focused responsive browser checks, nine-page app audit, required offline lifecycle and proportionate performance review; record executed results in `data_review_results.md`.
- [ ] Hosted acceptance after deployment. No new capability, source request, database/persistence change, dependency or environment variable.

## Coach icon and account summary placement — 2026-11-15 Pacific

- [x] Place the coach status information icon beside Automatically hire coach, with expanded details below.
- [x] Put the existing balance/offers/after-offers/spending summary first on My Team, Today's market and Players; use the existing server visibility rule as its single owner.
- [x] Reproduce and fix the pending-error CSS class surviving a successful Shiny output recovery; preserve empty/pending icons and real failures.
- [x] Focused financial states/isolation regression, six responsive browser layouts and required offline lifecycle; performance review recorded in [review results](data_review_results.md), with [presentation contracts](ui_information_disclosures.md).
- [ ] Hosted acceptance after deployment. No new data capability, persistence schema, dependency or transaction behavior.


## Successful saved player availability — 2026-11-15 Pacific

- [x] Trace the opening-card expiry error through successful durable snapshots, the missing capacity completeness flag, codec restoration and card eligibility.
- [x] Publish verified completeness on new capacity results and strictly reconstruct legacy unknown capacity metadata; preserve every source/action deadline and failed/partial state.
- [x] Align ordinary-expiry button tooltips with existing explicit verification; check real codec/card recovery and production-record replay without transactions or database mutation.
- [x] Focused regression, offline lifecycle and performance review; see [player-card contracts](selected_player_module.md) and [review results](data_review_results.md).
- [ ] Hosted acceptance after deployment. No schema, dependency, cadence or purchase-policy change.


## Own-team filter and effective squad count — 2026-11-14 Pacific

- [x] All Players **Show players in my team**, unchecked by default, combines with existing filters and resets off; other tables retain their defaults.
- [x] My Team displays actual/effective totals together, using one identity ledger shared with purchase capacity; bought/leaving players and unknown/pending observations retain their domain meaning.
- [x] Focused known-answer/filter/transfer tests, phone/desktop browser checks, offline lifecycle and proportionate performance review. [Table contracts](players_table_module.md), [My Team contracts](players_in_teams_module.md), [official comparison](feature_comparison.md).
- [ ] Hosted acceptance after deployment. No new acquisition, persistence schema, dependencies or transaction automation.


## Empty/pending information icons — 2026-11-14 Pacific

- [x] Shared recursive empty-content detection and hidden dynamic placeholders; settled values reveal icons and empty/pending values hide them.
- [x] Typed pending validation and explicit UI flags suppress transient red/loading icons; read-only clocks populate while their details remain closed. Real settled failures retain diagnostics.
- [x] Offline visibility/notification transitions, existing regressions, six mobile/desktop/theme browser layouts and required lifecycle validation. Review: [information disclosure contracts](ui_information_disclosures.md).
- [x] Remove the departure legend in favor of affected-name tooltips, hide table selector columns while preserving row selection, and shorten the player-card market label.
- [ ] Hosted acceptance after application deployment. No source acquisition, schema/dependency or transaction-policy changes.

## Offer observation errors and transfer icons — 2026-11-14 Pacific

- [x] Distinguish complete successful persisted offer observations from failures/current freshness, preserving source clocks and manual-action eligibility; repair empty-roster offer metadata.
- [x] Place one player information icon to the right of the round timing label, with accessible expanded details below.
- [x] Focused codec/persistence/state/reconciliation tests, 320/390/1440px browser layout/performance checks, and required offline lifecycle validation. No new schema/dependencies, polling or source acquisition.
- [ ] Hosted application acceptance after deployment. Details: [My Team contracts](players_in_teams_module.md).

## Transfer panel copy — 2026-11-14 Pacific

- [x] Removed the requested generic observation explanation from incoming/leaving panels; source clocks and row observation details remain available. Focused disclosure/reload/observation-contract checks passed. This is a text-only presentation change with no API/database, cache, timer, or reactive-work changes.

## Account timezones — 2026-11-14 Pacific

- [x] Shared account-local `DD/MM/YYYY HH:MM TZ` presentation, browser initialization without geolocation, Spain fallback, durable user/admin overrides and cross-session reuse.
- [x] Focused conversion/persistence/isolation/failure checks, isolated schema/grants checks, 390/1440px real browser controls and offline application lifecycle.
- [x] Additive production DB migration applied; read-only server-role directory/grants verification passed.
- [ ] Application deployment and hosted browser validation.

See [timezone implementation and performance review](timezone_preferences.md).

Created: 2026-10-26
Status: Local implementation complete; production DB migrations applied and verified on 2026-10-27 UTC; application deployment pending. See data_review_results.md for executed evidence.
Project: /home/rstudio/workspace/futmondo
Authoritative application: /home/rstudio/workspace/futmondo/weapp2/Futmondo

## Objective and scope

Redesign retrieval, storage, caching, and reactive data consumption so Futmondo loads only the data it needs, shares that data across screens, and displays reliable historical records. Repair missing player-card points through the new data path. Remove prediction and automation features and their future development commitments.

This plan tracks the implemented redesign. Prediction, advisory optimization, and automation milestones in [the previous roadmap](v3_roadmap.md) are retired. Their application implementations have been removed; production database retirement was applied and verified on 2026-10-27 UTC.

| Retain | Remove |
| --- | --- |
| Authentication and account/league switching | Automated actions, policies, schedules, workers, and stored background sessions |
| Rosters, player profiles, official round scores and MVP results | Points, price, resale, and rival-bid predictions; model training and evaluation |
| Observed prices, transactions, standings, and finances | Smart Bid, generated trading recommendations, forecast-based rankings and planners |
| Official notifications and their player links | Predictive intelligence screens, optimizer/sandbox scenarios, recommendation-only alerts |
| Explicit manual transactions with current-state checks | Automatic coach preferences and unfinished hiring promises |
| Transparent descriptive statistics and historical accounting | Synthetic history and future promises to restore removed capabilities |

Ordinary data loading, caching, and saving observations obtained while the app is in use remain infrastructure. Unattended collection and scheduled business actions are excluded. Manual actions must remain explicit and must never be replayed automatically after an uncertain response.

Preserve factual historical records during migration. Unknown balances, dates, finality, and seasons remain unknown. Empty buyer/seller IDs retain the established Futmondo System counterparty meaning.

## Evidence and questions to resolve

The initial source investigation found the following review targets. The full audit must establish their runtime impact and the exact missing-history failure.

| Source | Finding | Review requirement |
| --- | --- | --- |
| [futmondo_functions.R](../futmondo_functions.R), `get_cached_data()` and `api_cache_key()` | Cache scope is inferred from caller/session context; entries have no capacity limit or expiry eviction. | Inventory key construction, retention, freshness, and account/session isolation. |
| [server.R](../server.R), refresh and collection observers | Shared refresh invalidates many consumers and starts account collection. | Measure actual request fan-out and identify necessary resource-specific refreshes. |
| [background_runtime.R](../background_runtime.R) and [supabase_connector.R](../supabase_connector.R) | Cooperative collection stages still execute synchronous HTTP and can contain several requests. | Measure event-loop stalls; distinguish deferred work from genuinely non-blocking I/O. |
| [supabase_connector.R](../supabase_connector.R), history readers | Some readers make a single request; `supabase_read_all()` pages through broad histories with offsets. | Verify completeness, row limits, query scope, ordering, index use, and incremental reads. |
| [Selected_Player_Module.R](../Modules/Selected_Player_Module.R), points trace selection | The first nonempty stored source can suppress more complete live history; aggregate snapshots can become apparent round scores. | Reproduce missing and incorrect points with known-answer fixtures. |
| The same card module and round-history reader | Season/scoring context is omitted from the card query; absent timestamps can discard valid round scores; chart and recent-points paths duplicate selection. | Establish one context-aware history contract and refresh path. |
| Prediction/intelligence/runtime modules | Factual helpers and manual-action checks share files with features being removed. | Extract retained dependencies before deleting modules. |

The working tree already contains changes. Capture the existing state and preserve unrelated edits; use scoped diffs rather than repository resets.

## Target architecture

Keep R Shiny and Supabase on the existing Posit Connect Cloud free-plan deployment. Introduce explicit boundaries within the application before considering additional infrastructure.

| Boundary | Responsibility |
| --- | --- |
| UI modules | Render shared reactive data and submit explicit user intents; no independent persistence or hidden network writes. |
| Session data service | Own selected context, resource state, refresh generations, dependency invalidation, and the shared player-card view. |
| Resource cache | Store bounded, context-keyed results and share pending reads for identical resources. |
| API adapters | Fetch and normalize Futmondo responses with explicit timeouts and read retry rules. |
| History repository | Query and reconcile persisted observations using scoped filters and deterministic ordering. |
| Persistence coordinator | Batch already-acquired observations, record acknowledged outcomes, and retry eligible writes without duplicate history. |

### Retrieval and cache contracts

- Pass context explicitly. Keys include the resource and every dimension that changes its meaning or access: account, league, team, player, season, scoring version, and normalized query parameters where applicable.
- Keep authenticated state isolated by default. Share genuinely public catalog data only after verifying its semantics and access. Reject missing context for private resources.
- Return one consistent resource state: data, source, observed time, fetched time, freshness, completeness, and error status. Distinguish valid empty results from unavailable data.
- Reuse fresh results across consumers. Coalesce simultaneous identical reads. Separate API transport caching from derived-view recomputation.
- Define freshness per resource: mutable cash/offers differ from catalog identities and finalized historical rounds. Use baseline evidence to choose durations, stale-data limits, entry/byte caps, and eviction rules.
- Retain source timestamps through joins and caching. Display stale factual data with its age when appropriate; revalidate the inputs needed for a manual transaction.
- Invalidate only affected resources after acknowledged changes. Refreshing a card must not clear the entire account cache.
- Ignore late responses from earlier account/league generations. Cancel session-owned work on logout or session end.
- Keep the countdown clock local. Network refresh cadence must not follow per-second rendering or inactive tabs.
- Validate a hosting-compatible non-blocking HTTP approach in milestone M2. Timers, `tryCatch()`, and smaller batches alone do not establish responsiveness. Do not assume permission to create child processes, persistent workers, or cron jobs.

### Storage and history contracts

- Separate shared identities, current league state, and history. Retain only tables and fields required by the factual/manual product.
- Identify a player-round result by league, player, season, scoring version, and round. Track observation revisions and choose the latest valid revision within that context; never deduplicate solely by round number.
- Preserve source/event identities and observation timestamps. Retried writes are idempotent; unchanged cached reads do not create new history. Distinguish meaningful point corrections from ingestion duplicates.
- Query only required columns, players, and time/round windows. Use a stable total ordering and deterministic pagination; detect partial results rather than silently accepting a server row cap.
- Design indexes from actual filters and query plans. Use small realistic datasets and a pagination-boundary fixture before large benchmarks.
- Persist existing fetched observations instead of reacquiring the same resources to save them. Batch compatible writes, bound queued work, and distinguish queued, acknowledged, failed, and interrupted saves.
- Live factual views remain usable when persistence is unavailable. Saving failure must not erase usable API data or be reported as a successful save.
- Use explicit access grants and appropriate private-data protections in migrations. Confirm the deployed schema and privileges rather than assuming repository SQL has been applied.

### Player history contract

Use one shared history view for the card chart and recent-points panel. Reconcile stored and API observations by context and round, with explicit source precedence, completeness, revision, and finality rules.

A partial database history must not prevent retrieving missing rounds from the API. Valid round scores remain visible without timestamps when the round is known. Zero and negative scores are valid. Missing participation and missing scores must not become zero. Provisional scores must remain clearly identified.

Remove cumulative-total-to-round-score fallbacks rather than differencing totals with unknown coverage or corrections. Remove fabricated valuation curves and default historical prices. If evidence is missing, show a clear empty or partial-history state. Unknown season/scoring records must not be silently combined with known contexts; define their display or quarantine treatment in M2.

## Milestones and dependencies

Local implementation and release preparation completed on 2026-10-26 (America/Los_Angeles). Evidence and remaining production-only checks are recorded in [data_review_results.md](data_review_results.md). M1–M6 local deliverables are complete. The subsequent production database rollout is complete; application deployment remains pending. See [production migration evidence](production_migration_20261027.md). Controlled fixture budgets replace an unavailable end-to-end production baseline; no production speedup or hosted smoke-test claim is made.

| Milestone | Depends on | Deliverable | Exit criterion |
| --- | --- | --- | --- |
| M1 Audit and baseline | None | Data-flow inventory, removal dependency map, reproducible baseline, ranked findings | Every retained screen has a traced read/write path; the player-history failure is reproduced or its unresolved evidence is recorded. |
| M2 Architecture and contracts | M1 | Resource/cache policy, history contract, schema mapping, transport feasibility result, performance budgets | Design decisions and measurable targets are recorded; hosting constraints are satisfied. |
| M3 Remove excluded features | M2 | Factual helper extraction and complete feature/dependency/documentation cleanup | Retained app starts; prediction and automation entry points and future commitments are absent. |
| M4 Shared data layer and player card | M3 | Data service/cache/repository foundation and repaired player history | Card history meets known-answer and request-count checks through the new architecture. |
| M5 Migrate remaining consumers and storage | M4 | Migrated modules, batched persistence, tested migration and rollback artifacts | Remaining retained flows use the shared contracts; staging preserves factual records. |
| M6 Integrated verification and release preparation | M5 | Test results, before/after measurements, deployment manifest, release/rollback instructions | Local completion criteria pass within documented fixture limits; production rollout is separately pending. |

### M1 Audit and baseline

- [x] Inventory endpoint callers, cache keys, reactivity, timers, database queries, writes, table dependencies, and unused paths for every retained screen.
- [x] Trace player history from summary/match endpoints through normalization, persistence, reads, reconciliation, refresh, and rendering.
- [x] Inspect deployed schema/version, row counts, player-round coverage, representative query plans, and failure states with read-only access. Record access gaps without replacing evidence with assumptions.
- [x] Establish cold/warm navigation, player-card, manual-refresh, league-switch, and failed-request scenarios using controlled fixtures first.
- [x] Record controlled request counts, transferred bytes, dispatch/blocking samples, cache caps, write/queue invariants and UI responsiveness. End-to-end production latency and total process-memory comparisons remain unmeasured; see the results limitations.
- [x] Rank issues by correctness, observed user delay, unnecessary traffic/storage, and implementation cost.

### M2 Architecture and contracts

- [x] Finalize the target boundaries above and map existing helpers into them.
- [x] Define source authority, history completeness, revision precedence, season/scoring isolation, and unknown-data behavior.
- [x] Set numerical cache caps, freshness rules, request budgets, and latency/responsiveness targets from M1; record the measurement environment.
- [x] Prove the chosen I/O mechanism can keep the Shiny session responsive under delayed requests without unsupported hosting features.
- [x] Specify schema changes, indexes, access grants, batched-write identities, retained tables, and retirement candidates.
- [x] Identify the minimal fixture and regression additions needed for meaningful uncovered risks.

### M3 Remove excluded features

- [x] Extract factual finance, acquisition-cost, identity, position, observation, and roster-validity helpers used by retained flows.
- [x] Remove prediction/automation engines, UI tabs, server wiring, forecast-dependent team features, recommendations, coach preferences, scripts, configuration, and model-only persistence calls.
- [x] Separate historical collection cursors from obsolete subscription/scheduler structures before removing those structures.
- [x] Remove prediction-only dependencies, assets, fixtures, and tests; retain factual assertions from mixed suites.
- [x] Rewrite README/module documentation and replace the previous roadmap with the factual/manual scope. Update `Agents.md` to track this plan, reflect the new data boundary, and explicitly exclude future prediction and automation development.
- [x] Clean fresh-install schema and deployment file lists. Preserve already-applied migration history; use forward migrations for existing installations.

### M4 Shared data layer and player card

- [x] Implement explicit context, resource state, bounded caching, shared pending reads, targeted invalidation, and session/generation lifecycle handling.
- [x] Implement scoped player-history reads and reconciliation using the M2 contract.
- [x] Route chart and recent-points consumers through one reactive source; retrieve only missing/stale data.
- [x] Remove synthetic history and aggregate-points fallbacks; render honest loading, partial, unavailable, and empty states.
- [x] Verify direct, roster, market, and notification entry paths; reopen, refresh, switch leagues, and logout.
- [x] Independently verify a small known-answer score/revision example before migrating other modules.

### M5 Remaining consumers and storage

- [x] Migrate rosters, market/manual actions, finances/countdown, standings, rivals, plots, official notifications, and MVPs to the shared data boundary.
- [x] Replace broad account collection with bounded recording of demanded observations and explicit refresh work.
- [x] Implement incremental reads and batched idempotent writes; verify persistence failures do not block usable factual views.
- [x] Rehearse schema migration and backfill on an isolated or staging database, including grants, row reconciliation, interrupted execution, and repeated execution.
- [x] Prepare retirement and rollback artifacts for forecast/model/scenario/automation objects after confirming no retained callers or factual dependencies remain.

### M6 Verification and release preparation

- [x] Run the smallest relevant focused suites during implementation, then the required cross-cutting Shiny lifecycle harness.
- [x] Inspect desktop/mobile player cards and retained navigation, including slow and unavailable data.
- [x] Verify controlled cold/warm/refresh, coalescing, context and failure fixtures against recorded budgets; compare synchronous/async blocking with the same delayed endpoint. Report cache/queue caps separately from unmeasured process memory and production throughput.
- [x] Search executable source, configuration, bundles, dependencies, and active documentation for excluded feature paths. Do not confuse preserved migration history with runnable functionality.
- [x] Regenerate and inspect the manifest when dependency changes require it.
- [x] Deliver a scoped diff, migration/rollback instructions, results, and remaining deployment constraints. Mark production rollout complete only after actual deployment and smoke checks.

## Availability follow-up — 2026-10-29

Status: **the prior UI correction is visible in user screenshots, but the account symptoms persist. The follow-up request-contract correction and diagnostic checks are complete locally; redeployment and hosted verification remain pending**.

- [x] Reproduce My Team failures from empty optional market metadata and failed club enrichment; preserve a valid roster and source names/logos.
- [x] Handle optional null player fields without losing market/catalog rows; distinguish failed reads from verified empty results and keep unknown money unavailable.
- [x] Reuse Today’s finance snapshot for its team-value box and clarify the balance-after-offers warning.
- [x] Complete focused parser, cache/request-budget, Today, finance, and offline lifecycle checks; review performance impact.
- [x] Review the continued incident logs; distinguish asynchronous replay progress from measured HTTP requests.
- [x] Correct the seven factual-read scalar JSON envelopes and verify actual async roster/market/pagination requests.
- [x] Preserve safe failure categories/references across nested reads; bound and deduplicate diagnostic logs.
- [x] Run focused regression and required lifecycle checks; record request, cache, and responsiveness evidence.
- [ ] Redeploy the follow-up correction and verify the reported Today/My Team account symptoms against the live application.

See [availability behavior and parser checks](player_data_availability.md) and [integrated review results](data_review_results.md#availability-correction-2026-10-29). The reported live payload was not captured, so the exact incident trigger is not established by the offline reproductions.

## Acceptance and verification

| Area | Required evidence |
| --- | --- |
| Warm reuse | Reopening a fresh card or switching between consumers of the same fresh resource issues zero additional API/history requests for that resource. |
| Request ownership | Multiple consumers requesting one uncached resource share one pending fetch within the session; explicit refresh uses the documented resource budget. |
| Reactive behavior | Countdown ticks and inactive tabs do not independently start network reads or writes; delayed-request fixtures verify continued UI responsiveness. |
| Cache bounds | A multi-league/player navigation fixture remains within configured entry/byte caps and evicts expired/unused data. |
| Isolation | Account and league changes cannot display or apply stale prior-context results; logout cancels session-owned queued work. |
| Historical points | Known results match by round across partial sources, corrections, zero/negative values, missing dates, repeated round numbers, and incomplete round catalogs. |
| Honest history | No cumulative totals represented as round scores, fabricated valuation series, or invented zero scores. |
| Storage correctness | Replay creates no duplicate factual records; corrections survive; pagination returns all intended rows with stable ordering. |
| Failure behavior | Timeouts, stale data, missing database configuration, and failed writes remain distinguishable; no uncertain manual action is retried automatically. |
| Feature removal | No executable prediction/automation paths, model-driven recommendations, scheduler configuration, or active future commitments remain. |
| Performance | Baseline comparisons satisfy the numerical budgets defined in M2, without weakening freshness or correctness. |
| Migration | Staging reconciliation preserves factual histories and access boundaries; interruption/retry and rollback procedures are exercised. |

Reuse existing focused coverage where relevant:

- `test/test_player_trend_plot.R`, `test/test_player_profile_endpoints.R`, and `test/test_recent_points_average.R`.
- `test/test_history_persistence.R`, `test/test_data_contracts.R`, `test/test_background_sync.R`, and `test/test_catalog_sync.R`.
- `test/test_notification_player_details.R`, `test/test_session_resource_ownership.R`, and affected manual-transaction tests.
- `test/test_deployment_contract.R` and `test/test_observation_migration.cjs` where retained deployment/schema contracts apply.
- `Rscript test/test_shiny_simulation.R`, which invokes the offline application lifecycle harness, after cross-cutting integration changes.

Add focused tests only for meaningful gaps, particularly cache eviction/context, source reconciliation, request coalescing, and pagination. Use independent known-answer calculations for score transformations. Retire obsolete behavior assertions rather than retaining features merely to satisfy old tests.

## Migration and rollback sequence

1. Record the working-tree baseline, deployed application version, schema state, and a restorable database backup.
2. Apply additive staging changes and preserve original factual records; backfill only where context can be established.
3. Validate keys, revisions, counts, representative history, and access grants. Keep unresolved records separate with an explicit reason.
4. Cut retained readers/writers over to the new contracts and reconcile results before retiring old structures.
5. Remove unused feature objects through a reviewed forward migration. Keep backup/restore instructions and avoid cascading deletion of factual history.
6. Release only after the verification gate. Restore the compatible factual application/schema path if a check fails; do not reactivate automation as a rollback side effect.

Implementation is authorized. Production migration, destructive retirement, and deployment remain separate execution steps. Prepare concrete scripts, verification evidence, and rollback material before any required approval for those actions.

## Responsibilities and tracking

The primary agent owns requirements, architecture decisions, scope control, and final review. Sol 6.1 handles substantial implementation. Use Luna for a bounded unresolved investigation only when it helps; use independent targeted validation for changed historical transformations and isolation behavior. No fixed agent count or repeated review cycle is required.

Record each milestone as planned, in progress, blocked, or complete, with its completion date and evidence links. Record code completion separately from staging and production rollout. Do not mark a milestone complete on static review alone when its exit criterion requires runtime evidence.

Decisions are recorded in `docs/data_service.md` and `docs/data_review_results.md`. No context is inferred from the calendar; incomplete history stays partial. Local curl/later transport needs no child process or persistent worker. Hosted rollout and production concurrency remain separate verification steps.

## Technical references

- [Shiny non-blocking operations](https://shiny.posit.co/r/articles/improve/nonblocking/) for the distinction between scheduling work and keeping the event loop responsive; its separate-process example is not assumed available on this hosting plan.
- [Supabase query limits](https://supabase.com/docs/reference/javascript/select) and [ordered pagination](https://supabase.com/docs/reference/javascript/using-modifiers-range) for completeness checks; the application uses REST through R rather than the JavaScript client.
- [Supabase explicit Data API grants](https://supabase.com/changelog/45329-breaking-change-tables-not-exposed-to-data-and-graphql-api-automatically) for new-table access during migration.


## Follow-up: progressive opening — 2026-10-30

Local implementation separates asynchronous authentication, primary Today content, optional enrichment, and independently loaded player-card sections. Browser flushing is part of acceptance: an observer must not return its pending request promise. Recent rounds combine points and results only when source association is established, with one explanation for missing finality evidence. No automated/prediction features are added.

See `docs/progressive_loading.md` for runtime behavior and `docs/data_review_results.md` for measured verification and remaining limits. Production deployment/latency verification is separate from local implementation. HAR inspection of actual per-player finality fields is deferred until the user supplies captures from the other machine; missing evidence stays unknown in the meantime.

Current-player round display correction: use the shared selected-player request context and round number for live points/matches when optional identifiers are absent. Keep explicit contradictions and saved-only historical context checks. See the review results for regression and mobile verification.

Recent-average correction: average observed scores regardless of finality and allow the separately scoped unknown context; changing N reuses the same bounded history read. Full coverage for players without recorded round observations remains dependent on verifying the fitness-array contract in the forthcoming HAR.

Navigation simplification: consolidate market listings under Today and retain the bid filters there; remove the separate Market tab and server instance.

Older-round display correction: associate loaded point rows before applying display limits and show up to 50 available rounds in the card. Completeness of the production history archive remains a separate verification/backfill concern, not established by this UI correction.


## League round matrix and active-session initial fill

Supersedes the earlier observed-games average correction: calculate the last N consecutive observed league rounds from one scoped player/round matrix. Load the latest-observation view in a bounded batch, retrieve source player summaries with at most two requests in flight, persist acquired scores, and reread the matrix once writes drain. Changing N performs no IO. The initial fill visits the active league catalog, prioritizing the visible table; it stops launching work on navigation/logout and resumes from shared cache or saved complete history. Missing scores stay unknown. No scheduled automation or prediction is introduced.

The migration has been applied; see `round_points_matrix.md` for schema, verification, performance bounds, and source-coverage limitations. Unknown season/scoring remains isolated, so permanent reuse cannot be assumed until source context is verified. Deployment and authenticated Futmondo backfill are separate from the completed SQL migration.


## Follow-up: shared balance and verified banner warnings — 2026-10-30

Local implementation complete: the server owns one primary team-information state and one market state and passes them to Today. The banner calculates display finances from these shared states, so an optional composite finance failure cannot blank already available cash. Red indicates only a fresh confirmed nonpositive cash/projected balance; unknown/loading/stale/failed data remains neutral and clearly labeled. The reservation is `max(withheld,outgoing offers)` and missing fields remain unknown. Full manual-action preflights are unchanged.

Performance and acceptance checks are recorded in `data_review_results.md`: one team/market read, no clock/navigation refetch, focused stale/context and manual-safety checks, mandatory offline lifecycle, and 360/390-pixel browser checks. Hosted account responses and Posit deployment remain separate verification steps.


## Follow-up: stable round-history retrieval and table publication — 2026-10-30

Local implementation and focused acceptance are complete. Keep acquisition/progress independent from the rendered table, publish table-player score snapshots in bounded five-second intervals or when the visible group settles, and ignore unrelated catalog completions unless the league-round anchor changes. Retain completed/empty acquisitions across view navigation. Reuse exact-context recent saved rows after a live source probe, requiring an observation for that probe round without demanding every earlier round. Known context uses a 24-hour observation window; unknown context uses one hour and remains explicitly unknown. Missing scores retain incomplete coverage.

The progress text has a stable DOM node below the average input. The primary browser comparison reduced additional table updates from 72 to two over the same 15-second/83-player fixture. Focused controller checks (33), arithmetic checks (9), and the mandatory offline lifecycle (13 checks plus eight pages) passed; see `data_review_results.md`. Database schema and request concurrency are unchanged. Hosted deployment, authentic account API responses, persistence acknowledgment, and production timings remain separate verification steps.

## Follow-up: one shared saved round dataset — 2026-10-30

Local implementation supersedes the per-module/probe-based reuse above. A root-session controller loads the league's score/check union view once, joins each page's visible players locally, and shares acquired observations and progress across module namespaces. Fresh explicit successful checks, including empty results, and explicitly bounded legacy observation reuse avoid a blanket API replay. Missing per-round appearances do not imply an unfinished source request. Manual Refresh forces current table IDs only and survives temporary optional-content hiding.

The immutable success-check migration is applied; [the migration report](round_dataset_migration_20261030.md) separates live SQL verification from deployment. Ordered score chunks must all succeed before a success marker is submitted or acknowledged. Failed/canceled writes never create a successful check. Account replacement/logout clear root state, known/unknown season and scoring stay separate, API concurrency remains two, write backpressure is event-driven, and stored/live score retention is bounded. No scheduled collection, stored login, prediction, or transaction automation is introduced.

Acceptance evidence and remaining hosted limitations are in `data_review_results.md`; the full interfaces, reuse windows, bounds, and cancellation behavior are in `round_points_matrix.md`.


## Follow-up: persist verified last-five league rounds — 2026-10-30

Local implementation maps the user-confirmed oldest-to-newest fitness vector to explicit rounds only after a matching fresh player-summary probe establishes a unique latest-round anchor for the exact source snapshot/context. An agreeing saved window skips that probe. The active table rows and already-fetched catalog share this bounded mapping; an incomplete legacy window can therefore be filled without a per-player API replay. Database maxima and upcoming/current-round arithmetic never establish write identities. Ambiguous patterns, missing timestamps, conflicting context, and late short vectors remain unresolved.

Observation-only chunks preserve source timestamps, zero/negative/NULL positions and newer corrections, and never manufacture full-history check metadata. Failed chunks wait for explicit Refresh, bounded buffers deduplicate retained work, and N>5 can still acquire older histories. The dynamic average is the first data column after Name, displays only numbers or blank missing values, and supplies the shared tables' default descending sort with blanks last. No migration, dependency, deployment, or authenticated backfill is part of this change. Focused known-answer/controller checks, independent validation, the offline lifecycle and the primary synthetic browser evidence are tracked in `data_review_results.md`.

## Rival cash accounting — 2026-10-31

Implemented a root-session DB-first rival ledger, numeric descending cash table without opening-cash column, league-specific user-confirmed €300M fallback, immutable account/league/season evidence, full versioned ideal-XI snapshots and correction-aware payment identities. Notifications trigger rechecks rather than payments. Historical eligibility and verified settlement adapters remain conservative where actual Futmondo contracts are unavailable; exact rival coverage is not marked complete. See [rival_cash_accounting.md](rival_cash_accounting.md) for interfaces, limits and gaps, and [rival_cash_migration_verification.md](rival_cash_migration_verification.md) for primary-agent deployment/database checks.

## Implemented locally: automatically hire coach on login — 2026-10-31

Status: implemented locally. Explicitly requested by the user as a narrow exception to the previous removal of coach automation. See [coach and round-award interfaces](coach_and_round_awards.md). Hosted deployment/authenticated hiring are not verified.

- Show **Automatically hire coach** on Lineup. The control moved from Today on 2026-11-24; the browser preference still resolves at sign-in even when Lineup is hidden. Default it to enabled for a new preference; remember an explicit disabled choice for subsequent logins, scoped to the account and championship. Resolve the preference before starting the action. Disabling it stops any action that has not been submitted.
- After each successful login, for the selected championship and the user's own team, reuse the fresh shared team-information response to inspect `staff.coach`. The supplied `hirecoach` capture shows `0` before hiring and `1` in a subsequent information response. A confirmed hired state causes no mutation; unknown, stale or failed reads do not authorize hiring. Do not fan out to all championships or trigger hiring on navigation, refresh or timers.
- Confirm the league permits the captured coach mode using its configuration. The capture has `configuration.enableCoach = "automatic"`; other modes require a verified contract before support.
- The captured action is `POST /1/userteam/hirecoach`, with query `{championshipId, userteamId, roundId: null, type: "coach"}` and the usual server-held authentication header. The response has `code = "api.general.ok"`. Its embedded `coach` field is still `0`, so verify completion by refetching team information: the capture's subsequent `staff.coach` is `1`. Do not infer failure from the mutation's embedded staff value.
- Use a dedicated asynchronous mutation path, separate from the replaying read adapter. Guard against duplicate login observers/concurrent submissions for the same account/team; recheck fresh status before submission and invalidate late callbacks after logout or account/league changes. Submit at most once per login context. An ambiguous timeout requires a status read, never an automatic mutation retry.
- Keep Today usable while checking/hiring. Show concise status in the Lineup information panel, including checking, hiring, hired, disabled, unavailable and failed. Refresh only affected team/staff/balance state after success. Do not block the first-page render or redraw player tables for coach progress.
- Acceptance: synthetic captured-shape tests for default enabled, remembered opt-out, already hired, unknown state, unsupported mode, success followed by confirmed status, ambiguous response, duplicate callbacks, logout/context switching, and a new login. Verify delayed requests keep the event loop responsive; run the mandatory offline lifecycle harness. No real hires in tests. Review request volume: reuse the initial shared read, at most one hire plus one confirmation read when needed, no polling loops or per-player work.

The raw `hirecoach` capture stays private and outside Git/deployment bundles. This milestone authorizes only login-time coach hiring; it does not restore trading automation, prediction features, or unattended workers.

## Implemented locally: Admin round-awards retrieval and rival reward reconciliation — 2026-10-31

Status: implemented locally; source and hosted verification limits remain explicit. User supplied a successful dreamteam response and confirmed that its round is still in progress. This supersedes the earlier missing-successful-response limitation; historical-round success and final settlement still need verification.

1. **Use the observed endpoint contract.** Request `POST /1/userteam/dreamteam` with query `{championshipId, type: "dreamteam", round: round_id}` and server-held authentication. `answer.players` is the full ideal XI; `answer.mvp` identifies the single MVP by player ID. Store the request round ID with the response because the answer does not repeat it. Preserve selected roles, points, formation, pointSystem/custom scoring context and observation time. Resolve round numbers/season from explicit catalog metadata, never calendar arithmetic. Do not use nightmareteam data for rewards: its supplied response also contains high-scoring players and an MVP, and its meaning is not established.
2. **Show award coverage in Admin.** Bulk-read saved selections for the selected account/league/season and join the round catalog locally. Show each round's number, selection coverage, MVP, last fetched time and persistence status. Distinguish missing, provisional/in-progress, finality unknown, and confirmed final using verified source evidence. Saved is a storage state, not proof of finality or payment. The submitted current-round selection must remain provisional; missing finality fields must never mark every historical round provisional.
3. **Add explicit retrieval controls.** Show **Retrieve missing round awards** when round selections are missing. Queue one request per missing round ID, validate unique player IDs and a matching MVP ID, and record malformed/empty/error responses as unresolved without erasing a valid saved selection. Offer **Refresh provisional or changed rounds** and selected-round refresh to revisit postponed matches or corrections. A publication notification requests a recheck; it does not prove final settlement. Historical retrieval must be validated with a completed-round response.
4. **Confirm durable saving.** Reuse the existing immutable award-evidence storage and latest-snapshot view; add a narrowly scoped migration only if necessary for scoring context/finality metadata. Keep whole-selection revisions so a corrected XI replaces prior membership instead of accumulating players. Repeated identical data must not duplicate rewards. Show separate fetched, saved and failed counts; confirm saved coverage only after database acknowledgement/readback. Save failures leave live data available and offer explicit retry of the failed work.
5. **Recalculate rival estimates from shared evidence.** Use championship-specific reward configuration, the saved XI/MVP, verified historical rival eligibility and observed movements. Count each applicable ideal-XI and MVP component once; actual payments replace corresponding estimates. Revisions must also remove outdated recipient bonuses. Keep unfinished-round awards separate from credited cash. Update the numeric sortable rival cash column and its coverage/details after a batch completes; saved awards alone must not promote an estimate to a confirmed balance. Continue to expose missing historical eligibility, ranking allocation or payment coverage. Reconcile with accessible own-team cash without invented balancing adjustments.
6. **Keep retrieval responsive and bounded.** Reuse the root-session award cache and one bulk coverage read. Run at most two round reads concurrently under the existing global request budget; persist bounded batches with backpressure. No per-player API requests, repeated history reload on login, background schedules or table redraw per saved player. Keep progress independent of tables; publish result batches or completion. Stop launching work on leaving Admin/logout/context change, discard stale callbacks, and resume from saved coverage when explicitly requested.
7. **Acceptance and delivery.** Use sanitized synthetic fixtures matching the supplied structure: full XI plus single MVP, different round IDs, current-round provisional state, unknown finality, corrected/removed selections, partial failures, durable-save failure/retry, repeat clicks and account/league/season/scoring isolation. Independently verify known-answer rival rewards and duplicate-payment prevention, including postponed-round corrections. Measure delayed-request responsiveness and bounded request/render counts; run the offline lifecycle harness. Document actual checks and source limitations, update the deployment manifest for runtime changes, and keep raw captures/credentials out of Git and deployment.

Completion means Admin can retrieve and durably confirm missing round selections and rival estimates use those saved awards with explicit eligibility/payment coverage. It does not mean every rival's exact cash is known merely because all XI lists are saved. The coach-on-login milestone above is implemented locally. Tests and limitations are tracked in [the integrated results](data_review_results.md) and [runtime interfaces](coach_and_round_awards.md).


### 2026-10-31 reload and award-catalog corrections — implemented locally

- Remove minute-based banner market/team/round refresh; retain the visual countdown, explicit Refresh, targeted retries and transaction invalidation.
- Update existing player table data for new averages without remounting on progress or source timestamps; preserve page/search/filter state. Visible non-average changes regenerate the R-formatted cell payload.
- Stop hidden history clients from demanding table sources.
- Treat captured compact future/next statuses as unverified; explicitly hydrate missing round numbers from identity-checked match-list reads, reuse scoped saved numbers and show distinct IDs until resolved.
- Verify historical match-list query acceptance on the hosted account separately; no live transaction or database migration is part of these corrections.

### 2026-10-31 missing Rivals table — implemented locally

Resolve the selectable team directory independently of financial and award readiness. Pending Shiny read conditions cannot interrupt saved/seed completion callbacks. A late directory starts only unscheduled team reads; one cancelable trailing publication delivers coalesced updates without polling. Show loading/unavailable guidance instead of an unexplained empty panel; preserve unknown cash and existing accounting rules. Focused regression, offline lifecycle and actual-app synthetic browser results are recorded in `data_review_results.md`; hosted account verification remains separate.


### 2026-10-31 continued missing Rivals display — bounded resilience implemented locally

Keep a native team selector independent of the financial Reactable, backed by the already fetched directory and stable account/league-scoped IDs. Preserve an empty initial selection and explicit scouting requests. Report real team/pending-task counts; catch financial build, formatting and fulfilled-callback processing failures, retain safe directory rows and report redacted diagnostic references. Do not change accounting rules, add polling, or infer that a detailed widget rendered successfully from data readiness. Captured-shape replay and synthetic malformed-data regressions are local evidence; the hosted blank-widget cause remains unconfirmed pending its runtime diagnostics.


Selected-rival summary correction (2026-10-31): budget cards reuse the shared league ledger estimate and confidence, with expandable evidence gaps. Position uses the observed API position or total-points rank (ties share rank), explicitly labeled. No additional API/DB requests, timers, caches, or accounting changes; bounded ranking over the league directory and one ledger-row lookup. Historical reward settlement/eligibility integration remains incomplete; this change does not certify estimates or validate hosted data. Focused regression and offline lifecycle checks recorded with delivery.


### 2026-10-31 rival balance reconstruction — implemented locally

Connect the actual `/1/userteam/rounds` source and persisted historical `/1/userteam/roundlineup` snapshots to point, per-round ranking and XI/MVP subtotals. Present the reconstructed numeric balance as the rival result; an official private budget is optional. Reuse the existing scoped evidence table with typed payloads and full per-team snapshot replacement. Use the official ranking calculator, top/flop mapping and tie-sharing rules; exclude known negative starts and open rounds. Reuse saved final lineups and refresh only changed round signatures with bounded concurrency. Keep current-rule and absent ownership/manual-adjustment gaps explicit, including exact unassigned award round/player IDs. Historical roster-only award eligibility remains unconfirmed; no current-roster or undocumented cutoff inference is permitted. Source contracts and local verification limits are recorded in the accounting and review documents.


Admin league settings (2026-10-31): added a read-only, mobile-stacked explanation of starting cash/squad, round rewards and ranking distribution, market auction duration/listing count, and squad/league limits. Explicitly distinguishes API configuration from the user-confirmed opening-cash fallback and missing from zero/false. Only documented fields are displayed. Server passes existing selected league and primary team resource states; no extra API/DB queries, timers, persistence, cache or authorization changes. Rendering is bounded to 17 small setting rows. Focused display checks and mandatory offline lifecycle verification accompany delivery; live configuration/deployment remains unverified.

### 2026-10-31 rival running cash — implemented locally

Use one per-team ledger for the reconstructed league amount, selected-team budget and transaction history. Apply opening cash once, signed source transfers/adjustments and non-overlapping reward components. Calculate each balance on the complete ledger before display filtering/sorting. Keep actual dated movements separate from components without payment dates; undated reward rows show calculation subtotals for reconciliation and never invent payment chronology. The final subtotal is the reconstructed estimate. Preserve missing/zero/negative values and explicitly excluded ambiguous opening allocations. An accessible observed balance stays separate with freshness and discrepancy; it cannot replace or synthetically balance the reconstruction. Transfer summary cards and pivot reuse shared source data. No new retrieval, persistence, polling or schema change is required. Verification and performance measurements are in `data_review_results.md`; hosted account verification remains separate.


Pending offer-error presentation completed with the running-ledger change: market bids and direct offers translate the squad-cap API code into an actionable explanation, wrap on narrow screens, and remain until dismissed. Unknown codes receive a readable fallback; uncertain outcomes advise checking existing offers before retrying. No submission, clause-buyout, preflight, persistence or network behavior changes. Performance impact is limited to notification text/style. `test/test_offer_error_messages.R` passed; combined offline lifecycle passed. No live offer or hosted/mobile verification was performed.


Inflow breakdown (2026-10-31): transaction history shows total positive inflow split into player sales and bonuses, with other credits separately when present. Starting cash, excluded ledger entries and expenses are not inflow; undated estimates are included and labeled. Missing amounts retain a partial-data notice. The squad investment card now labels sales explicitly. `rivals_inflow_totals()` is a single linear pass over the existing shared ledger, with no API/DB reads, writes, caches or timers. Focused running-balance regression covers known-answer 30 sales + 15 bonuses + 7 other = 52 inflow, exclusions and missing values. No accounting formula changes; full lifecycle/browser/live deployment checks are not rerun for this localized display change.

- Implemented locally: rival outflow split into market and clause purchases, with ambiguous purchases and other debits separately reconciled to total outflow. No new data requests or migrations.

### Seven-day remembered browser login — implemented locally; hosted activation pending (2026-11-01)

- Added initially-unchecked browser opt-in, encrypted server-only authentication records, protected HttpOnly cookies, asynchronous restoration, fixed expiry, truthful retry/revocation feedback and account-switch/logout cancellation.
- Reuses the validated league response for startup; preserves the coach preference handshake. Ordinary login works without remember configuration. No scheduled job, polling, unattended harvesting or password persistence.
- Additive schema includes hash and expiry indexes, RLS and server-role-only grants. Production schema was applied separately; hosted secrets, Posit/Android cookie smoke testing and activation remain pending. See `docs/data_review_results.md` and `docs/login_module.md`.
- Exit criteria: focused security/browser/lifecycle checks, independent targeted review, verified production table permissions, and a separate hosted cookie check before setting the explicit enable flag.
- 2026-11-02 follow-up: user reports hosting key/enable variables configured and browser opt-in checked. Fixed locally: saved-access success/failure now stays visible above all page tabs after automatic navigation to Today. Browser regression uses the real dashboard layout with synthetic success/failure and mobile visibility checks. Hosted cookie issuance/restoration remains unverified; configuration alone does not establish that it worked.

### 2026-11-01 rival cash reconciliation — implemented locally; classification migration applied

- Include starting cash once in inflow; use the same ledger for all totals, running cash and rival summaries. Preserve numeric amounts independently of transfer-method coverage. Separate ordinary/clause sales/purchases, position, point, MVP and Best XI rewards.
- Normalize observed saved/live movement types and preserve source fields; replace false assumed pressroom methods with nullable unknown and protect legacy replay/adoption. Share confirmed classifications across buyer/seller through strict unique evidence matching, with one-second recording jitter only.
- Correct the missing `roundlineup` asynchronous read permission so the existing bounded historical eligibility queue works. Group award calculations with player details and date reconstructed position/MVP/XI rows only from unambiguous recorded settlement anchors. Split rounds retain separate recorded events and undated phase-unverified estimates; no duplicate full rewards or invented timing.
- Production classification migration applied and financial/identity digest verified separately. Historical ownership/completeness, unknown clause-completion matching and hosted deployment remain evidence limits. Focused calculation/read-path and mandatory lifecycle results are recorded in `data_review_results.md`.

### 2026-11-01 player-card availability — implemented locally; hosted incident verification pending

- Reuse one team-scoped capacity resource across player cards and project target bids locally. Capacity consumes minimal roster IDs/value through a shared raw payload, removing three presentation-only acquisition dependencies.
- Correct System counterparty handling and ISO chronology in pending-clause reconciliation; do not perform candidate-summary reads for obsolete same-day trades. Preserve source ages across derived caches, inherit source expiry and keep existing 15-second maximum preflight validity.
- Show one loading status and specific prerequisite explanations without relaxing transaction checks. Explicit app Refresh invalidates capacity and failed prerequisite caches. No polling or new background work.
- Real asynchronous synthetic and saved-HAR replay validate successful retrieval/reuse. The captured prerequisites are valid; the exact hosted screenshot `partial` cause is not established, and deployment/live runtime verification remains an exit criterion. Local checks/performance are recorded in `data_review_results.md`.

### 2026-11-01 optional player-filter disconnect — fixed locally

- Reproduced the original module's fatal schema-observer error and destroyed Shiny test session when Active Clause Only encounters a native row without optional `clause_date`. Also cover raw rows without derived `isClause`.
- Normalize only filter inputs, preserve unknowns and original display columns, share authoritative ownership/free-agent semantics, and use positive price/transfer state plus optional UTC lock dates for active clauses. Empty results render and recover without hiding a data exception.
- Scope initial defaults to Today's market (Free Agents Only) and Players (Active Clause Only); retain Clear Filters and other table defaults. Clarify Today's market heading while retaining its existing content.
- Focused filter/widget and existing UI/lifecycle checks pass. No new reads, polling, dependencies or schema changes; hosted/mobile deployment verification remains separate.

### 2026-11-01 numeric player metric colors — implemented locally

- Apply independent red/yellow/green source-wide color scales to Avg Last N in shared player tables and to existing points-to-price columns. Include zero/negative values, leave missing values uncolored and use yellow for equal ranges.
- Compute enrichment and finite ranges before application filters; use Reactable metadata for constant-time client styling unaffected by search, sort or pagination. Publish data and metadata together without widget recreation on history-only changes, including changed hidden extremes.
- Focused generated-JavaScript/module, ratio/average, refresh-stability, deployment and mandatory offline lifecycle checks passed. No I/O, polling, dependency or schema changes. Hosted/mobile visual verification remains separate.

### 2026-11-02 rival bonus recovery and presentation — implemented locally

- Fix nested PostgREST/jsonlite snapshot decoding so saved full XIs, rounds and historical lineups retain their actual arrays; existing scope, scoring, XI validity and finality checks remain authoritative.
- Recover missing completed-round standings with the captured official unpaged ranking endpoint. Persist signature-bound source rankings within existing eligibility evidence; use actual historical participants without manufacturing a score for an absent directory member. Reuse saved rankings/lineups with two concurrent reads, 120 ranking tasks and the existing 600-lineup cap per refresh.
- Replace automatic expanded raw audits on team selection with concise status plus optional collapsed calculation notes. Preserve the full cash ledger and all reconciliation surfaces.
- Focused real-transport synthetic, storage-roundtrip, known-answer, malformed/open/context and offline lifecycle checks pass. No migration/dependency change. Live ranking/lineup API verification, confirmed production saving and hosted/mobile deployment remain separate exit criteria.

- Implemented locally (2026-11-02): positive-only theme-background-to-green numeric pill scale; existing source-wide domains and sorting retained. See data_review_results.md for verification.

Implemented (2026-11-02): abbreviated shared position pills with full-name tooltips.

Implemented (2026-11-02): wrapping shared headers, unclipped offer badges and source-wide duplicate-price suppression; verification in data_review_results.md.


### 2026-11-02 incoming clause signings — implemented locally

- Add a separate incoming-player panel and an incoming count alongside the actual squad count in My Team. Reuse shared transactions and player summaries to show authoritative `transferDate`, Madrid CET/CEST, and strict before/at/after the next shared round start.
- Preserve partial/overdue purchases until fresh source evidence confirms arrival, cancellation or a later sale. Incoming card snapshots use championship ownership and pending-clause state; incoming players stay outside current-roster valuation, counts, lineup and listing actions. Existing acquisition-capacity checks remain fail-closed.
- Queue only incoming candidates with at most two summary reads, reuse existing raw caches, guard contexts/delayed callbacks, and refresh only on stale navigation, manual demand or acknowledged actions. No polling, league-wide scan, migration or new login dependency.
- Focused regressions, existing acquisition checks, mandatory offline lifecycle and synthetic desktop/phone browser checks passed. See `data_review_results.md` for exact results. Production account data and hosted deployment remain separate verification steps.


### 2026-11-02 observed league settings and rival directory — implemented locally

- Use public team-directory squad values, last-access timestamps and signed points consistently in the Rivals table and selected card. Add the requested theme-background-to-red points pills and sortable UTC access column, including financial-error recovery.
- Replace the league-specific €300M/user-confirmed opening-cash fallback with observed `configuration.budget`, retaining saved configuration reuse and actual opening movement precedence. Remove the obsolete defaults-table read.
- Replace the fixed 50% borrowing assumption with `configuration.mnmp` in both display and acquisition checks; respect `mbmv` in bid minimums and retain authoritative API ceilings and final manual preflights.
- Expand Admin to the supplied configuration keys using verified public client/translation evidence, compact responsive disclosure rows, dynamic clause delay and explicit unresolved codes. Exact incoming arrival continues to use source `transferDate`.
- Local focused accounting/configuration, desktop/mobile and lifecycle checks are tracked in `data_review_results.md`. No live account transactions, database migration, deployment or hosted verification are included. This supersedes earlier opening-cash fallback descriptions in this plan.


### 2026-11-02 local chat attachment exclusion — complete locally

- Ignore `.codex-attachments/` in the repository's shared Git rules. All 24 existing untracked images remain on disk and no longer appear in Git changes; future attachments inherit the rule. This repository housekeeping change has no application runtime effect.


### 2026-11-02 durable round history — implemented locally

- Remove the history/check age expiry that could restart league-wide acquisition. Reuse exact-context stored facts, including old acknowledged sparse/empty source responses and complete legacy windows for any requested N.
- Request genuinely absent demanded legacy rounds only for affected visible players. Newer conflicting last-five evidence selects affected players and uses the existing verified snapshot anchor; ignore vectors superseded by newer labelled history/checks.
- Keep manual current-table Refresh, persistence acknowledgement, context isolation, bounded concurrency/backpressure and publication throttling. No migration, new query, polling or live account call.
- Focused reuse/correction/failure checks, the 527-player x38-round local fixture and required offline lifecycle passed. Older corrections beyond available last-five evidence need explicit labelled-source retrieval or Refresh; hosted persistence remains unverified. See data_review_results.md.


### 2026-11-02 remembered login through hosted proxies — implemented and verified locally

- Remove the silent dependency on an original browser WebSocket Origin, which hosted Shiny proxies may omit. Verify HTTPS/same-origin on the cookie HTTP request using its Origin and Host, while retaining an available WebSocket origin, CSRF header, one-use ticket and same-site checks.
- Confirm the returned browser cookie before showing seven-day success. Keep the stable public cookie path across changing Posit worker routes and persistent server storage across process restarts; no new hosting variable, paid hosting feature or background worker.
- Proxy reproduction failed before the fix and passed afterward. Security, actual browser closure plus R restart, worker-route changes, desktop/mobile presentation and offline lifecycle checks passed; detailed evidence and hosted verification limits are in `data_review_results.md`.

- Hosted follow-up: requests now reach the endpoint; its own 403 required support for rewritten backend Host. The strict browser Fetch Metadata fallback and fixed diagnostic labels passed focused security, proxy restart, lifecycle and deployment checks. Final hosted/device verification remains separate.

- Hosted unauthenticated routing/security verification passed after automatic deployment of `a7e0107`: HTTP 200 / absent-cookie response. Authenticated device save/reopen verification remains pending user confirmation; no hosting upgrade or security-setting change was required.


### Table-only rival selection — 2026-11-02

- Remove duplicate rival dropdown and synchronization observers; keep Reactable selection/context safeguards.
- Show all common ledger rows in one financial history, including reconstructed rewards; retain reconciliation and explicit date-source labels. Verify offline lifecycle and saved-bonus recovery; hosted bonus completeness is separate.


### 2026-11-02 reconstructed reward dates from official publications — implemented locally

- Keep each recorded movement's real timestamp. For calculated position/Best XI/MVP ledger entries, prefer an unambiguous unsplit shared position-payment time, then the matching official round-close notification creation instant. Point estimates use notification dates, without borrowing position-payment times. Mark all inferred dates explicitly and retain amount precedence.
- Reuse saved notification IDs/round metadata. Repeated/split-round publications update the one cumulative reward's assumed date to the latest creation time without duplicating cash; read-state updates cannot move it.
- Recover missing dates with verified `notification/list` older-ID pagination, one page per existing asynchronous task, at most two concurrent finance reads and 20 pages per refresh. Persist successful events plus exhausted/continuation cursors in existing evidence and merge fresh seed notifications immediately.
- Focused notification transport/queue, saved-date reuse, failures, context isolation, missing configured-rate, duplication and finance regressions pass. Root lifecycle/deployment checks are reported separately. Older-source retention and hosted date recovery are not established by local tests; precise missing-round evidence remains visible if the source is exhausted.

- Final validation correction: suppress finite zero-valued reconstructed reward cashflows/date demands while preserving actual zero movements and unknown amounts; no totals change.

### 2026-11-02 inactive rival and position bonuses — implemented locally

- Refine historical participants only for a rival with an explicitly saved empty full history when configured allocations match actual position payments in at least two independent closed rounds. Preserve missing/partial/malformed-history safeguards, actual negative-start eligibility and official ranking precedence.
- Reconstruct position rewards for the complete remaining participants, including unpaid rounds, through the shared ledger. Reuse the same participant resolver in refresh scheduling to avoid unnecessary historical-ranking requests. Keep the inactive team in the directory; no invented zero score or duplicate recorded payment.
- Passed: 6 focused participant checks, 18 finance-runtime checks, 16 reconciliation checks, 3 deployment checks and the mandatory offline lifecycle's 13 checks plus 8 tabs. A production-sized pure resolver benchmark averaged 61.5 ms over 20 runs, with no API/database reads. Documentation and the changed runtime deployment checksum are updated. Hosted rollout/data verification remains separate.

### Point settlements validated against reference payments — 2026-11-03

Implemented locally: native point movement normalization, split settlement grouping, independently verified whole-round income, known league payment date / reconstructed amount separation, final-settlement consolidation for rivals, scoped one-batch async repair, persistence reuse, and truthful incomplete point subtotals. Reference records remain separate. Offline acceptance covers supplied rounds 1/6, stale and mismatched round 11, context isolation, corrections, negative points and bounded repair across sessions.

Hosted exit criteria remain open: deploy the change, allow active-session reads to refresh round 11, verify its independently observed final score and eligibility reconcile with recorded payments, and verify the saved result is reused. Production still held 95 running points at read-only inspection; a fixture's 105 closed points is not production evidence. No production mutation or deployment was performed for this work.

## 2026-11-03 — Classification bonus columns (implemented locally)

Added four selected-round euro totals (points, MVP, Best XI, position) backed by the shared reconstructed cash ledger. Both round controls apply consistently, recorded payments replace estimates, and missing coverage stays distinct from confirmed zero. Focused known-answer checks, UI reliability and the offline lifecycle harness passed. Selection performance measured locally; hosted rendering/mobile inspection and deployment are not claimed. See `classification_module.md` and the review record.

### Reference points/position and independent awards — 2026-11-03

Implemented and hosted (commit `fd72e80`, release marker verified): position bonuses require a reference position payment; points retain exact reference reconciliation. Best XI/MVP remain independent of reference award receipt, but require final-category settlement evidence from any recorded league recipient, plus selections and historical eligibility. Interim closed histories and point payments cannot release final awards. Pending rows remain excluded and totals unknown. User accepted official full-round completion on 2026-11-03. Focused final validation and deployment are recorded in data_review_results.md; authenticated round 11 recovery remains unverified in production.

### Recent rounds collapsed by default — 2026-11-03

Implemented locally: the player-card Recent rounds section uses a closed native disclosure with a clickable, keyboard-accessible heading. Existing round content remains available on expansion. Focused profile/round checks and the offline lifecycle harness passed; deployment and browser/mobile visual verification are not claimed.


### Payment-driven cumulative rival points — 2026-11-03

Existing live accounting verified to require reference payments and retain one cumulative derived entry per rival/round. Added a sequential no-payment/first-payment/later-payment/score-recovery/replay regression. Corrected latest-payment wording so it cannot imply final completion. No synthetic transaction persistence or destructive cleanup is needed; real instalments and source revisions remain intact. Validation and rollout are recorded in data_review_results.md.


### ID-less native bonus payment ingestion — 2026-11-03

Fixed the source-contract defect that discarded 14 point and three Best XI payments without `_id`. Explicit local settlement identity now preserves real payments and revisions through the existing storage path. Sanitized full-response regression reconciles cash to 52,129,125 EUR; original ID-preserving synthetic fixtures did not cover this contract. Restored the 17 omitted source records from the user-provided capture without overwriting existing identities. Production evidence totals now match observed cash exactly; reference point amounts also independently match saved round histories 1–11, including refreshed 105-point round 11. See review results for validation and hosted deployment evidence.


### Combined award reconciliation and default financial history — 2026-11-03

Full saved-evidence replay reproduced the remaining 2,000,000 EUR overstatement: native dreamTeam receipts already included two MVP premiums. Added exact independent combined-payment attribution, retained original cash transactions, removed overlapping MVP estimates, and split the same recorded total across bonus columns. Reference reconstructed cash is 52,129,125 EUR. Fixed renderUI's unknown-subtotal Boolean failure and made Transaction & Financial History the default selected-rival tab. Exact isolated checks and rollout are recorded in review results.


### Hide unpaid estimates from Financial History — 2026-11-03

Implemented the requested display change: excluded bonus estimates remain auditable in calculation details but no longer appear in Financial History for either the reference team or rivals. Accounting and balances are unchanged. Focused projection, combined-award/history rendering and deployment checks passed; lifecycle and rollout checks are recorded in review results.


### Rival payment-history presentation — implemented locally 2026-11-03

Added round points/actual position, browser-local date labels, separate Total income/Total expenses boxes, paid category subtotals despite pending rounds, plain balance labels, and Current team tab without the redundant roster heading. Excluded pending bonuses remain absent from payment history. Accounting evidence and cash totals remain unchanged. Focused accounting, recovery, rendering and offline lifecycle checks pass; production startup verification is recorded separately.


### Full league transfer history and aligned rival table — implemented locally 2026-11-03

Removed default maximum-value/maximum-clause caps. Added full fetched league history with local pagination, shared crest presentation, exact source metadata joins for selected-team ledger rows and publication-aware method labels. Removed fixed source page cap while preserving cycle detection and partial coverage. Focused and delayed-loading checks plus offline lifecycle pass. Live authenticated oldest-history coverage remains separate from source-contract fixtures and public rollout verification.


### Locker payment/delivery reconciliation — implemented locally 2026-11-03

Integrated authenticated locker news clause payments into the shared transfer feed and rival cash ledger. Preserved distinct payment/delivery times, linked duplicate source representations, persisted stable normalized source evidence, reused saved facts and preserved context/refresh isolation. Added plain local table dates and matching-size bonus icons. Captured-source replay and offline checks pass; public hosted rollout proof is recorded separately. Current-season source evidence establishes 121 clause payments, 110 later deliveries and 11 paid purchases still absent from pressroom. No claim is made that unrelated rival bonus/manual-adjustment uncertainties have disappeared.


### Transfer pagination boundary recovery — implemented locally 2026-11-03

Fixed pressroom's differing timestamp sort/ObjectId filter contract. Source replay recovered seven omitted purchases across three rivals. HOPE's three missing expenses total 47,843,546 EUR; corrected ledger is 426,122,711.50 EUR versus the owner-reported 426,122,711 EUR. The remaining half euro is a fractional round-6 tied ranking allocation; exact payment/rounding evidence is still requested, and no balancing adjustment is inserted. Deployment proof is tracked separately.


### Tied ranking reconciliation — implemented and locally verified 2026-11-03

Confirmed actual round-6 payment establishes whole-euro truncation of shared position rewards. After recovered purchases and this calculation correction, HOPE ledger equals independently reported current balance 426,122,711 EUR exactly. Previous half-euro evidence limitation is resolved; hosted rollout remains separately verified.


### Rival balance recovery, incremental updates and selection — implemented locally 2026-11-03

Reproduced hosted HOPE 632,606,939 EUR as clause-only history: omitted ordinary transfers net -206,484,228 EUR. Existing database recovery plus saved clauses produces the confirmed 426,122,711 EUR. Added adoption of a concurrently recovered complete feed, semantic calculation reuse, per-team invalidation, bounded shared process cache, and incremental transfer pages with full-audit safeguards. Stabilized team-ID selection through redraw/reorder and applied requested simplified columns/labels. Local regression/browser/lifecycle results and hosted delivery are tracked separately. Persistent serialized calculation snapshots were not implemented; server restarts still rebuild from the existing saved source evidence.


### Settled award freshness — 2026-11-04

Implemented locally: detect award snapshots predating final-category payments; recover them through shared async acquisition and existing snapshot persistence; reuse after successful save. Correct sole decimal position-settlement date handling. Exit checks include a sanitized €500,000 Best XI revision, persistence/reuse across sessions, and full offline lifecycle. Hosted authenticated balances remain a separate verification step.


## Incremental query follow-up — 2026-11-05

Status: **deployed with the database migration applied; public startup verified; authenticated cold/warm history verification pending**.

- [x] Trace slow transaction refreshes through pressroom, locker news, display-cache eviction, replay, and repeated persistence.
- [x] Reuse complete source baselines across normal refreshes; scan the current head through a one-day overlap; retain identity, same-second pagination, payment/delivery and truthful failure behavior.
- [x] Add atomic, account/league/context-scoped persisted source snapshots without storing authentication or enabling unattended collection.
- [x] Make card and shared league history reads incremental by ingestion/observation timestamps; preserve old-round corrections, empty acquisitions, zero, negative and unavailable scores.
- [x] Skip acknowledged unchanged transaction writes; retain retry eligibility after failed/unconfirmed writes.
- [x] Run focused request-count, correction, isolation, failed-save, delayed-response and offline lifecycle checks; review memory, CPU, queue limits and bundling.
- [x] Apply the prepared baseline-cache migration (hosted version `20261105220658`) and deploy commit `3bbb12de0e1bea9e138f1cd49e9bab46eb19b165`; verify the public release marker and connected Shiny session.
- [ ] Verify authenticated cold/warm loading with the user's actual league. No production latency reduction is claimed from fixture results.

Periodic full reads remain explicit correctness safeguards: daily for database history and every seven days for source transaction/news history during active demand. Changes older than the overlap are detected by these audits; source APIs do not expose a verified date-filter query.


## History availability and incoming-signing recovery — 2026-11-05

Status: **deployed and public startup verified; authenticated hosted history recovery remains unverified**.

- [x] Preserve an identified round with an omitted score as unavailable rather than reject the player's full history; retain the missing-container/malformed-response acquisition gate.
- [x] Settle synchronous/rejected reads, retry transient factual reads within shared bounds, count only genuinely completed/reused players, and preserve fitness-anchor reuse during recovery.
- [x] Prevent stranded save jobs, retain sanitized failure categories, retry only safe historical writes, keep acquisition markers after acknowledged score writes, and cancel retries on logout.
- [x] Reuse exact verified locker-payment identities after team renames/catalog removal; keep incomplete/stale source and manual-action gates intact.
- [x] Finish focused/integrated checks and document request counts, responsiveness, memory bounds and verification limits.
- [x] Deploy the application and verify HTTP 200, the new release marker and a connected Shiny session.
- [ ] Verify the reported authenticated league path. The status text alone does not identify the user's failing source response or player; no authenticated recovery is claimed from synthetic fixtures.

This recovery change adds no dependency or database migration. The prior durable transaction-baseline migration is now applied as recorded above.


2026-11-05 authorized rollout update: the private history-cache migration is applied in the configured database (hosted version `20261105220658`), with schema, privileges and update-trigger checks passed. The isolated application release passes its focused and full offline checks; publication and authenticated production behavior are tracked separately in the review results.

Hosted rollout confirmed on 2026-11-05: release `history-loading-recovery-2026-11-05`, commit `3bbb12de0e1bea9e138f1cd49e9bab46eb19b165`, HTTP 200 and a connected Shiny session. Public release hashes match the tested runtime.


## Player availability delayed during history saving — 2026-11-05

Status: **deployed and public startup verified; authenticated hosted timing remains unverified**.

- [x] Reproduce repeated server processing while seven save acknowledgements update a 527-player history matrix.
- [x] Reuse scoped, bounded point-coverage projections and avoid rechecking already resolved fitness after saves.
- [x] Exercise the actual Players-table card path with seven held saves and preserve verified acquisition controls.
- [x] Complete independent cache-invalidation review, focused regressions, responsiveness measurement and offline lifecycle checks.
- [x] Deploy the scoped follow-up and verify the public release marker and Shiny connection.
- [ ] Confirm the reported delay in an authenticated hosted session; local timings are not hosted latency measurements.

Hosted follow-up verified: `790cc1bdab777449f79beaf26a242176c493ea60`, release `player-card-save-responsiveness-2026-11-05`, HTTP200, connected Shiny session and matching tested runtime hash.


## Player-card availability expiry — 2026-11-05

Status: **deployed and public startup/hash verified; authenticated hosted timing remains unverified**.

- [x] Reproduce the reported expiry in the actual card with a synthetic 31-second history delay; trace frozen composite time, sequential reads, queue contention and nested cache expiry.
- [x] Acquire independent prerequisites concurrently, refresh only expired facts once, reconcile changed pending players, and retain source-based deadlines and manual preflights.
- [x] Prioritize interactive queued reads without raising concurrency/request limits; exclude connection-queue time from network timeout; preserve fairness, owner cancellation and single-attempt manual operations.
- [x] Honor absolute validity in outer caches and recheck once if a late summary outlives team checks; use Boolean action-button disable flags.
- [x] Independently review scheduling/cancellation, cache reuse, candidate changes and failure gates; run focused delayed/reopening fixtures.
- [x] Pass the final exact-release lifecycle and bundle checks, deploy and verify public startup/hash.
- [ ] Confirm authenticated hosted Berenguer behavior; fixture timing does not establish production latency.

Hosted expiry follow-up verified: `1cfdd4aa42c615356cb637cc8a98af562e0c512c`, release `player-availability-freshness-2026-11-05`, HTTP200, connected Shiny session and all12 matching release hashes.


## Clause-purchase history refresh scope — 2026-11-05

Status: **implemented and verified offline; authenticated hosted verification pending**.

- [x] Trace successful clause submission through scoped resource invalidation, table callback, shared mutation revision and full history requeue.
- [x] Separate explicit global/card history correction demand from market mutation updates; retain saved/live points, acquisition checks and pending saves.
- [x] Keep the current table visible during a same-context refresh, label retained resource state stale/loading, and preserve acquisition gates and context isolation.
- [x] Verify the actual successful clause callback against a 527-player matrix, delayed catalog refresh, explicit correction refresh, retained acknowledgement and targeted changed-score behavior.
- [x] Run focused regression and required offline lifecycle checks; refresh scoped deployment checksums.
- [ ] Verify authenticated hosted clause purchase after deployment. No real purchase was performed for offline verification.


## Configurable averages and player identity columns — 2026-11-06

Status: **implemented and verified locally; authenticated hosted behavior remains unverified**.

- [x] Trace five-round values versus blank two-round values to the ignored source recent-score sequence; compare sanitized captured source shapes and values.
- [x] Calculate short source windows without inventing numbered observations; preserve explicit historical windows for N>5, including eight, and keep zero/negative/unavailable semantics.
- [x] Move the club crest into Name, remove visible Team, and put Position immediately after Name.
- [x] Complete independent known-answer, acquisition/persistence reuse, desktop/mobile browser, performance and offline lifecycle checks. Delivery uses a scoped commit to the current branch remote, preserving unrelated local/staged work.

No dependency, database migration or unattended activity is introduced. Authenticated hosted data and timing remain separate from local verification.


## Eight-round average recovery — 2026-11-06

Status: **implemented and verified locally; authenticated hosted behavior remains unverified**.

- [x] Reproduce N2 working while N8 stays blank behind an old successful five-round source check.
- [x] Make active N>5 demand fetch missing numbered history, publish on completion, and persist/reuse retrieved scores.
- [x] Preserve bounded requests, source errors, sparse scores, season/scoring isolation and manual Refresh.
- [x] Complete focused, offline lifecycle, request-count and performance checks; deliver the scoped change to branch `2.0`.

Authenticated hosted behavior remains unverified; no live transaction was used.


### Admin initial round labels and future awards — 2026-11-06

Implemented locally: restore the captured league-ID current-round marker; populate initial Admin labels with one cached, ID-joined official bulk-calendar metadata read; exclude current/future rounds from retrieval, table/selector, grouped issues and actionable missing coverage. All explicit retrieval modes refresh the scoped calendar before choosing rounds, including newly completed rounds after a warm cache. Unknown future finality alone causes no metadata read or warning. Historical missing/conflicting evidence remains explicit.

Verification: focused initial-load/reuse/delayed-request, future-boundary and newly-closed-round fixtures, plus the mandatory offline lifecycle. The supplied capture verifies the marker relationship and saved official-client code establishes the bulk endpoint; no authenticated bulk-calendar response or hosted account session was exercised. See `docs/coach_and_round_awards.md` and `docs/data_review_results.md`; local checks do not establish hosted deployment.


## Navigation names — 2026-11-06

Status: **implemented locally; verification in progress**.

- [x] Name the `today` menu item **Today's market** and the `yourteam` menu item **My team**; retain the existing tab identifiers and page behavior.
- [x] Align the visible first-page loading message and current user guides with the menu names.
- [ ] Verify the actual menu, mobile sidebar, full offline lifecycle and generated bundle; push only this task's changes.

This is a text-only presentation change. It adds no request, reactive dependency, timer, cache, database operation, package or environment variable.


## Rival Net Gain ledger reconciliation — 2026-11-06

Status: **implemented and verified locally; authenticated hosted behavior remains unverified**.

- [x] Trace the reported −€4,864,399,502 to squad value minus cumulative historical purchases, which omitted other ledger activity.
- [x] Publish one signed net gain from the shared cash ledger, excluding initial funding and excluded entries; keep observed squad valuation separate.
- [x] Preserve unknown amounts, estimate labels, source revisions, account/league/season isolation and versioned cache reuse.
- [x] Complete independent known-answer, rendered-card, cache/performance and offline lifecycle checks; push only this task's implementation and regression changes to remote branch `2.0` (`c18b045`).

No authenticated account or transaction is used for local verification. Hosted balances and deployment require separate verification; this change does not establish complete source evidence for the reported rival.


## Separate realised trading profit and overall wealth gained — 2026-11-06

Status: **implemented and verified locally; authenticated hosted behavior remains unverified**. This supersedes the earlier Net Gain display interpretation while retaining the internal cash-ledger compatibility helper.

- [x] Display completed player sale/purchase profit separately from reconstructed cash plus current squad value minus starting cash.
- [x] Reuse one source-backed, included shared ledger for matching, related fees, card totals and the player pivot; preserve held assets, revisions, unknowns and context isolation.
- [x] Keep evidence notes/estimate labels, cache reuse and responsive stacking; add no source reads, workers, dependencies or schema changes.
- [x] Complete independent known-answer, source-mapping/cache, rendered-card, mobile/performance and offline lifecycle checks; commit and push only this task's implementation to remote branch `2.0` (`9fb89aa`).

Local fixtures do not certify the user's authenticated history or a hosted deployment. Wealth is measured relative to actual starting cash; no unsupported historical squad allocation is created.


## Rival financial row, standings metrics and calculation details — 2026-11-06

Status: **implemented and verified locally; authenticated hosted evidence and deployment remain unverified**.

- [x] Put all six selected-team financial cards in one desktop row, with responsive smaller-screen wrapping and no page overflow.
- [x] Add sortable Overall wealth gained and Trading profit to the top table using the same known-input gates and cached ledger calculations as the cards; preserve selection, negative values, true zero and unavailable states.
- [x] Show actual numeric formula components and readable grouped coverage notes; retain full internal diagnostics and unresolved historical inputs.
- [x] Reproduce and repair the lineup revision completion race, preserving only current evidence in memory and persistence, with bounded acquisition and reuse.
- [x] Complete known-answer, delayed-response, cache/persistence, desktop/mobile, performance and required offline lifecycle checks on the scoped release; deliver only this task's changes to current remote branch `2.0`.

No dependency, migration, background worker or unattended action is introduced. Available historical lineups still cannot prove absent roster-only ownership or an unavailable historical cutoff; the presentation and local race fix do not establish complete authenticated account totals.

## Live classification round acquisition — 2026-11-06

Status: **implemented and verified locally; authenticated current-account behavior remains unverified**.

- [x] Replace highest scheduled/lineup-round selection with at most two calendar-ID-backed native round-ranking candidates; prefer explicit playing metadata and exclude not-started rankings.
- [x] Keep Latest/General presets through delayed source arrival and preserve manual filters; keep official cumulative General separate from per-round scores and incomplete custom windows.
- [x] Record/reuse scoped display-only score snapshots without changing closed-round financial eligibility or unsettled reward treatment.
- [x] Verify focused request/parser/cache/persistence/selection/coverage fixtures, existing classification regressions and required offline lifecycle. Primary-agent browser verification and integrated review are recorded separately before delivery.

No migration, dependency, autonomous activity or external account/database mutation was performed for verification.


## Persistent rival calculation reuse — 2026-11-06

Status: **implemented and verified locally; hosted durability and latency remain unverified**.

- [x] Persist bounded, scoped calculation snapshots through the existing acknowledged database queue; paint saved table rows before full history acquisition.
- [x] Reuse unchanged ledgers across R processes, rebuild affected transaction participants, and preserve live metadata, unknown values and original cash observation timestamps.
- [x] Verify cache/uncached parity, scope and invalidation, stale callbacks, malformed payload rejection, independent known answers, mobile/desktop saved-table rendering and the required offline lifecycle.

No migration, dependency or unattended worker is introduced. Oversized caches retain a table-only snapshot; award metadata rechecks may conservatively rebuild. This tracking update has no runtime or request cost.


## Round Awards position pills — 2026-11-06

Completed locally: Best XI positions reuse the established colored badges, retaining source roles and explicit unknown values. Focused rendering and 390px/1440px browser checks passed. No shared infrastructure, source, persistence or dependency changes; hosted deployment remains unverified.

## Classification cold-read recovery — 2026-11-06

Status: **deployed; isolated cold-load/browser checks and public hosted startup/release hashes verified; authenticated league data remains unverified**.

- [x] Reproduce the actual bound-directory validation condition cancelling round-filter/status dependencies on a cold page.
- [x] Initialize native calendar/playing-round controls and display bulk live points independently of directory, history, settings and finance completion; retain their reactive recovery and visible loading/failure states.
- [x] Require official cumulative directory points for General, keep incomplete historical windows/bonuses unknown, and reuse legacy catalog plus persisted display snapshots without another ranking request/write.
- [x] Pass the real-bound-adapter cold/failure regression and existing classification loading/live/preset/bonus checks; record the proportional performance review in the review results.

This module-local change adds no API route, schema, dependency, persistence behavior, financial calculation or unattended work. Browser verification, integrated release review and delivery are recorded by the primary agent separately.

## Saved page per account — 2026-11-06

Status: **implemented and verified locally; hosted schema installed; signed-in hosted app behavior remains unverified**.

- [x] Persist the authenticated account's last main page and restore it on normal/remembered login; exclude Login and recheck Admin authorization.
- [x] Keep database reads/writes asynchronous, serialize/coalesce saves, preserve newer visits across sessions and retain truthful retry feedback for failures.
- [x] Pass focused isolation/race/retry/REST checks, the required offline lifecycle, desktop/mobile browser restoration and deployment contract; verify hosted SQL upsert/order/privilege behavior using rolled-back synthetic data.

No dependency, environment variable, worker, source acquisition or transaction behavior is added. Commit/push delivery is recorded in the final task report.

## My Team asking prices and received offers — 2026-11-07

Implemented locally: one numeric Selling by asking-price column, separate received Offer, and a responsive top offers panel beside Incoming players. Complete rival/system offer lists survive highest-offer projection; explicit icons/text identify rival offers, and links select the exact bid in the existing player card. Loading/stale/partial states remain distinct from verified empty results. Existing scoped roster acquisition is shared without extra Futmondo reads or polling.

Complete normalized offer observations now persist in the existing server-only evidence store under an accounting-excluded cache namespace, with account/league/team/season/scoring isolation, source timestamps, completeness and a 15-second source freshness deadline. Fresh database observations are reused before bid acquisition; manual actions/Refresh invalidate earlier saved observations, and failed saves stay retryable. No migration/dependency change. Focused parsing/UI/persistence checks, the mandatory offline lifecycle and desktop/mobile browser checks passed; details and performance limits are in data_review_results.md. Production database round trips, authenticated offers and hosted deployment remain unverified.

## Administrator-controlled app access — 2026-11-07

Implemented: default-enabled Admin switch with server-only database persistence, normal/remembered admission gating, fail-closed errors, admin access preservation, and serialized active-session rechecks. Hosted migration is installed with the enabled seed. Focused synthetic and hosted schema verification are recorded in data_review_results.md; hosted application deployment remains separate.

## App access recheck interval — 2026-11-07

Changed active non-admin access rechecks to two minutes at the user’s request. Initial admission still checks the persisted policy immediately. The timer-boundary regression, deployment contract and mandatory offline lifecycle passed; see data_review_results.md.


## Classification failure identity — 2026-11-07

Implemented locally: preserve original structured read failures across Shiny validation and Classification's status formatting, with safe source labels for catalog/ranking/history/lineup reads. This fixes misclassified error categories and displayed references that did not match server logs. Focused diagnostic and required lifecycle verification are recorded in data_review_results.md. The screenshot's underlying production acquisition failure remains unconfirmed without a failing response or matching diagnostic evidence; it is not marked fixed.


## Previous-round award component coverage — 2026-11-07

Implemented and independently verified locally: round-filtered MVP coverage is independent of unrelated Best XI ownership gaps, and combined-payment attribution requires complete round-specific recipient evidence. The durable calculation version was advanced; recorded cash and shared source evidence are retained. Read-only hosted evidence confirmed that round 11's final XI/MVP is saved, but four award players lack verified historical ownership in the saved lineup/bench records. MVP coverage is corrected; complete Best XI attribution remains unresolved pending authoritative historical ownership evidence. No missing owners were invented, and hosted application deployment is unverified. See `rival_cash_accounting.md` and the executed results.


## Round 11 unowned-player clarification — 2026-11-07

Completed: persist the user's explicit confirmation that the four previously unresolved round-11 award players were unowned; verify database readback through the existing ledger. This resolves round 11 Best XI coverage without a calculation change or assumptions about other absent owners. Added regression coverage for explicit no-owner persistence, correct rewards, missing evidence, scope isolation and conflicting ownership. No schema, dependency, production runtime or deployment-bundle change. See `rival_cash_accounting.md` and executed results.


## Full-width lineup availability checkbox — 2026-11-07

Completed locally: the injured/suspended players checkbox occupies its own full-width row beneath formation and recent rounds. Offline browser layout and interaction checks passed at 320, 390 and 1440px. See `lineup_module.md` and `data_review_results.md`. Hosted deployment remains separate.


## Best XI formation and dual-position priority — 2026-11-07

Completed locally: Best XI jointly searches every entitled formation and player assignment. Equal observed-score totals now prefer MID/FWD players assigned to MID before current-formation/current-starter ties; higher historical totals remain primary, with legal forward fallback and multiposition/entitlement rules preserved. Focused optimizer/module and mobile/desktop checks passed; independent exhaustive verification covered 24 synthetic cases. See `lineup_module.md` and `data_review_results.md`. Hosted deployment remains separate.


### 2026-11-08 My Team clause visibility and sale profit — implemented locally

- Hide Suggested Clause in My Team when the shared configuration explicitly prohibits renewal; hide Owner team ID while retaining canonical action metadata.
- Append prospective profit/loss in signed millions with two decimals to listing and received-offer prices, including individual offer cards, using the observed current roster acquisition cost. Preserve numeric sorting and unknown-cost states.
- Reuse existing shared configuration and database-backed roster observations with no extra API/database requests, timers or dependencies. Contracts and verification: [squad table prices](squad_table_prices.md). Hosted/browser/mobile verification was not run.


## Lineup picker after optimization and current-draft labels — 2026-11-09

Implemented locally: player tiles send direct priority click events so newly optimized/redrawn tiles open their picker before Shiny input rebinding. Server validation retains account/league/round generation, formation, slot bounds and save guards. Picker rows label the current draft's Starting XI, numbered Bench and unselected players, including unsaved edits; the clicked slot is marked separately. Visible refresh help explains that official data is reloaded while preserving the draft, and saving remains explicit. No optimizer, scoring, acquisition or persistence policy changes. Verification and performance review are recorded in `data_review_results.md`; hosted deployment/testing remains separate.


## Compact lineup picker marks — 2026-11-09

Implemented locally: replace long per-row membership/current-slot text with inline icons, retaining accessible labels/tooltips and a compact shared legend. Current draft semantics and all manual actions remain unchanged. Verification/performance review: `data_review_results.md`. Hosted testing remains separate.


## Lineup control placement — 2026-11-09

Implemented locally: move the formation selector directly above the pitch in place of the static formation text; group Optimize and Last N rounds on one responsive row. Keep the injury toggle on its own row. Existing behavior and data acquisition remain unchanged. Verification/performance review: `data_review_results.md`.


## Shorter lineup heading — 2026-11-09

Removed the redundant “saves the current editable Futmondo lineup” phrase at the user's request. The next-round number and unsaved-changes indicator remain. See `data_review_results.md`.


## Icon-only lineup refresh button — 2026-11-09

Implemented locally: remove the refresh button's visible text, retaining its rotate icon, explanatory tooltip and explicit accessible name. Refresh behavior remains unchanged. Verification/performance review: `data_review_results.md`.


## Shared player-table hidden columns and Latest 5 heading — 2026-11-09

Implemented locally: hide Suggested Clause, Fav and Owner team ID in every shared player table, regardless of renewal settings. Preserve full row metadata for filters/actions. Rename the `average.fitness` heading to Latest 5 without changing its field key or values. Verification/performance review: `data_review_results.md`; display contracts updated in `players_table_module.md` and `squad_table_prices.md`.


## Sum last 5 heading — 2026-11-09

Renamed the shared `average.total` display heading from Last 5 Points to Sum last 5 at the user's request. Values and calculation behavior are unchanged. Verification/performance review: `data_review_results.md`.


## Notifications icon beside the title — 2026-11-09

Implemented locally: move the existing Notifications output into the Futmondo title row as an icon-only bell. Retain existing navigation and unread state through a dot, tooltip and accessible count; support phone widths and collapsed desktop navigation. Verification/performance review: `data_review_results.md`; behavior documented in `notifications_module.md`.


## Remove minimum-value filtering app-wide — 2026-11-09

Implemented locally: remove Min Val from both shared player-table layouts and remove its reset/read/filter logic. The shared module covers Today, Market, My Team, Players and rival squads. Obsolete client inputs cannot constrain the rows. Contracts and verification/performance review: `players_table_module.md` and `data_review_results.md`.


## 2026-11-09: Dokploy image for the main domain (implemented locally)

Added a production Dockerfile, a restricted build context, and Shiny Server
`app_dir` configuration to serve the current app at `/` on port 3838. Runtime
secrets are configured through Dokploy; existing database persistence and factual
behavior are unchanged. Setup is documented in `docs/docker_deployment.md`.
Offline lifecycle and deployment checks pass. Docker image build, public HTTPS,
WebSocket/cookie behavior, and target-server sizing remain unverified because no
Docker daemon or target-server connection is available in this session. This is
local packaging work, not a completed production deployment.


## Supplied MVP ownership histories — 2026-11-09

Status: **two account/league/season/round/player facts persisted and replayed;
complete historical bonus totals remain unresolved**.

- Recorded Boyé round 4 as owned by Hala Modric and Isco round 8 as held by the
  System/Market, using the supplied Historial screenshots and saved source evidence.
- Verified the database readback through the real ledger; Hala gains 1,500,000 EUR
  across MVP/Best XI components and every other cash balance is unchanged.
- Corrected the source inventory: player-summary responses expose ownership
  transitions; completeness, historical name mapping and reward cutoff need further
  evidence before automatic attribution. Other Best XI owners, combined-payment
  attribution and the round-8 position payment remain unresolved.


## 2026-11-09: Dokploy pre-build path correction (documented)

The supplied deployment log clones successfully but cannot create
`code/weapp2/Futmondo/weapp2/docker/.env`. Document the consistent Provider Build
Path `/weapp2/Futmondo`, local Dockerfile Path `Dockerfile`, Context `.`, and disabled
Create Environment File. The previous guide omitted the provider path and was
ambiguous when a subdirectory was selected there. Server-side settings still need
applying and redeployment; no hosted success is claimed.


## 2026-11-09: 30-minute mobile session reconnection (implemented locally)

User requested keeping the exact live session for 30 minutes after switching tabs
or locking a phone. The Docker image applies a guarded upstream-source patch to
Shiny Server's existing-session retention (1,800 seconds) and browser retry option
(1,800,000 milliseconds), then tests the installed implementation during build.
No new-session input replay, login/authentication change, environment variable,
database migration or application timeout directive is introduced. Same-session
resume, deadline expiry, protocol buffers and upstream mismatch guards passed
focused implementation and independent validation against the official server
package. Offline lifecycle and deployment contracts pass. Documentation records
extended buffer/timer costs. A full Docker build and phone/Dokploy verification
remain pending; redeployment is required and has not been performed here.


## Historical bonus recovery and postponed settlement — 2026-11-10 UTC

Status: **implemented; stored-data verification passed; authenticated full Best XI
backfill and hosted rollout remain separate verification steps**.

- Retain source fixture dates; acquire and persist missing player ownership through
  the existing bounded finance queue, with conservative interval/name eligibility.
- Record the user's round-8 postponement confirmation and exclude unsettled rounds
  from settled bonus totals while retaining all standings points and cash.
- Preserve per-round bonus metadata and pending identity in compact durable snapshots.
- Stored production evidence replay restores all nine historical participants'
  position totals and eight MVP totals; Best XI still requires source backfill.
- Independent targeted financial/source validation passed. Focused source, pending,
  classification and persistence checks passed; final release checks recorded below.


## Unread notification card layout — 2026-11-10

Status: **implemented and verified locally; hosted rollout remains unverified**.

Separate the header's unread-dot class from unread notification cards and scope the dot style beneath its bell link. Inbox messages and actions retain normal full-width flow on phones and desktop. The focused browser check first reproduced the original absolute-position failure, then passed at 320, 390 and 1440px; the offline lifecycle passed 13 checks plus eight tabs. Verification, performance review and deployment limits are recorded in `data_review_results.md`.


## Compact Position, Bids and Points columns — 2026-11-10

Status: **implemented and verified locally; hosted rollout remains unverified**.

Set shared player-table minimum/default widths to Position 112px, Bids 64px and Points 84px, including the Points metric override. Preserve column resizing, sorting, numeric values and dual-position badges. Focused identity/metric checks, offline lifecycle and independent phone/desktop browser checks passed. Performance and verification limits are recorded in `data_review_results.md`.


## Desktop Avg Last N score hover — 2026-11-10

Status: **implemented and verified locally; hosted rollout remains unverified**.

Add a native multiline tooltip to each shared player table's recent-average pill, listing the contributing round/score pairs newest first. Reuse the average's exact numbered window, preserve signed/zero values and expose truthful unlabelled/scalar fallback provenance. Hidden hover metadata refreshes in place alongside numeric averages, including corrections that leave the average equal. Focused known-answer, source, metric, browser and required offline lifecycle checks passed; performance and hosted limits are recorded in `data_review_results.md`.


## Leaving clause players in My Team — 2026-11-10

Status: **implemented and verified locally; hosted rollout remains unverified**.

Add a matching Leaving players panel beside Incoming players, with source-confirmed departure time, next-round timing and shared player-card navigation. Retain confirmed departures across partial/stale/overdue observations; remove them only on verified departure, cancellation or a newer repurchase. Both directions share the existing two-read queue and actual roster counts/value. Safe clause observations persist in the existing private database evidence store, preserving context and the original 60-second deadline; failed writes remain retryable. No dependency, environment variable, migration, timer or unattended worker is added. Focused data/persistence, responsive browser and offline lifecycle verification and performance limits are recorded in `data_review_results.md`.

My Team compacts each panel with shared headings by kickoff timing, including an exact-start group. Distinct full-width bands separate groups on mobile and desktop in both themes. The presentation uses the existing transfer records and round schedule, and retains exact times, source details and player-card links. [Display contract](players_in_teams_module.md#incoming-clause-signings), [verification](data_review_results.md#compact-clause-transfer-groups-in-my-team).


## Round history database URL correction — 2026-11-10

Status: **implemented and verified locally; hosted configuration/recovery remains unverified**.

Live database logs show duplicated `/rest/v1/rest/v1/` requests returning HTTP404
for the saved round dataset and score writes. Normalize the shared database base
URL before all callers append the REST path; accept project roots and copied REST
base URLs without changing keys, context, persistence acknowledgements or bounded
active-session acquisition. Synthetic real-HTTP checks verify ordered score/check
saves, readback after clearing process caches, a fresh controller reusing saved
history without source requests, and responsiveness during delayed reads. The
required offline lifecycle passes. Correct the hosted environment value and restart,
or deploy the code, then confirm active-session history recovery. Actual checks,
performance review and verification limits are in `data_review_results.md`.


## Horizontal desktop lineups — 2026-11-10

Status: **implemented and verified locally; hosted rollout remains unverified**.

Use a shared responsive pitch/bench wrapper in the editor and historical lineup modal. At desktop widths, place substitutes far left, then goalkeeper, defenders, midfielders and forwards in vertical columns, with matching field markings. Preserve the existing narrow-screen layout, source slot identity and manual actions. Focused geometry, dense/no-forward formation, resize reuse, player editing, phone dismissal and mandatory offline lifecycle checks passed. Performance review and verification limits are recorded in `data_review_results.md`.


## My Team bulk listing button (2026-11-26)

Moved **Put All Players on Market** above **Incoming players** in the My Team layout. Both pricing methods now show how many players qualify, accept cumulative premium buttons, and report confirmed requests separately from exclusions. [Bulk listing contract](market_selling.md#bulk-listing-premium-and-preview--2026-11-10)

## Bulk market listing premiums — 2026-11-10

Status: **implemented and verified locally; hosted rollout remains unverified**.

Extend the bulk listing dialog's premium to both current market value and closed clauses, with an editable percentage, +0.5/+1/+2/+4/+5/+10% buttons and exact per-player/total increase previews. Use one pricing helper for previews and manual submission; preserve eligibility, invalid-value and one-use account/league/team confirmation guards. Correct floating-point over-rounding for preset and custom percentages. Reuse the existing roster without new acquisition, persistence, timers or dependencies. Focused known-answer/manual-action checks, responsive Chromium coverage and the required offline lifecycle pass. Performance review, the unrelated baseline classification assertion, and hosted limits are recorded in `data_review_results.md`.


## General competition context and real-world transfers — 2026-11-10

Local implementation follows [the competition/transfer contract](general_competition_context.md). Source player IDs remain opaque; histories stay separate across competitions. No aliases are inferred from historical-row IDs or player similarity.

- [x] Resolve authenticated championship membership, real competition and source season; use one canonical scoring identity.
- [x] Persist normalized context and append-only club observations with source freshness and server-only access.
- [x] Scope historical reads before limits and include complete context in caches, controller generations, snapshots and manual selections.
- [x] Preserve unknown legacy observations and supplied official round/match identities; reacquire demanded verified history without fabricated backfill.
- [x] Prepare additive repeatable migration, fresh-schema retry correction, incoming league-ownership guards and isolated rollback tests.
- [x] Add focused synthetic transfer, rollover, expiry, persistence, cache and delayed-response coverage; execute results recorded in the review log.
- [ ] Apply an authorized production database migration and deploy the compatible application; verify hosted behavior separately.
- [ ] Obtain sanitized Premier League/Champions League player-response evidence before certifying those integrations end to end. Midseason ID continuity remains unverified; both outcomes are covered without merging source records.

The local implementation does not alter the admin-only admission setting or introduce unattended acquisition.

## Hosted login validation namespace — 2026-11-10

Status: **implemented and verified locally; hosted rollout remains unverified**.

Qualify both active-league/playable-team guards with `shiny::validate(shiny::need(...))`. Hosted startup attaches Shiny before `global.R`, allowing the later JSON import to mask the unqualified validator and crash even valid logins. Preload Shiny in the offline lifecycle to reproduce that order and cover successful league selection, repeated-result reuse, no active leagues and no playable team. This correction introduces no acquisition, storage, dependency or UI-layout changes. Executed checks and performance limits are recorded in `data_review_results.md`.


### Rival balance loading latency — implemented locally, 2026-11-10

- Configuration progress now releases team observations before full transfer/notification history, within the existing async two-task queue.
- Fixed both orders of the snapshot/history response race; the durable saved table remains labelled and visible until seed plus initial team acquisition completes. Reconstruction is deferred through that batch.
- Focused delayed-loading regression, finance runtime (18 checks), finance reuse, cross-process persistent cache and required offline lifecycle (13 checks plus eight tabs) passed. Performance review is in `docs/data_review_results.md`.
- Local implementation and isolated validation complete. Hosted deployment/authenticated latency remain unverified. First use without a durable snapshot still requires source acquisition.


### Financial-history date/name spacing — implemented locally, 2026-11-10

Compact the date column and allow full player names to wrap in the selected-rival ledger. Existing offline transfer metadata/balance checks and actual-widget browser measurements at 360, 390, 576 and 1440 px passed. No data contract, storage or dependency change. Hosted deployment remains pending; verification and performance review are in `data_review_results.md`.


### Durable balances and incremental transaction refresh — implemented locally, 2026-11-10

- New saved balances retain all associated cash-ledger rows, including when shared calculation preparation is too large. Chunked archives are acknowledged before the balance manifest; legacy summary-only previews upgrade on refresh.
- Saved finances reuse complete DB transfer baselines. Normal transfer refreshes query source head/one-day correction overlap and retain historical rows across restarts, without automatic weekly full rescans. Explicit full audits remain available.
- Unchanged movements avoid duplicate DB revisions using DB-confirmed state; unacknowledged writes remain retryable. The captured movement endpoint has no verified delta cursor, so its current-list read remains necessary.
- Fresh-process 5,001-entry restoration, interrupted/corrupt archive handling, isolated PostgreSQL queries/grants/idempotency, source incremental counts, movement-write retry, known-answer cash ledgers and required offline lifecycle are covered in `docs/data_review_results.md`.
- Local implementation/isolated validation only; no hosted migration or deployment was performed. No new dependency or environment variable. Older source revisions outside the normal overlap require explicit audit.


### Cookie-first login presentation — implemented locally, 2026-11-11

- Login credentials remain hidden until the existing remembered-cookie probe completes. Successful restoration leaves the welcome card visible; absent/invalid cookies and recoverable failures expose ordinary login. Disabled remembered login exposes credentials immediately after server initialization.
- The welcome card uses the available responsive width and retains authenticated Logout. Restore retry, expiry and access denial update the same visibility state. No authentication/storage contract or request counts change.
- Focused visibility checks, 21 remembered-login checks and eight synthetic HTTPS browser checks passed, including delayed probing, zero credential-visible frames on successful restoration, failed transport/retry, server/browser restart and mobile overflow. Offline lifecycle results and performance assessment are recorded in `docs/data_review_results.md`. Local implementation only; hosted deployment remains separate.


### Chronological player points line — implemented locally, 2026-11-11

Order the amber points trace by its actual displayed date (round number breaks ties), preserving complete score/hover rows. Postponed rounds no longer draw backward across the date axis; undated round-axis fallback remains intact. All 15 focused chart checks passed. Browser validation was attempted but Chromium is absent; hosted/screenshot-specific verification remains pending. Performance review and limitations are recorded in `data_review_results.md`. No acquisition, persistence or dependency change.


### Contabo performance review — reviewed, 2026-11-11

The owner reports production now runs on a Contabo VM with Docker/Dokploy. This supersedes this plan's historical Posit Connect Cloud restrictions on hosting processes, but preserves database durability, context isolation and manual-action requirements. See [the prioritized review](contabo_performance_review.md).

Review complete; implementation and hosted validation have not begun. Recommended sequence: hosted baseline, bounded R compute worker for measured CPU-heavy factual work, browser countdown/optional-work lifecycle, durable accepted observation jobs, DB round-trip/derived-data optimization, then multi-process serving if justified. Python remains an optional implementation choice after workload/parity measurements. Unattended authenticated collection and trading are not selected or restored by this review.

Exit criteria for subsequent implementation: measured cold/warm and concurrent-session improvements with truthful freshness/completeness, responsive held-work tests, acknowledged durable results/restart recovery, context/generation rejection, bounded request/memory use, and relevant mobile/lifecycle/deployment checks. Actual VM sizing and hosted evidence remain outstanding; no speedup is claimed.


### LigaRadar application title — implemented locally, 2026-11-11

The dashboard header and explicit browser-tab title now read **LigaRadar**, matching the domain. Rendered HTML assertions and the offline lifecycle (13 checks plus eight tabs) passed. Static text only; no acquisition, persistence, dependency or environment changes. Performance review is recorded in `data_review_results.md`; production deployment remains separate.


### Compact player-table statistics — implemented locally, 2026-11-11

Narrowed Selling by and the screenshot rating/statistics columns using resizable column minimums; Acquisition Price keeps its existing width. Effective column/widget assertions, seven squad-price checks and the offline lifecycle (13 checks plus eight tabs) passed. Presentation only; no acquisition, persistence or dependency change. Performance review and validation limits are recorded in `data_review_results.md`; production deployment remains separate.


### Python background acquisition — implemented locally, 2026-11-11

Explicitly approved opt-in unattended factual acquisition supersedes the earlier compute-only recommendation. Docker starts a supervised Python service alongside Shiny; private headless R helpers reuse source parsing and the single accounting engine. Opted-in browsing consumes durable snapshots and queues priority work, while accounts without consent retain interactive acquisition. Manual transactions, preflight and readback retain direct source behavior.

Implementation includes separate encrypted token authorization/generation and renewal, source-verified membership/context isolation, tiered full-catalog acquisition, midnight–07:00 local quiet hours, durable source checkpoints, lease/leader recovery, acknowledged factual/chunk/manifest writes, prepared balances/ledgers, snapshot reuse and bounded Shiny resource updates. See [setup, interfaces, limits and rollout](python_worker.md).

Local source-contract, worker, database, known-answer finance, responsiveness, mobile and existing lifecycle checks are recorded in `data_review_results.md`. Production migration, actual Docker image build/start on the target host, authenticated source acceptance and Contabo sizing remain separate pending rollout checks; this milestone does not claim production deployment or a measured production speedup.


### Python worker production schema — applied, 2026-11-11

The approved background-acquisition SQL is applied to production project `ozhnextrcxxksswpnglt`, recorded by Supabase as `20261111231834_background_acquisition`. Eight worker tables, thirteen invoker functions, server-only grants, RLS, service-role read and indexed due-job lookup were verified. See [migration verification](background_acquisition_migration_verification.md). Docker deployment, key configuration, authenticated acceptance and VM sizing remain separate pending rollout checks.


### Post-login empty squad exception — implemented locally, 2026-11-11

Reproduced the reported `players_table_RV` data-frame assignment failure in the actual My Team module with a verified empty roster lacking the optional market flag. Initialize that flag with one value per existing row. The focused regression preserves pending/empty states and observation metadata; existing offer and offline lifecycle validation is recorded in `data_review_results.md`. Hosted redeployment and account-specific source acceptance remain separate.


### Background parser bootstrap repair — implemented locally, 2026-11-11

Fixed the worker decoder rejecting empty named argument lists after authentication removal. Existing encoded descriptors/resource keys remain compatible. Real Python/R helper tests now cover league bootstrap/discovery and unread notifications through durable publication; codec, snapshot reuse, finance, performance and offline lifecycle results are recorded in `data_review_results.md`.

Production diagnostics also confirmed the prerequisite `20261110225848_general_competition_context.sql` schema is absent: metadata persistence/read paths return 404, both metadata tables are missing and eleven factual tables lack competition columns. The later worker schema alone is insufficient. The existing prerequisite migration passed its isolated upgrade/rollback/security/index rehearsal (11 groups); production application approval, application redeployment and authenticated acceptance remain pending. The production incident is not marked resolved.


### Production context prerequisite and catalog persistence — applied and verified, 2026-11-11

Applied the missing competition-context migration and a focused default-catalog-upsert repair. Production now has the required tables, context columns, indexes, guarded views and server-only access. Both league-discovery jobs and the previously failing team-directory, pressroom and financial-snapshot jobs completed; durable snapshots and metadata were observed. See `competition_context_migration_verification.md` for exact migrations and `data_review_results.md` for isolated/live checks and performance limits.

This completes the missing-schema 404 and implicit catalog conflict repair. Full worker acceptance remains open: prepared finance rejects a cross-league fact with `fact_league`, and market acquisition has a helper `resource_parse` failure. Do not mark balance reconciliation or complete acquisition accepted until those distinct paths are traced and verified.


### Football league boundary, saved selection and market worker — 2026-11-11

Implemented source-based basketball exclusion across live reads, persisted checkpoint replay, resource hydration and league selection. Production block/preference schema is applied as `20261112030711_football_leagues_and_selection`; after explicit user approval, the separate fixed-table cleanup removed basketball league records/jobs/snapshots/context while preserving football and shared catalogs. Minimal blocked identifiers prevent reinsertion. See `league_preferences.md` for storage, cleanup and isolation contracts.

The account's last selected available league is now stored durably and restored before dependent league reads. The initial valid choice and later changes are saved; removed/blocked leagues use a valid fallback without inventing data, and delayed/error cases remain isolated/retryable. Fixed the football market worker's rejection of canonical `data.table` results rather than treating basketball removal as the market fix. Actual helper persistence/replay, source sport filtering, preference races, SQL policy/security, deployment packaging, performance and offline lifecycle checks pass as recorded in `data_review_results.md`.

Local implementation and live database policy/cleanup are verified. The R/Python/UI changes still require application/worker rebuild and restart; hosted market acquisition and browser restore across sessions remain acceptance checks. No source membership change, trading automation, credential change or background transaction was introduced.

### Finance worker context ownership and incremental results — 2026-11-11

Verified duplicate unresolved/resolved current-finance jobs and all-or-nothing publication as causes of prolonged blank balance loading. The current-context gate is applied live as `20261112035051_resolved_finance_jobs`; the unresolved job is paused without losing its 131 checkpoints or archive facts. Unknown histories remain isolated.

Implemented acknowledged, source-dated partial finance snapshots while acquisition continues, using the same accounting engine/ledger and existing lease-guarded database publisher. Added bounded publication/one ready preview, valid persisted award reuse with correction/settlement rechecks, and running-job refresh coalescing that retains explicit manual refresh behavior. Known-answer accounting, actual helper progress, persistence/failure/isolation, performance and full offline lifecycle results are in `data_review_results.md`; interfaces and rollout are in `finance_worker_progress.md`.

The source-time-safe publication migration is also live as `20261112041332_finance_progress_publication`; a finished finance result can replace its own preview without altering older source timestamps, while newer independent observations remain protected. Local implementation and live context/publication schema verification are complete. Dokploy automatically deploys branch pushes, as confirmed by the owner. Hosted preview publication, final history completion and production balance reconciliation remain acceptance checks after the new helper starts; partial snapshots do not certify them.


### Finance progress acceptance and cold-start evidence reuse — 2026-11-11

Observed an actual durable partial finance resource in production at `2026-11-12 04:30:36 UTC` after automatic deployment. Full history completion and reconciled production balances remain acceptance checks.

Fixed cold helpers reading the unknown archive before applying their admitted competition/season/scoring identity, and fixed the empty-row-array/list versus dataframe bridge contract. Explicit unknown archives/foreign requests stay isolated; no source timestamps or completeness are fabricated. Wrong-season cached award catalogs are reacquired and malformed DB replies remain failures. Five cold-helper checks, the actual accounting/progress suite and 20 Python tests pass; details and performance limits are in `data_review_results.md` and `finance_worker_progress.md`. This private-helper follow-up requires the next automatic Dokploy deployment.

### Finance completion investigation: safe timeout counters — 2026-11-12

Owner-provided production logs confirm repeated `finance_timeout`; full calculation completion remains open. Implemented counter-only timeout diagnostics in the private helper/Python protocol, with strict whole-code allowlisting before existing logs and leased job-failure persistence. No private snapshot extraction is required. Dedicated timeout checks (three groups), Python (21 tests), actual accounting/progress (five groups) and offline lifecycle (13 checks/eight tabs) pass. Performance review finds no added requests, writes, polling, timers or serving-process work. Automatic deployment and the next production diagnostic are pending acceptance; do not mark the underlying finance defect complete. See `finance_worker_progress.md` and `data_review_results.md`.

### Historical lineup recovery — 2026-11-12

Implemented and isolated-tested fixes for a team point-history repair trapped behind lineups, repeated batch accounting, valid detailed lineup records dropped by an expanded-R-size check, and redundant typed snapshots of private finance task envelopes. Successful raw lineup evidence remains durable, scoped and source-timestamped; JSON validation/writes run in existing acknowledged batches of 50. A fresh-controller regression reuses all 120 saved lineups without further lineup acquisition; negative/unknown/ledger and revised-signature checks remain intact. Added validated handler names to safe warning logs so future parse warnings are attributable. No authorization, source freshness or timeout-budget relaxation.

Focused regressions, accounting/history/cache/ownership/classification suites, Python 21 tests, lifecycle 13 checks/eight tabs and deployment checks pass. A rich synthetic real-helper bridge saved 120 lineups and completed locally in 168.69 seconds; this is not production HTTP/database throughput. Performance/memory limits and actual checks are recorded in `data_review_results.md` and `finance_worker_progress.md`. The manifest was regenerated/inspected and private attachment images explicitly excluded. Automatic deployment, actual current-season lineup saves and final finance completion remain production acceptance checks; do not mark historical reconciliation complete from a partial preview.

### Verified archive recovery follow-up — 2026-11-12

The first lineup-backlog deployment cleared the queued team repair but still timed out with 48 lineups pending and no current-season lineup saves. Read-only joins identified 99 previously stored unresolved lineup observations matching current account/league/team/opaque-round identities. Implemented candidate-only bounded lookup and exact current-signature/closure/context/timestamp validation before scoped durable reuse. Unknown archives are not aliased wholesale or relabeled in place; original observations remain intact, source times/provenance are retained, conflicting or unmatched records still require acquisition, and known current records are never replaced by an archive.

Five archive regression groups pass, including actual-controller persistence without a new source read and the independent 116 ledger; the 120-lineup/restart, race, reconstruction, finance/cold-context and lifecycle suites pass. Performance review and production limits are recorded in `data_review_results.md`/`finance_worker_progress.md`. The next automatic image must demonstrate accepted source signatures, current-context persisted records and final completion before the production finance issue is complete.

### Production finance loading acceptance — 2026-11-12

Verified live: 108 current-context historical lineups stored, including 24 exact-validated archive recoveries; final finance snapshot `ok` published at 14:10:53 UTC and the job completed at 14:11:26 UTC with last_error cleared/attempts reset. The demonstrated indefinite-loading path now completes. This milestone does not certify all historical/private balance reconciliation: snapshot completeness remains unknown and per-team confidence/missing-data/source-age labels remain intact.

Also removed redundant full JSON reserialization/normalization from the private finance-view row decoder while preserving exact nested list payloads and canonical outer frames. Ten-rich-row synthetic decode measured 0.022 versus 3.582 seconds locally. Decoder, cold-context, accounting, detailed-evidence, archive, Python (21) and lifecycle (13/eight tabs) checks pass. No schema/dependency/source-time/serving-file/manifest change. The final helper performance-image rollout requires its own acceptance; see the measured review and limits in `data_review_results.md`/`finance_worker_progress.md`.

### Roster/ranking follow-up — 2026-11-12

New owner logs identify parser failures for round standings and team rosters. Account remained active and the finance lease warning coincided with credential renewal; finance subsequently completed again. Reproduced/fixed successful ranking data being rejected because an optional cache-read diagnostic poisoned the outer result. Added independently allowlisted category/resource/HTTP-status and codec failure codes for the next roster retry; the original production roster exception has not yet been reproduced or declared fixed. Removed duplicate top-level typed encoding while retaining shared child persistence and all acquisition/auth/freshness checks.

R recovery/privacy/encode tests, actual-helper failed-cache recovery with durable result/checkpoint restart reuse, Python 23, classification/cache suites and lifecycle 13/eight tabs pass. Task-only manifest checksums and measured scope/limits are in the review. Next automatic deployment must establish the roster failure cause and verified banner data availability; do not treat earlier finance completion as acceptance of every endpoint.

### 2026-11-12 — Worker live view and rejection recovery (implemented locally)

Added guarded per-view worker subscriptions that outlive the 120-second display wait, durable-version replay through shared resources/memory caches, browser-specific detach, and explicit HTTP-200 native error rejection/checkpoint bypass. Local regression and offline lifecycle checks pass; no source/authentication guard was removed. Production own-roster and round-ranking acquisition remains an open exit criterion pending successful post-deploy retrieval/persistence and correct live rendering. See the 2026-11-12 review entry for checks and performance limits.

### 2026-11-12 — Future round standings evidence (implemented locally)

The round-ranking getter can now reuse a fresh fully scoped official fixture calendar to return a truthful not-started state until kickoff, preserving the calendar's original timestamp and avoiding an invalid standings request. Regression coverage rejects stale/incomplete/conflicting and foreign calendars, generic future labels and running/final rounds. Production roster and finance source failures remain unresolved; the worker heartbeat alone does not satisfy the acquisition exit criteria.

### Cached primary finance display — 2026-11-12 (implemented locally)

- Fixed expiry-only loss of banner offer totals, committed balance and configured spending allowance. Complete persisted team/market observations remain usable as explicitly cached display evidence; fresh observations still govern solvency verification and all manual-action preflights remain unchanged.
- Existing context-scoped database snapshots, source timestamps, expiry and worker update subscriptions are reused. No acquisition, schema, dependency or timer changes. Partial/malformed/missing evidence remains unavailable.
- Exit checks: known-answer reservation/debt tests, compressed database-snapshot restoration through the real banner, shared-read/clock/navigation request checks, worker live updates and offline Shiny lifecycle. See `docs/debt_and_round_countdown.md` and `docs/data_review_results.md`. Deployment and confirmation of actual production payload completeness are pending.

### Worker-backed round-history bootstrap and replay — 2026-11-12 (implemented locally)

- Reproduced the screenshot's zero-of-527 stall and two unknown initial-source errors with the baseline controller and successful expired typed worker snapshots. Reuse factual history without renewing source age; preserve genuine failures, sparse/unknown scores and strict season/scoring isolation.
- Retain bounded active worker interests after initial promise settlement and consume affected resource versions automatically. Skip identical metadata so repeated scoring publications do not reread the full matrix. Use the existing two-slot acquisition and acknowledged durable score/check persistence.
- Local exit checks: 527-player stored replay, failed-waiter recovery, source timestamp preservation, partial-coverage payloads, acknowledgement failures, idle request counts, context guards, existing recovery/async/missing-score/competition tests and offline Shiny lifecycle. See `docs/round_points_matrix.md` and `docs/data_review_results.md`. Production deployment and the user's live 527-player coverage remain separate acceptance checks.

### Nested listing bids blocked roster freshness — 2026-11-13

Implemented locally and verified against explicitly authorized failing worker
checkpoints: nested own-listing bids expanded into extra data-frame columns;
positional renaming corrupted player identity/price/score fields and caused
`resource_parse_unknown_roster` on the roster/listings join. Preserve one player
row, retain nested facts as list columns, and protect opaque identities from
numeric conversion. All 20 roster/15 listing rows now match source fields in
offline replay. Synthetic actual-worker publication/restart reuse, clause
reconciliation and offline lifecycle pass. No source payload is committed.
See `player_data_availability.md` and `data_review_results.md` for contracts,
performance and checks. Production image rollout and a successful fresh stored
roster/transaction version in the affected browser remain acceptance checks;
separate `source_rejected` failures are not declared fixed by this parser repair.

### Healthy worker stalled after catalog publication — 2026-11-13

The post-parser-rollout screenshot still showed stale prerequisites. Production
metadata demonstrated a live heartbeat, both lanes without job leases, and no
new acquisition while the Python `publish()` loop sequentially enqueued 2,108
catalog discoveries per league. Implemented bounded acknowledged durable queue
batches, reusing unchanged jobs without row rewrites and retaining existing
account/leader/consent/exclusion/context guards. A 527-player catalog now needs
17 RPCs instead of 2,108. No source-rate change or UI warning suppression.

Local SQL/worker/lifecycle checks pass. The additive server-only function was
applied to production as `20261113043948_worker_discovery_batches`; permissions
and guarded empty acknowledgement were checked. Automatic worker image rollout
and fresh stored roster/transaction versions remain the production acceptance
criteria. See `python_worker.md` and `data_review_results.md`. The screenshot's
independent source-rejection and schema diagnostics are not declared repaired
without their own source/persistence evidence.

### Discovery batch rollout evidence — 2026-11-13 04:46 UTC

The restarted production worker invoked the new batch RPC (22 recorded calls
across normalized statement forms; maximum server execution 120.309 ms). After
targeted requests through the existing opted-in queue, a roster job completed
at 04:46:00 UTC and its transaction job at 04:46:35 UTC. At 04:46:37 UTC both
persisted snapshots were simultaneously `ok`, fresh and error-free for one
context; remaining queued contexts were still acquiring. This demonstrates
recovery of the acquisition path, not live mobile-browser acceptance or repair
of the independent source-rejection/schema diagnostics. No source timestamps
or source facts were manually rewritten.

### Continuing stale clause panels and optional finance rejection — 2026-11-13

The owner's 05:23 screenshot disproved sustained availability after the earlier
isolated successful snapshots. Investigated ongoing request scheduling and
repeat persistence. Implemented separate expiry/manual invalidation, protected
foreground claims and resource urgency, consistent five-minute recent-point
cadence, acknowledged native/payment fingerprint persistence/reuse across helper
restarts, and finance-only optional rejection delivery to the R engine with
truthful partial results. No freshness gate or acquisition preflight is bypassed.

SQL scheduling migrations were applied and checked. Local worker, accounting,
source expiry, manual clause refresh, persistence/restart and offline lifecycle
checks pass. The exact cause of the external source rejections is not declared
fixed; broad snapshot export was rejected by automatic review and was not
retried indirectly. Production sustained freshness/mobile acceptance remain
separate from these implementation checks. Contracts and limits are in
`worker_freshness_recovery.md`; executed results are in `data_review_results.md`.

### Keep core observations warm without a browser — 2026-11-13

Rollout inspection identified an idle foreground lane when no browser demand
was present, despite due core resources and long routine work. Extended the
protected lane to normal due short core reads with policy urgency >=9; bulk
catalogs/history and long finance remain excluded. Applied forward migration
`20261113055513_worker_core_read_lane`. Source counts/concurrency/intervals,
consent/context/quiet-hours checks and source deadlines are unchanged. Five SQL
regression groups pass, including no-browser core claims and bulk exclusion.
Production immediately resumed ordinary roster acquisition in the protected
lane. Sustained source freshness remains under observation, not certified by
one newly started job. See `worker_freshness_recovery.md`.

### Close completion-versus-source scheduling gaps — 2026-11-13

Production warm pressroom runs improved to 12.52/22.59 seconds after durable
acknowledgement reuse, but snapshots still had gaps: next due was completion+60
while validity was source+60. Added bounded duration-aware prefetch for successful
short core resources and removed the redundant completion+interval claim gate
outside quiet hours. Source timestamps/validity remain unchanged; quiet hours,
manual refresh races and failure/partial cadence retain their existing guards.
Also isolated publication source time per resource, preserving earliest actual
source/checkpoint fallback for composites instead of allowing an unrelated old
child to backdate a fresh sibling. The forward migration is applied; local SQL,
Python, finance and lifecycle results are in `data_review_results.md`. Sustained
live freshness remains an acceptance check until repeated cycles are observed.

### 2026-11-13 — Clause worker deadline and duplicate prerequisite acquisition

Implemented locally and SQL deployed: clause summaries use the required 60-second
cadence/core priority, with worker-only renewal of observations aged 30 seconds;
equivalent unresolved roster/pressroom jobs yield to resolved current-context
peers without deleting observations. See `docs/worker_freshness_recovery.md`.
Production SQL version `20261113064338`; R/Python container redeploy and multiple
successful production clause/history cycles remain outstanding. This is not a
claim that the reported source rejections or transfer screen are resolved.

### 2026-11-13 — Independent clause schedule and stable GUI verification

Implemented locally: timestamp-only roster/history observations no longer restart
transfer checks; brief prerequisite expiry pauses new queue starts without
cancelling valid in-flight work. Passive clause subscriptions consume independent
worker results without GUI expiry demands. Background clause cadence is 300
seconds, durable display subset v3 expires at source +300; transaction preflights
unchanged. SQL deployed as `20261113070822_worker_clause_cadence` (four jobs verified
at 300/base 3). Container redeploy and production end-to-end confirmation remain.
Separate history marker HTTP400/PGRST204 remains unresolved; safe missing-column
diagnostics added to obtain the specific failing field after redeploy. See
`docs/worker_freshness_recovery.md`; no milestone for production recovery is closed.

### 2026-11-13 — Root repair: marker row names and unresolved GUI resources

Implemented locally and SQL deployed (`20261113121612_worker_resolved_handoff`):
remove implicit R `_row` serialization from DB writes, retain marker source
microseconds, retry bounded failed payloads without source reacquisition, and
hand unresolved consumers to canonical resources through additive verified RPC
redirects. Clause progress remains independent of GUI scheduling, at300 seconds,
with short-lane ordering that avoids bulk-history starvation. Context mismatch
and obsolete callbacks remain rejected; historical rows are never relabelled.
See `docs/worker_resolved_recovery.md` for exact checks, performance and limits.
Required lifecycle13/eight tabs passed. Production container deployment and two
five-minute end-to-end acceptance cycles remain open; no production recovery
milestone is closed solely by local tests or SQL rollout.

### 2026-11-13 — Auto rollout, clause aging and observed cold-page transfers

Owner confirmed push-triggered Dokploy deployment. Production checks exposed
starvation behind continuous normal core reads; aging SQL deployed as20261113142423
and all three active clause jobs refreshed twice afterward. Cadence remains300
seconds with consent, quiet hours and source deadlines unchanged. Cold transfer
panels can display successful stored observations while roster/history is stale,
with original times, explicit observed labels and warnings. This explicit mode
returns no usable capacity counts/IDs and cannot certify current membership.
Source acquisition is not started by the observed display path. Local regressions
and required lifecycle pass; mobile screen recovery and completion-marker POST
success still require production confirmation. See `docs/worker_resolved_recovery.md`.

### 2026-11-13 — Stable background rendering and saved-page recovery

Implemented locally: account-scoped, change-only status publication and direct
replay of already-arrived worker observations without an artificial loading
state. Autonomous acquisition cadence stays independent of GUI behavior;
manual refresh, real stale data and context boundaries retain their guards.
Saved-page reads use bounded foreground recovery with safe failure diagnostics;
the precise failure behind the reported production HTTP200 remains unconfirmed.
Mobile360/desktop1440 fixtures show zero redraws during unchanged polls and one
paint for a changed balance. Required offline lifecycle and focused regressions
pass. See `docs/worker_render_stability.md`; authenticated production screen
confirmation remains open after push-triggered rollout.

### 2026-11-14 UTC — Autonomous acquisition and database-only GUI

Implemented and locally verified: opted-in display reads/polls/Refresh/login
renewal/cache invalidation cannot enqueue acquisition; database enrollment seeds
canonical discovery and the worker independently covers display queries. Fixed
empty-argument/account-scope identities, materialized acknowledged points/clause
views from summaries, and removed duplicate card-history acquisition. Fixed
completion-based cadence and fair query-family scheduling replace validity
chasing and UI priority demand. Manual offers retain explicit live verification.

SQL read-only/seed/identity/fairness tests8, GUI boundary7, manualoffer4, card2,
Python31, codec20, discovery7 and derivative4 pass, as does required lifecycle13
plus8 tabs. Mobile360/desktop1440 tests show zero idle redraws and zero acquisition
on Refresh. See `docs/worker_database_boundary.md`. Production migration must
precede the auto-deploying push; Supabase confirmation expired twice and rollout
is pending that connector confirmation. This milestone is implemented locally,
not yet certified as production backlog recovery.

Rollout update: owner approved the connector confirmation. Production migrations
`20261114053800_worker_database_read_boundary` and
`20261114053847_worker_autonomous_cadence` succeeded; server-only invoker privileges,
three-argument stable read interface, retired-card job count0 and capacity300s
were verified. Implementation commit `df6b8d9` pushed to the auto-deploy branch.
Sustained hosted source progress and authenticated screen acceptance remain
separate from these migration checks.


### November 14: stable stored-history display and unchanged-observation rendering

- Implemented the follow-up to the reported 432/527→14/527 reset: worker-mode round history uses acknowledged league database rows/checks directly, without 527 individual snapshot readers or fitness-driven demotion. One shared asynchronous database reread runs at most every 60s while incomplete and 300s once settled; failures/partial reads preserve prior facts and corrections remain visible.
- Historical database identity survives freshness expiry while fresh checks/manual actions retain strict deadlines. New actual context observations still replace old identities.
- Presentation projections prevent new source timestamps with unchanged facts from rebuilding Today cards, the financial heading, transfer/position displays or readiness/league ID dependencies. The worker banner updates its inner text independently.
- Discovery can reuse expired successful dependency identities only through its restricted bridge message. A guarded one-off migration retires redundant idle legacy summary jobs while preserving all factual history.
- Local verification and hosted aggregate evidence are recorded in `docs/data_review_results.md`; signed-in production acceptance remains separate from the offline/browser checks. See `docs/worker_display_history_recovery.md`.

- Production job cleanup applied successfully as `20261114140350_worker_summary_job_retirement`; 1,326 obsolete jobs retired, all saved history retained. Code rollout follows the tested commit/push.


### November 14: distinguish saved transfer observations from failed acquisitions

- Follow-up to the remaining orange roster warning: successful worker observations now use an explicit observed display state with original source times; ordinary freshness expiry does not become a failed-fetch message. Missing/partial/failed/mismatched evidence remains incomplete.
- Cached financial values retain their strict freshness status and now explain their meaning with separate balance/offer observation times. No scheduling interval or deadline is stretched. Strict capacity and manual-action checks remain unchanged.
- Reconciliation rejects summaries older than their transactions and retains elapsed transfer schedules until newer evidence resolves them. The GUI does not duplicate already-persisted worker clause observations.
- Local verification and hosted checks are documented in `docs/data_review_results.md`; authenticated production acceptance remains separate.

- Also fixed the independently reproduced delayed cadence promotion: idle successful summaries shortened from hourly to five-minute collection now honor that next due time. Guarded repair/migration applied as `20261114144934_worker_shorter_cadence`; equal-interval rediscovery, source deadlines and failed/active jobs remain unchanged.


## Next-round clause departures in Lineup and My Team — 2026-11-14

Implemented locally: share the existing scoped clause-transfer source across My Team and Lineup; compare observed departure dates with the next kickoff; exclude departures at/before kickoff from Best XI and bench even when injury exclusion is overridden; reject selecting/saving known departures while retaining the official lineup/draft for correction. Missing departure evidence stays unresolved. My Team highlights those roster rows with a reddish background and an explanatory legend, preserving actual ownership/count/value.

The existing database snapshots, original observation/completeness metadata and bounded queue remain the source of reusable transfer evidence. No new service, schema, dependency or timer. Focused offline, lifecycle and browser verification and performance limits are recorded in `data_review_results.md`; local verification does not claim authenticated hosted acceptance.


### November 24: sortable received offers

My Team displays received bids in one sortable table with numeric Offer and Profit columns, club crests and the same compact player names as Lineup. Each name opens its bid. The table uses existing roster observations and keeps the source clock independent of rendering. [Display contract](squad_table_prices.md) and [verification](data_review_results.md).

### November 25: compact received-offer rows

The received-offers table uses compact, bordered player buttons, single-line headers and values, and **Liga Radar** for system bids. Compact column spacing and table-local horizontal scrolling support narrow screens. The existing roster projection supplies all table data. [Verification](data_review_results.md).

### November 14: compact system offers

- Implemented and verified locally: My Team groups system offers under one **Futmondo system** heading with compact rows. Rival/unknown offers retain individual source labels above the system group; every bid, amount, gain/loss, exact-offer link and source-status message is preserved.
- Existing received-offers checks pass; synthetic Chromium checks at 320/360/390/1440px confirm grouping, mixed/unknown bidders, wrapping and unchanged prices/links. Performance results and limits are recorded in `docs/data_review_results.md`. No dependency, schema, acquisition or persistence change; authenticated hosted appearance remains unverified.


## Lineup status duplication and expired schedule observations — 2026-11-14

Implemented locally: remove the routine departure-exclusion paragraph, replace the long Best XI mismatch explanation with one reason-specific line, and distinguish unknown inputs from actual changed inputs. Fix worker schedule expiry clearing the verified completed-round window and falsely warning about unchanged Last N settings. Reuse the existing persisted worker observations with original timestamps, complete acquisition evidence and exact scope, retaining separate source read errors through the shared root adapter. No new source acquisition, storage, dependency or timer. Verification/performance and the separate snapshot-save investigation are recorded in `data_review_results.md`; hosted acceptance remains separate.

### Information icons throughout the UI — implemented locally (2026-11-15 UTC)

- Data/source/cache/update explanations now use a shared closed `i` disclosure.
  Errors use red icons with details and existing Retry controls inside. Header,
  worker status, cards, tables, Lineup, rankings, awards, plots, login and settings
  retain their source evidence without displaying technical paragraphs by default.
- Numerical values, missing-value semantics, durable database reuse, context
  isolation and all manual-action checks remain unchanged. Normal loading is
  distinct from a failure. Source-clock text updates independently; paired chart
  and diagnostic consumers share existing reactive results.
- Local exit criteria: keyboard/touch expansion, responsive light/dark rendering,
  retained diagnostics/error severity, no acquisition from toggles, focused
  regressions and the offline lifecycle harness. See `ui_information_disclosures.md`
  and `data_review_results.md`. Production appearance is not established by local
  checks; the standing branch push triggers the configured deployment.


### Lineup snapshot and calendar error causes — implemented locally (2026-11-15 UTC)

- Approved read-only inspection confirmed the screenshot's two causes: complete saved calendar parser results had unknown worker-envelope completeness; lineup answers omitted the scoring selector while matching authoritative custom settings. The request context and snapshot payload therefore disagreed before any database POST.
- Resolve omitted scoring only from complete exact-scope authoritative metadata and matching custom configuration. Preserve current identity over older shared history. Save and reuse successful validated snapshots through the existing database contract, retaining worker source clocks/deadlines and stale status.
- Publish round completeness correctly for new worker snapshots and strictly reconstruct the missing envelope mapping from existing persisted parser proof. Real partial/error/context failures remain red disclosures. No data is invented or source freshness extended.
- Focused persistence/calendar and browser regression checks, required lifecycle results and performance limits are recorded in `data_review_results.md`. Production evidence was inspected without mutations; authenticated hosted acceptance remains separate from the local implementation and branch rollout.


### Collapsible player filter boxes — implemented locally (2026-11-15 UTC)

- Both shared player-table filter layouts start collapsed behind **Filters** and a
  directional arrow across Today, Market, Players, My Team and rival squads.
  Native keyboard/touch expansion retains active selections, with the position
  breakdown, recent-round average and tables still visible.
- This is a presentation change with no acquisition, persistence, dependency or
  schema change. Verification and performance results are recorded in
  `data_review_results.md`; authenticated hosted appearance remains unverified.


### Average points × euro trend — implemented locally (2026-11-15 UTC)

- Today and Players show **Avg N × Trend (€)** immediately beside their existing
  average/price ratio, using the exact displayed N-round average and observed
  euro trend. Signed/zero values remain numeric; unknown values remain blank.
- The new metric has the same badge palette with an independent source-wide
  range and updates through the shared enrichment/widget paths. No acquisition,
  persistence, dependency or schema change. Verification and performance results
  are recorded in `data_review_results.md`; hosted acceptance remains separate.


### Worker player-card availability recovery — implemented locally (2026-11-15 UTC)

- Fixed the unreachable recovery path caused by 300-second stored capacity collection and the original 15-second action deadline: non-owned cards expose explicit **Verify availability** even while the saved capacity is missing or loading.
- One asynchronous, context-guarded live verification enables the existing market/owner/clause controls only after success. Duplicate clicks coalesce; failed/partial/undated/expired results remain blocked and retryable. Independent submission preflights and database-backed factual observations remain intact.
- Passive card visits and Refresh remain database-only. No schema, dependency, cadence or automatic transaction change. Local focused/browser/lifecycle checks and performance limits are recorded in `docs/data_review_results.md`; production acceptance remains separate from the branch rollout.


### Live availability expiry after verification — implemented locally (2026-11-15 UTC)

- Reproduced the remaining expiry through the actual card, native parsers and live adapter: slow market/transfer checks outlived funds refreshed earlier in the same check. Repair long-lived dependencies/candidates before funds/offers; one final bounded repair handles sibling delays without extending source timestamps or retrying failed facts.
- Preserve captured factual identity during live bypass and explicit submission scope. Exact database history baselines and a just-verified capacity are now reused instead of falling into unknown-context cold reads. Explicit archive/foreign contexts remain isolated and conflicting current identities are rejected.
- Native delayed-source, actual-card, durable baseline/save/restart, submission-reuse and lifecycle verification are recorded in `docs/data_review_results.md`. No schema/dependency/cadence change or production mutation is needed. Authenticated hosted timing remains separate from local verification and the branch push.


### LigaRadar loading animation — implemented locally (2026-11-15 UTC)

- Replace the launch spinner with a responsive pitch-to-murmuration-to-radar loop; show a compact scene and visible status while authenticated leagues and the first page load. Readiness dismisses the graphic immediately through the existing lifecycle.
- Reuse light/dark tokens; provide static reduced-motion/canvas fallbacks and stop drawing when hidden, offscreen or removed. Bound particles, pixel density and frame rate with no new dependencies, data requests, server timers or persistence changes.
- Visual, performance, startup and exact task-only verification results and limits are recorded in `data_review_results.md`. Production acceptance remains separate from local validation and the branch push.


### Avg N × Trend in millions — implemented and verified locally

- Today and Players display **Avg N × Trend (€M)** in millions with exactly three decimal places, including trailing zeros. Numeric products, sorting, missing values and color ranges remain intact.
- Actual emitted callbacks, existing metric suites and the required offline lifecycle pass. The display adds constant work per visible cell and no acquisition or persistence work. Hosted appearance remains unverified; details are in `docs/data_review_results.md`.


### LigaRadar app branding — implemented and verified locally

- Replace app-owned Futmondo copy across Welcome, navigation/loading, market actions, lineup, notifications, administration, consent and errors with LigaRadar. Preserve the explicit Futmondo credential notice.
- Project saved system-offer/transfer/source labels at display time; canonical API identifiers, observations and manual-action contracts remain unchanged. No migration or dependency change.
- Focused synthetic checks, login browser checks and the required offline lifecycle passed. Performance review and local verification limits are recorded in `docs/data_review_results.md`; authenticated hosted appearance remains unverified.


### Lineup note visibility — implemented and verified locally

- Show the Best XI summary directly, followed by the visible save reminder. Remove static refresh help while retaining actual load/refresh errors. Show score coverage only for missing player averages; keep read and database-save failures reportable independently of completeness.
- Existing focused module checks and four offline browser variants pass. No acquisition, persistence, dependency or schema changes. Performance review and validation limits are recorded in `docs/data_review_results.md`; authenticated hosted appearance remains unverified.


### Readable notification dates — implemented and verified locally

- Notification headers now show only the league and a date such as **12 Nov 2026, 12:34 UTC**, with no source-name prefix. Last-refresh dates use the same format.
- Retain original timestamps, source-filter values and read/action behavior. Reject malformed timestamp labels without manufacturing midnight; focused known-answer/rendered-output checks and the offline lifecycle pass. Performance and hosted/mobile validation limits are recorded in `docs/data_review_results.md`.


### Remove generic cached-amount copy — implemented and verified locally

- Remove the generic cached-amount explanation and saved-observation paragraph from financial displays. Preserve observed amounts, freshness flags, source times, unavailable/error feedback and manual-action checks.
- Focused finance/rendering checks and the required offline lifecycle pass. No new data access or persistence behavior; performance results and hosted/mobile limits are recorded in `docs/data_review_results.md`.


### Collapsed notification filters — implemented and verified locally

- Group read status, source, event, current-league and Refresh controls in a full-width **Filters** box, collapsible and initially collapsed. Retain existing input IDs/defaults and keep notification cards/status outside it.
- Existing notification checks and synthetic desktop/mobile browser checks pass. Native collapse behavior adds no acquisition or persistence changes; performance review and hosted limits are recorded in `docs/data_review_results.md`.


### Center dialog dismissal and shorten picker help — implemented and verified locally

- Center direct Close/Cancel footer buttons on their own row so the floating Refresh button does not obscure them on phones. Preserve other footer actions and native dismissal. Remove the lineup picker sentence explaining missing-score dashes while retaining unknown-score display and round-window help.
- Synthetic Chromium checks pass at 320/360/390/1440px, alongside the existing lineup browser suite and required offline lifecycle. No acquisition, persistence, dependency or schema changes. Performance review and hosted validation limits are recorded in `docs/data_review_results.md`.


### Rotating 3D pitch and rising players — implemented locally (2026-11-15 UTC)

- Extend the loading loop to 15 seconds with a perspective tilt/yaw, 22 figures rising from the pitch, and the same particles moving from their silhouettes into the flock. Readiness still dismisses loading immediately.
- Keep the existing 320/180-particle limits, 30 FPS cap, compact legibility, themes, reduced-motion fallback and hidden/removal cleanup. Native Canvas 2D projection adds no library, model, texture, data request or server work.
- Geometry, mobile/desktop visual, loop-continuity and performance checks are recorded in `data_review_results.md`, together with the required offline lifecycle and deployment checks. Local validation and branch delivery remain separate from production acceptance.


### Futbolín figures and distinct team tones — implemented locally (2026-11-15 UTC)

- Replace the rising stick figures with solid table-football shapes: round heads, molded shirts, rigid lower bodies and broad kicking feet. Retain both foot corners in the particle morph at both rendering budgets.
- Distinguish the teams with theme-derived green and gold tones, consistently reused by the figures, flock particles and radar dots. Existing timing, reduced-motion fallback, particle/frame bounds and loading readiness remain unchanged.
- Local visual, geometry, performance and offline verification results are recorded in `data_review_results.md`; production acceptance remains separate from the branch push.


## Login feature comparison tiers — 2026-11-14

Status: **implemented and verified locally; hosted rollout unverified**.

Replace generic welcome cards with an evidence-backed inventory of LigaRadar additions, grouped into Essentials and Advanced. Render the tiers in two columns at desktop widths and one on mobile, preserving the list across authentication updates. Item descriptions start collapsed and open from a title with a chevron, using native keyboard-accessible disclosures. No commercial copy or feature gating. `docs/feature_comparison.md` records exact official equivalents, specific additions and evidence limits; `Agents.md` requires checking every new/expanded feature against the official app and maintaining both lists. No data acquisition, persistence, cache, dependency or access-policy changes. Verification and performance findings are recorded in `docs/data_review_results.md`; branch delivery is separate from hosted acceptance.


## Championship empty asking prices and clause dates — 2026-11-14

Status: **implemented and verified locally; hosted rollout unverified**.

Repair the championship table's missing price source by joining the existing
shared market resource by player ID, with independent asynchronous loading,
context isolation, safe failure/stale feedback and existing durable DB snapshot
reuse. Preserve missing prices for players without market listings. Format the
already-parsed clause transfer date independently of clause lock expiration and
explain that the default active-clause filter excludes pending transfers. Local
capture replay, delayed-source/recovery/isolation, persisted-snapshot reuse,
performance and offline lifecycle checks are recorded in `data_review_results.md`.
No schema, dependency, automation or login inventory expansion is required.


### Pinned player-table crests and positions — implemented locally (2026-11-14)

- Split the existing club crest from Name into its own narrow column, visually
  joined to Name without a border. Pin Crest and Position in every shared player
  table; Name and statistics scroll. Retain default combined identity rendering
  for Best XI cards and existing source metadata, filters and player-card actions.
- Native widget offsets and theme-aware opaque cells retain resizing and row
  states without additional requests, persistence, timers or scroll handlers.
  Focused rendering, synthetic desktop/mobile browser and required offline
  lifecycle checks and limitations are recorded in `docs/data_review_results.md`.
  Branch delivery is separate from hosted deployment/acceptance.


### Compact pinned recent average — implemented locally (2026-11-15)

- Reduce Avg Last N from 110px to 84px, pin it beside the crest, and unpin Position.
  Preserve the borderless crest/name join, numeric sorting/coverage/tooltips,
  adjustable N and resizing. Native sticky offsets leave a 120px default pinned
  area; no acquisition, persistence, dependency or schema changes.
- Focused column/known-answer average checks, synthetic mobile/desktop browser
  checks and the required offline lifecycle are recorded in
  `docs/data_review_results.md`; branch delivery remains separate from deployment.


### 2026-11-15 — Explicit scheduled-clause purchase exception

Owner-authorized addition: an individually confirmed purchase at a rival's published clause opening, independent of factual-sync consent. Implemented locally: server-only durable schedules/attempts/evidence, separate encrypted purchase authorization, shared offer reservations, supervised Python execution, cancellation, price caps, lock updates from existing observations and source checks, five-minute expiry, response reconciliation and acknowledged next-login outcomes. See `docs/scheduled_clauses.md`.

The database migration is applied and live queue claims confirm production scheduling is enabled. The temporary diagnostic captured `api.error.not_found` on a reported-locked clause. That native rejection ends the attempt, and the diagnostic and its opening-date bypass were removed. Enable timing retries only if Futmondo provides evidence that distinguishes a temporary lock from other causes. Controlled hosted purchase, restart, capacity and opening-lag acceptance remain open. See `docs/scheduled_clauses.md`.

### Today heading information icon — implemented locally (2026-11-15)

- Remove the introductory market/balances/transfers information icon from
  `today_UI()` at the owner's request. Keep the existing page heading and outputs.
- Focused offline UI rendering and deployment checks pass; performance review
  and verification limits are recorded in `docs/data_review_results.md`.
  This presentation reduction adds no capability or data behavior. Branch
  delivery is separate from production deployment.


### Login coach status recovery — implemented locally (2026-11-15)

- Repair the terminal unknown-state latch when shared/background team information
  exceeds the coach check's twenty-second freshness window. Use one asynchronous
  scoped safety read and permit recovery from later verified shared data.
- Reuse compact, context-isolated database coach observations before acquisition;
  retain strict expiry and a post-action cutoff for confirmation. Keep opt-out,
  login-only scope, duplicate protection and no mutation replay.
- Focused recovery (9), existing coach/awards (11), deployment (3) and required
  offline lifecycle (13 checks plus 8 tabs) pass. See `data_review_results.md`
  and `coach_and_round_awards.md`. No schema/dependency changes; production
  deployment and authenticated verification remain separate.


### Automatic player availability on opening — implemented locally (2026-11-15)

- Remove the initial Verify availability click for Background sync player cards.
  Opening automatically runs the existing bounded asynchronous factual check
  when stored capacity cannot establish availability; valid scoped durable
  observations and native team calculations are reused first.
- Retain failure/expiry retry, strict source deadlines, context cancellation,
  duplicate protection and independent manual-action submission preflights.
  Same-context redraws cannot retrigger acquisition; no recurring polling or
  transaction is introduced. This restores the existing card-opening workflow
  in worker mode, without adding a new product capability or login-tier entry.
- Focused recovery/native/completeness/expiry/dialog checks, final mobile/desktop
  browser checks and the required offline lifecycle pass; measurements and
  limitations are in `data_review_results.md`. Deployment remains separate.


### Zero-centered compact Avg N × Trend — implemented locally (2026-11-15)

- Center the trend product's badge colors on true zero using the full-source
  maximum absolute magnitude: neutral zero, red negative, green positive.
  Preserve raw products, numeric sorting, missing values, source-wide domains
  and the existing millions/three-decimal display.
- Reduce its default width from 145px to 104px with a three-line header; retain
  resizing. Other metric palettes and acquisition/persistence are unchanged.
- Color/contrast contracts (10 R checks plus client fixtures), known-answer
  products (4 groups), six mobile/desktop/theme browser configurations and the
  required offline lifecycle pass. Performance and limits are recorded in
  `data_review_results.md`; hosted deployment remains unverified.


### Phone value/points chart axes — implemented locally (2026-11-15)

- Request three compact date ticks with DD/MM and year on separate lines,
  retaining exact hover timestamps and every valuation/round observation.
- Match valuation and points tick labels/titles to their existing green/amber
  lines, including the independent undated-round axis. Repair shared R/browser
  theme defaults so explicit axis colors survive rendering and theme changes.
- Chart contracts (16), existing plots (3), offline rival summary (12), browser
  geometry/color/theme/source/zoom checks at 320/390/1440px across four history
  modes and both themes, deployment contract (3), and required offline lifecycle
  pass. Performance and limits are recorded in `data_review_results.md`.
  No data/dependency/schema changes; hosted rollout remains unverified.


### Shared roster observation note — implemented and verified locally (2026-11-15)

- Show roster/transaction source timestamps once in the global top sync note on
  My Team, Market and All Players. Keep incoming/leaving source and timing
  errors in their existing panels, including individual observation details.
- Reuse scoped persisted worker snapshots through shared asynchronous adapters;
  no clause-summary work, acquisition enqueue, database write, new timer,
  dependency or schema change. Clock updates preserve mounted panels.
- Focused observation/isolation/redraw tests, synthetic phone/desktop browser
  checks, deployment exclusions and the required offline lifecycle pass.
  Performance findings and hosted verification limits are recorded in
  `data_review_results.md`; branch delivery is separate from deployment.


### Admin loading and boxed settings — implemented and verified locally (2026-11-15)

- Remove the timezone-directory promise returned to Shiny's activation observer,
  allowing Admin output and navigation to flush while the existing asynchronous
  request remains pending. Preserve authorization, loading/failure states,
  generation guards and database-backed timezone preferences.
- Box all Admin sections and league-setting groups; align values in consistent
  grid columns with mobile wrapping and keyboard-accessible explanations.
- Existing Admin/settings/timezone regressions, eight synthetic browser
  width/theme configurations and the required offline lifecycle pass. Performance
  measurements and verification limits are in `data_review_results.md`. No new
  capability, dependency, schema or environment setting; production rollout
  and authenticated hosted latency remain unverified.


### Stable balances and player tables through unchanged refresh — 2026-11-15

Implemented and verified locally: separate observed balance values/styling from
freshness/error details; suppress duplicate header renders from unchanged job
metadata. Publish player widget rows, IDs, styles and context together, comparing
integer/double source encodings as equal display values. Actual changed amounts,
player values, reservations, errors and context changes remain observable; manual
preflights, original timestamps, expiry and durable snapshot reuse are intact.

Focused reproductions, existing finance/history/filter/stability suites, synthetic
phone/desktop browser checks, deployment exclusions and the required offline
lifecycle pass. Measurements and limits are in `data_review_results.md`. No new
capability, dependency, schema, acquisition cadence or transaction behavior.
Production deployment and authenticated hosted acceptance remain separate.


### Admin configuration freshness — implemented and verified locally (2026-11-15)

- Reproduce premature stale display when the 20-second memory TTL expires
  before an explicit durable source deadline. Respect that original deadline
  for worker replay; retain strict expiry, failures and interactive TTLs.
- Pass the shared configuration observation time/status to Admin, distinguish
  normal pending work from failure, and add an authorized scoped settings
  reload. Preserve independent background collection and database reuse.
- Clarify that only the league's admin, potentially different from LigaRadar's
  admin, can change settings in the official Futmondo app.
- Focused state/recovery/source-expiry/worker/coach checks, responsive browser
  checks and the offline lifecycle pass. Production metadata confirms actual
  successful source retrieval as well as real overdue periods; this change
  does not claim to eliminate collector latency. See `data_review_results.md`.
  No new capability, dependency, schema or environment setting. Deployment and
  authenticated hosted UI verification remain separate.


### Day/month-only player chart dates — implemented locally (2026-11-15)

- Omit years from the compact chart axis, using DD/MM. Preserve full dates and
  years in hover details, three sparse ticks and series-colored axes.
- Focused chart/browser/deployment checks and performance review are recorded
  in `data_review_results.md`. No data/dependency/schema change or deployment.


### Personal timezone ownership and Spain default — implemented locally (2026-11-15)

- Each user chooses their own display timezone in Welcome; unset preferences
  use Europe/Madrid. Remove automatic browser selection and the Admin user
  timezone directory/editor, including its activation query.
- Restrict preference reads/writes to the authenticated account, including
  LigaRadar administrators. Reuse explicit source=user database choices; legacy
  automatic/admin rows remain stored but are not personal choices. A default
  creates no row; explicit saves require acknowledgement and survive sessions.
- Preserve real failure/retry states, duplicate protection and late-reply
  isolation. Remove the browser-report wait/fallback timer and keep saves
  nonblocking. No schema, dependency or environment change is required.
- Focused ownership/default/persistence/DST checks, personal phone/desktop and
  eight Admin browser configurations, login access/coach regressions and the
  offline lifecycle pass. Measurements and limits are in `data_review_results.md`.
  This corrects existing preference ownership and default behavior; no new
  capability or login-tier expansion. Hosted rollout remains unverified.


### Detected personal timezone default — implemented locally (2026-11-15)

- Clarify the owner's final default: use the browser's detected IANA timezone
  until the user saves an explicit personal choice. Use Europe/Madrid only
  when detection is missing or invalid. Saved personal choices always win.
- Accept detection arriving before or after the existing preference lookup,
  with no extra database request or automatic preference write. Keep self-only
  authorization, removed Admin directory, durable saves and failure readback.
- Detection/fallback/delayed-read precedence regressions and phone/desktop
  browser checks pass. Performance and lifecycle results are recorded in
  `data_review_results.md`. No schema, dependency or environment change; this
  corrects the previous Spain-only default without expanding product scope.


### Visible offer submission errors — implemented and verified locally (2026-11-15)

- Trace hidden market/direct-owner offer errors to the shared client disclosure
  script. Preserve `.fm-offer-error` as immediately visible notification text;
  clear the compact layout when a notification ID is reused. Existing wording,
  explicit dismissal, preflights and uncertain-response reconciliation remain.
- Synthetic Chromium passes all six phone/desktop/theme layouts, including
  roster-limit rejection, long owner rejection, reused IDs and persistence past
  five seconds. Existing message/deployment checks and the required offline
  lifecycle pass. Performance measurements and limits are in `data_review_results.md`.
- This corrects existing presentation without a new capability, login-tier entry,
  dependency, schema or acquisition/persistence change. Hosted rollout and real
  authenticated offer rejection are not verified; no live offer is submitted.


### Welcome loading and empty Admin settings — implemented locally (2026-11-15)

- Reproduce the permanent Welcome loading banner with successful primary
  resources, and an empty Admin settings section during delayed Background
  sync renewal. The latter also blocked heartbeat responses for 3,879ms.
- Use actual shared primary readiness/status on Welcome and Today, preserving
  real pending/partial/failure states and scoped retry. Make the worker's
  renewal/settings helper yield without returning its promise to an observer;
  require the existing acknowledgements and retain policy-generation guards.
- Full-root phone/desktop held-renewal browser checks, ready/delayed/failed/
  retried Welcome tests, disable-during-renewal isolation and existing Admin/
  access/worker regressions pass. Required lifecycle/deployment results and
  performance limits are recorded in `data_review_results.md`. No schema,
  dependency, cache, schedule or feature-inventory expansion; hosted rollout
  and authenticated acceptance remain separate.


### Market-offer percentage shortcuts — implemented locally (2026-11-15)

- Add +0.5%, +1%, +2%, +4%, +5% and +10% to Place Market Offer, matching
  the existing sale-listing presets. Set the offer from the verified minimum,
  round up to euros, retain editable amounts and explicit submission.
- Keep availability/context/funds/duplicate guards, scoped resource reuse and
  persistence behavior. Button clicks perform no source request or write.
- Focused known-answer/preflight checks, responsive browser verification and
  the offline lifecycle pass; results and performance review are recorded in
  `data_review_results.md`. No dependency, schema or environment change.
  Production rollout and authenticated hosted acceptance remain unverified.

### Consolidated page information panels — implemented locally (2026-11-15)

- Replace scattered passive icons with one native panel beside each page title,
  plus one per dialog that contains passive information. Combine global status,
  source clocks, coach help, calculation explanations and page diagnostics.
- Preserve original Shiny bindings, independent clock updates, explicit Retry
  handlers and truthful pending/error states. Any failed source makes the icon
  red; healthy source messages remain normal. Account/league presentation
  revisions prevent obsolete entries and republish identical current metadata.
- Keep action validation, confirmations, transaction failures/uncertain outcomes
  and official inbox records immediately visible. No data acquisition, durable
  cache, accounting, worker schedule or transaction policy is changed.
- Local exit checks and performance evidence are recorded in
  `data_review_results.md`; contract: `ui_information_disclosures.md`.
  Production deployment and authenticated hosted acceptance are not claimed.

### Faster player-card availability across selections — implemented locally (2026-11-15)

- Share pending and fresh team verification across cards and modules in one
  interactive session; keep target summaries and confirmation context separate.
  Missing/expired worker summaries and owned-listing gates use a live fallback.
- Reuse valid worker/native observations and durable private availability
  snapshots before acquisition. Persist original source clocks, completeness,
  deadlines and independent invalidation markers; failed writes remain retryable.
- Offer dialogs join card verification. History refresh and metadata-only redraws
  do not restart team acquisition; expiry and explicit refresh still revalidate.
  Keep source request/concurrency limits, bounded queues and final preflights.
- Local exit checks, timings and limits are recorded in `data_review_results.md`;
  implementation contract: `player_availability.md`. Production deployment,
  real-account timing and authenticated hosted acceptance are not claimed.


## Full player valuation history and card refresh — 2026-11-15 Pacific

- [x] Trace the seven-day chart to its summary/database-only assembly, disconnected full-profile curve and omitted full-profile refresh; inspect Dani Lorenzo's saved metadata without transactions.
- [x] Connect source-dated full-profile prices, verify player/competition/season and social/classic/divider mapping against the actual summary, and retain truthful ambiguity/partial diagnostics.
- [x] Persist bounded factual curves with original source clocks through the existing acknowledged database queue; restore them before live profile completion and retain older saved prices after a shorter response.
- [x] Scope price reads to resolved history context, refresh inner/outer profile resources, and reject obsolete opening responses without purchase-availability dependencies.
- [x] Focused known-answer, official-capture, asynchronous persistence/replay, scope, refresh, loading, mobile/desktop chart and offline lifecycle checks; performance review in `data_review_results.md`.
- [x] With the owner's explicit approval, decode Dani Lorenzo's saved profile/summary and verify all 133 daily prices (July 6–November 15), all seven overlap prices, source context and the actual Plotly output. No source requests or database writes.
- [ ] Hosted visual acceptance of Dani Lorenzo after deployment. The earlier payload-export blocker is resolved; unscoped legacy current-price records remain separate without an invented historical season.

Contracts: [player card](selected_player_module.md). No schema, dependency,
environment setting, source-collection cadence or transaction change.


### Session-stable player availability and table reuse — implemented locally (2026-11-15)

- Honor the owner's final selection contract: recent table ownership/market facts
  admit card controls without repeated checks; successful scoped team/target
  observations remain usable for display throughout the session. Preserve the
  older market clock on catalog joins and keep unknown/failed facts distinct.
- Keep editor-entry and final purchase preflights at actual time, original source
  deadlines, durable successful snapshot reuse/acknowledgements, context/action
  invalidation and explicit Refresh. No timer or automatic transaction is added.
- Settle cold history before short-lived financial reads, and repair only an
  initial acquisition that never produced usable facts. Change the points source
  to Futmondo and remove its two redundant information headings.
- Focused session/expiry/freshness/persistence/manual-safety, phone/desktop browser
  and required offline lifecycle checks and performance findings are recorded in
  `data_review_results.md`. No new capability, schema, dependency or environment
  setting. Hosted deployment and authenticated latency acceptance remain separate.


### Mobile sky composition and goal-facing figures — implemented locally, 2026-11-15

- [x] Fullscreen portrait launch uses the upper half of the visible viewport, safe-area padding and a fuller cloud spanning approximately 90% of the scene width. Desktop/landscape and compact status dimensions are retained.
- [x] All loader sizes orient the green/gold futbolín figures toward opposing goals with shaded depth and forward feet, then dissolve them from head to foot into upward-curving particles; the stable takeoff camera, fading field and sky formation preserve the 15-second radar loop and readiness-driven dismissal.
- [x] Uniform responsive canvas sizing, short-portrait pitch/radar fitting and immediate reduced-motion fallback pass focused browser coverage. Existing 30 FPS, bounded particle count, 1.5 DPR and visibility cleanup remain in place.
- [x] Local visual/performance checks, actual-app offline loading checks, 13-check/eight-tab lifecycle and three deployment checks pass. See `docs/progressive_loading.md` and `docs/data_review_results.md`. Production rollout and physical-device acceptance remain separate.

This is a presentation refinement of the existing loader, with no new analytical capability or login feature-tier addition.


### Player-only availability after the remaining 32-second report — 2026-11-15 Pacific

- [x] Reproduce rejection of a two-minute catalog by the blanket 60-second card
  cutoff; preserve separate catalog/market source deadlines through selection.
- [x] Remove financial/roster/transfer acquisition from player selection; retrieve
  only stale target facts and update actual ownership/listing from evidenced
  summary fields. Retain scoped session display reuse and durable factual sources.
- [x] Admit financial checks only on explicit editor demand; attach fresh dormant
  entries without duplicate reads and require target plus funds before Submit.
  Keep original deadlines and independent final purchase checks.
- [x] Verify actual table/modal wiring, held-history responsiveness, official
  captured mappings, persistence/context isolation and the offline lifecycle.
  Record final checks and performance in `data_review_results.md`.
- [x] Add code-only Docker build fingerprints for reliable deployed-source checks.
- [x] Confirm production serves `target-only-selection` and all five code hashes
  match implementation commit `c63b9bb` through `/player-card-runtime.json`.
- [ ] Confirm Dani Lorenzo's authenticated hosted selection timing. No live
  account/transaction is used in automated tests.

No schema, dependency, environment variable, background schedule or new product
capability is introduced. These implementation checks supersede the earlier
expiry-driven card behavior; deployment and private-account acceptance are separate.


### Dani Lorenzo owner-shape correction and vertical month labels — 2026-11-15 Pacific

- [x] Inspect Dani's actual saved successful summary; reproduce NULL projection
  caused by omitted `championship.owner` despite explicit `data.computer=TRUE`.
- [x] Recognize that explicit System/free-agent shape without promoting missing,
  false, unknown or mismatching-player evidence. Preserve exact market asking
  prices, source clocks, durable reuse and independent financial preflights.
- [x] Rotate date labels 90 degrees, format day + abbreviated month (`01 Nov`),
  and separate labels from Date with sufficient title spacing/bottom margin.
- [x] Validate actual-source replay, minimized field-contract negatives,
  table-to-card mobile/desktop readiness, chart geometry/themes/source retention,
  persistence and the required offline lifecycle. Results: `data_review_results.md`.
- [x] Verify production serves all five source fingerprints from `ed74995`,
  including the corrected parser and vertical abbreviated-month date labels.
- [ ] Observe the user's authenticated browser interaction; actual-source and
  synthetic UI replays above do not claim access to that private session.

No new capability, login-tier entry, dependency, environment variable, schema,
background job or transaction is introduced.


### Lineup / My Team departure reader handoff — 2026-11-16

- [x] Reproduce My Team's confirmed zero followed by Lineup's exact roster/history refreshing warning using the real root declarations and worker adapters.
- [x] Give the source-time note and transfer reconciler one explicit root-owned prerequisite reader pair, with combined page activity and global/clause refresh ownership.
- [x] Verify all entry orders, repeated navigation, missing/partial recovery, account/league isolation, successful saved-observation reuse, unchanged timestamps, draft retention and existing departure/save gates.
- [x] Complete focused regressions, 390/1440px browser checks, performance review and the required offline lifecycle. See `data_review_results.md`.
- [x] Verify push-triggered deployment serves both corrected source fingerprints from `50302b9` through `/lineup-departure-runtime.json`.
- [ ] Observe the user's authenticated browser interaction; source rollout and synthetic replays do not claim access to that private session.

This root-cause fix is implemented locally and its production source rollout is verified within the existing factual data scope. No new capability/login-tier entry, database migration, dependency, environment setting, acquisition worker or transaction is introduced.


## Multiple position filters — implemented and verified locally 2026-11-16

- Shared player tables support multiple primary/secondary positions, default All,
  automatic All/concrete mutual exclusion and reset-to-All when cleared.
- Position filtering waits for a 300 ms pause and reuses existing enriched data.
- Exit checks passed: focused R regressions, both layouts at 320/390/1440 px in
  both themes, and the required offline Shiny lifecycle harness. Official-source
  comparison and the existing Essentials login description are updated.
- No migration or new acquisition/persistence path. Production deployment and
  authenticated acceptance are separate from these completed local checks.

- 2026-11-16: Local player-card chart stability and line styling implemented. Same-context record updates retain the mounted chart; changed chart inputs and context changes still propagate. Offline checks are recorded in `docs/data_review_results.md`; mobile background/foreground behavior remains to be checked in a deployed browser.


## Filter label icons — implemented and verified locally 2026-11-16

- Min Trend shows up/down arrows; the other shared player filters have matching
  decorative icons while retaining their visible and accessible labels.
- Both layouts pass existing mobile/desktop browser checks and the offline Shiny
  lifecycle harness. The mobile screenshot and accessible trend label/focus were
  inspected. This is presentation-only, with no new feature, data path,
  dependency, schema change or migration; production acceptance is separate.


### Scheduled-clause production database installation — 2026-11-16

Completed the database exit criterion: applied the reviewed clause scheduling migration to production as `20261116161538_scheduled_clause_purchases` and verified all four tables, 23 server-only invoker functions, 11 indexes and the transfer trigger. A rolled-back service-role smoke check passed without a real account or purchase. Application flag/redeployment, captured native closed-clause rejection, diagnostic removal and controlled hosted execution/restart/capacity acceptance remain separate open criteria. See `docs/scheduled_clauses.md` and `docs/data_review_results.md`.


## Database-first login and automatic sync — 2026-11-16

Approved behavior: login connects factual sync automatically; collection continues after logout at normal cadence 24/7. Browsing uses stored observations, including Refresh and player cards; updates preserve mounted views. Explicit actions retain live safety checks. Disconnect revokes factual access and signs out. No additional worker processes or concurrency are introduced.

Implemented locally: two-read primary bootstrap with shared league preference, immediate batched reads for new interests, enrollment independent of rendering, idempotent token rotation preserving jobs/checkpoints, revocation races, bounded worker RPC/chunk batching and fair queue claims. The shared R accounting engine and completeness rules remain authoritative. Contracts: [database-first sync](database_first_sync.md).

Local exit checks cover held connection/DB responses, zero browsing source acquisition, mobile/desktop rendering, unchanged-refresh preservation, known finance fixtures, manual/coach/scheduled-action safeguards, isolated SQL permissions and the required offline lifecycle harness. Detailed executed results and limitations are in `data_review_results.md`. Production migration and deployment are recorded separately below; hosted two-second primary render/p95 heartbeat and multi-account collector capacity require production acceptance and are not certified by local timings.

Production database exit criterion completed: migration `20261116213815_database_first_sync` applied and nine server-only invoker functions verified; read-only bootstrap measured 11.057 ms DB execution. Application/worker deployment and authenticated end-to-end acceptance remain separate from database installation. Existing native source rejections are not marked repaired by this infrastructure milestone.


## Classification saved bonus reads — implemented locally 2026-11-16

- [x] Replace the deployed classification dependency on a persisted finance
  loading preview with one asynchronous compact database projection of the same
  ledger's round bonus totals.
- [x] Preserve numeric zero/unknown values, pending-round coverage, source clocks,
  context isolation and durable reuse; range changes perform no I/O.
- [x] Correct historical finance ranking acquisition to send the opaque round ID
  under `roundNumber`; regression verifies persistence and later reuse.
- [x] Validate delayed reads, DB-only Refresh, restart reuse, late-account response
  rejection, inactive-page bounds and the offline Shiny lifecycle. The existing
  status tick permits one DB read per minute, with no added timer or worker.
- [ ] Verify deployment and worker backfill of the actual missing historical
  position/Best XI/MVP evidence. Stored production coverage is still incomplete;
  the underlying historical totals are not marked fully repaired.

See `docs/classification_module.md` and the dated review entry. No schema,
dependency, login inventory or product-scope expansion is required.


### Random club loading colors and shorter shoes — implemented locally, 2026-11-17

- [x] Choose a contrasting pair from ten classic club palettes once per page load, including Real Madrid white and Barcelona blue/garnet. Launch/compact instances retain the pair through loops, themes and remounts.
- [x] Apply base/stripe colors to goal-facing figures, the upward flock and radar dots; contrast edges preserve white, pale and black-accent visibility in both themes.
- [x] Replace projecting feet with 3-unit-high, 6.4-wide shoes spanning -1.6 to +3.2, with matching dissolve origins and smaller shadows.
- [x] Focused browser geometry, color, random-identity, mobile and performance checks pass, including a fully outlined pair at 4× CPU throttling; required offline lifecycle passes 13 checks plus eight tabs and deployment passes three checks. See `docs/progressive_loading.md` and `docs/data_review_results.md` for contracts, measurements and local-validation limits.

This remains a decorative presentation refinement and adds no data/analysis capability or login feature-tier entry. Hosted rollout and physical-device appearance remain separate acceptance steps.


### Startup database admission check — implemented locally 2026-11-17

- [x] Check the existing database access-policy row before enabling any password or remembered login, including administrators. Validate the response; missing configuration/row, unauthorized, malformed and failed reads remain blocking errors.
- [x] Show a visible mobile-safe error and explicit Retry connection. Combine client readiness with pending authentication and enforce readiness on the server; defer the protected saved-cookie controller until success.
- [x] Keep the check asynchronous and bounded to ten seconds including queue wait, with scoped cancellation, one outstanding attempt, no polling or writes, and no process-wide healthy cache.
- [x] Verify isolated probe/login regressions, required offline lifecycle and real HTTPS browser failure/retry/restoration. See [results and limits](data_review_results.md#startup-database-admission-check--2026-11-17).

Runtime implementation and local exit criteria are complete. The workspace has no configured database connection for a live probe, so hosted connectivity/deployment acceptance is not claimed. Existing application_access schema/seed and server credentials remain prerequisites; no migration or dependency was added.

## Configurable worker cadence — 2026-11-18

Local implementation and isolated checks are recorded in [worker cadence](worker_cadence.md). Production job inventory timed out; deployment verification remains pending. This does not mark the Round awards defect fixed.

## Worker storage cleanup — 2026-11-18

See [worker storage cleanup](worker_storage_cleanup.md): explicit production compaction reclaimed about 1.19 GB; bounded cleanup and cadence migrations were acknowledged. Synthetic checks and offline lifecycle passed. Worker deployment verification remains separate; total database size still exceeds the free allowance.

## History/index storage verification — 2026-11-18

[Storage review](worker_storage_cleanup.md#historyindex-storage-review--2026-11-18) records nine concurrent index rebuilds with all history retained, database reduction to 1.203 GB, valid indexes and verified automatic cleanup progress. The 500 MB target is not met; historical normalization remains unimplemented. No runtime source changes in this task.

## Lossless membership normalization — 2026-11-18

[Membership storage](membership_storage.md) documents normalized facts plus exact observation timestamps, compatibility interfaces, full transactional equality verification and production migration. Membership storage fell from 146.4 MB to 41.1 MB without historical row loss; database is about 1.10 GB. SQL/R fixtures, 40 worker tests, 14 context groups and offline Shiny lifecycle passed. Other history normalization remains outside this implemented step.


### History confirmation periods — 2026-11-18 (local implementation; production blocked)

Owner approved retaining first/last confirmation per unchanged period and dropping
intermediate confirmation times. Player valuation, match observations and finance
evidence now have a prepared normalized-state/endpoint migration and shared
direct/deferred R write routing. All factual changes, A/B/A returns, context and
actual endpoint timestamps survive. Synthetic migration and runtime checks pass.
Production attempts rolled back or failed to initialize due to SQL connection
timeouts; all three original relations remain. Database is 1,101,221,011 bytes;
below 500 MB is not achieved. Apply/verify the three bounded domain transactions
before deploying adapters, then measure storage and current automatic cleanup.
See docs/normalized_fact_histories.md. No feature or acquisition scope expansion.


### Resumable history normalization — 2026-11-18 (production data migration complete)

Supersedes the earlier blocked atomic rollout. All three histories now use compact
state/endpoint storage in production: 444,610 price, 196,129 match and 188,505
finance source rows were verified; 77,298 / 49,042 / 35,875 endpoints retained.
Every factual change and first/last confirmation survives under the approved rule.
Batches checkpoint in the database; source triggers invalidate copies changed
during migration; cutover refuses pending/unverified identities. Large finance
payloads use one cached hash per retained row plus full-value equality.

Nine concurrent index rebuilds preserved all rows and definitions. Total size is
495,479,955 bytes, meeting the below-500,000,000-byte target with limited headroom.
Normal source acquisition, manual-action safeguards and UI scope are unchanged.
Production migration and isolated checks are complete; deployment and fresh
automatic cleanup verification follow this commit. See docs/history_batch_migration.md.


History rollout delivery: `f21f9fe` and held adapter commits were pushed to
`origin/2.0`. Owner confirms production remains intentionally stopped. Database
cutovers and the below-500-million-byte target are complete; container-version,
fresh worker-write and automatic-cleanup acceptance checks await owner restart.
No restart or manual cleanup was performed.


### Whole-cluster storage target — 2026-11-18 (verified complete)

Corrects the earlier quota claim, which measured only the application database.
Supabase's size total includes template0 and template1: the actual pre-maintenance
cluster size was 510,562,481 bytes. With production confirmed stopped, sequential
physical compaction of worker chunks, jobs, checkpoints and snapshots reduced
the full cluster to 347,508,913 bytes, leaving 152,491,087 bytes of headroom below
500,000,000. Full-row fingerprints and counts match for all four tables; no
history, values, column types or retention changed. Indexes remain valid. See
docs/database_storage_headroom.md. Runtime/automatic-cleanup acceptance remains
pending owner restart; no restart or source acquisition was performed.


## Column-type audit — 2026-11-18

Completed read-only live schema/value review; see [column-type audit](database_column_types.md). Whole cluster measured 347,549,873 bytes. Binary chunks offer approximately 8.55 MB of content savings, binary signatures 1.18 MB; no schema migration was performed. Preserve decimal averages, opaque IDs and existing time/amount precision. Documentation-only change has no runtime performance impact; app tests not required. Automatic cleanup verification still awaits the owner restarting production.


## Worker error and interval diagnostics — 2026-11-18

Implemented bounded safe startup/leadership, database status/SQLSTATE/transport and Futmondo rejection diagnostics. See [investigation](worker_error_diagnostics.md). Historical log window had zero quota HTTP 402s, five 500s; sampled PostgreSQL failures were query cancellations during earlier migration activity. Current policy remains 1800 seconds with no active leader; authenticated source reproduction and 45-minute production acknowledgement remain unverified. No extra API/database requests, retries, persistence, timers or UI work; diagnostic map bounded to 128 entries and repeated database errors throttled to 60 seconds. Eight new diagnostics tests, 40 existing worker tests, the updated native-rejection test and offline lifecycle (13 checks/eight tabs) pass. No schema or historical data changes; underlying source failures are not declared fixed.


## Endpoint traffic and bandwidth reductions — 2026-11-18 (Pacific)

Measured the 10,242-request window by endpoint; missing Content-Length prevents a complete historical byte ranking. Fixed live safeupdate rejection of interval changes: production now acknowledges 2700 seconds and cleanup resumes. Applied guarded checkpoint-ack and conditional-read RPCs; Python reuses only DB-confirmed unchanged chunks in an account-scoped bounded cache, and idle purchase UI polling falls from 12/minute to 1/minute. Added bounded aggregate body-byte telemetry without requests. See [egress review](worker_egress_review.md) for counts, contracts, measured savings, performance and quota limits. Six Python egress checks, SQL egress/cadence checks, eight diagnostic checks, 40 factual-worker and 13 clause-worker checks, R idle/action and scheduled-clause checks, and offline lifecycle (13 checks/eight tabs) pass. Legacy worker_schema suite has an identical baseline one-job assertion failure; no claim it passed. Monthly quota compliance and comparable post-deployment steady-state traffic remain unverified.


## Correlated Futmondo rejections — 2026-11-18 (Pacific)

Expanded source rejection diagnostics from two named codes to bounded machine codes, with keyed account/league/team/request/job/run references, per-process failure counts and gaps, and team context/argument comparisons. See [contract and limits](futmondo_rejection_diagnostics.md). Ten diagnostics checks, 40 worker tests and offline Shiny lifecycle (13 checks/eight tabs) pass. Performance review: failure-only bounded HMAC/counter work, maximum 512 entries, no additional requests/retries/timers or UI changes; no private payloads/IDs/credentials logged. Standalone team jobs and the combined finance handler are both possible callers; actual rejection cause and any acquisition fix await fresh production code/correlation evidence. No unsupported empty-success fallback or retry suppression was introduced.


## Financial evidence payload reuse — 2026-11-18 (Pacific)

Implemented current metadata reads plus account/state-scoped immutable payload reuse in Python; see [contract and measurements](finance_evidence_egress.md). Existing R helper cache was process-local and full financial-evidence reads bypassed the earlier snapshot cache. Live 581-row sample: 7,369,223 bytes full JSON versus 187,434 metadata bytes; metadata query 97.284 ms with no disk reads. New service-only view applied as 20261119004554, privileges verified; no evidence/timestamps/history changed. Six evidence Python tests and SQL reconstruction/private-access fixture pass, along with six egress tests, ten diagnostic checks, 40 worker and 13 clause-worker checks, and offline lifecycle (13 checks/eight tabs). Performance: one metadata GET for warm pages, bounded 128-ID fetches for missing payloads, 16 MiB/4,096-entry cache; no new source requests/timers/UI changes. Cold reads can use more DB requests; warm reads avoid large unchanged payload transfers. Monthly quota compliance and steady-state production bytes remain to be measured after deployment.


## Lineup bench constraint, picker priority and player status — 2026-11-18

Status: **implemented and verified locally; hosted acceptance pending**.

- [x] Add an unchecked-by-default bench coverage option with a tooltip, exact feasible-XI optimization, truthful infeasibility and unchanged manual-save safeguards.
- [x] Order picker candidates by current bench, unused squad and starters, retaining average order within each group and reacting to unsaved edits.
- [x] Show observed injury/doubt/suspension icons beside pitch/bench portraits and picker names, reusing persisted roster statuses.
- [x] Recheck the already implemented home/away match crests, source contract and durable fixture reuse without adding browsing acquisition.
- [x] Update the official-feature comparison and existing Advanced lineup login entry.
- [x] Verify status icons, checkbox, picker ordering and existing match crests at 320/390/1440px; record focused offline tests, full lifecycle and performance limits.
- [ ] Hosted visual acceptance after deployment and normal factual sync.

Contract: [lineup module](lineup_module.md). Verification: [data review](data_review_results.md).
No schema migration, dependency, environment variable, automated transaction or new worker job.


## Admin worker activity by account and route — 2026-11-18 (Pacific)

Status: **implemented and verified locally; additive production migration applied**.

- [x] Restrict monitoring independently to the authenticated LigaRadar administrator.
- [x] Separate shared live-worker totals from latest request counts by route, with
  My account / Other accounts columns; positive fresh counts green, zero/stale neutral.
- [x] Piggyback safe activity metadata on existing guards and retain only the latest
  bounded sample in the database; no new worker/source request or acquisition timer.
- [x] Exclude old heartbeat records, expired leases and stale/previous-owner activity;
  label unknown/unavailable reports truthfully.
- [x] Verify account isolation, cancellation, late callbacks, responsive mobile/desktop
  layouts, SQL permissions and performance, and the shared offline lifecycle.
- [x] Apply and verify production migration `20261119030721_admin_worker_monitor`;
  repository source is `20261119025754_admin_worker_monitor.sql`.
- [ ] Hosted visual acceptance and fresh telemetry from the updated worker image.

See [monitor contracts](admin_worker_monitor.md) and [executed checks](data_review_results.md).
Public login feature tiers are unchanged: this is admin-only operational infrastructure.


## Opposing match-crest placement — 2026-11-18

- [x] Put the home crest at the outside left and the away crest at the outside right of each lineup match card, with names toward the center.
- [x] Verify existing browser flows at 320/390/1440px, inspect the narrow-screen screenshot and record the performance assessment.
- [ ] Hosted visual acceptance after deployment.

Presentation-only refinement of the existing fixture feature; no new capability,
login inventory, data contract, source acquisition or persistence change.


## Doubtful-only lineup option — 2026-11-18

- [x] Replace the injury override with an unchecked-by-default Include doubtful players option and explanatory tooltip.
- [x] Always exclude injured, suspended, unavailable and explicitly excluded/departing players from optimized XI and bench, regardless of the option.
- [x] Share status eligibility with complete-score checks; preserve pending cancellation, explicit optimization and existing save safeguards.
- [x] Verify runtime/independent oracle/module regressions, mobile/desktop browser behavior, request reuse and performance.
- [ ] Hosted acceptance after deployment.

Contract: [lineup module](lineup_module.md). Local checks and limits:
[data review](data_review_results.md). No new capability, schema or dependency.


## Loading animation pacing — 2026-11-18

The 19.7-second loading loop gives the table-football players a slower rise and
about 1.5 seconds fully raised before they dissolve. The formed flock stays in
motion for 4.3 seconds before gathering into the radar. See
[loading animation timing](progressive_loading.md) and
[verification](data_review_results.md). This refines presentation of the existing
loader and adds no feature to the login inventory.

### Lineup fixture crest recovery — 2026-11-18

Implemented and locally verified: join missing match logos to the existing
durable club catalogue by exact source club ID. Preserve direct logo preference,
context isolation, independent source clocks, stale visibility and the lineup
draft during delayed catalogue loading. The initial missing section appeared
after the user's reload; the evidenced remaining defect was empty fixture logo
fields despite complete persisted club crests. No source collection, background
job or storage schema is added. Synthetic adapter/codec restart checks,
320/390/1440px browser checks and the offline lifecycle cover local exit criteria;
see `data_review_results.md`. Deployment fingerprint and authenticated hosted
acceptance are separate checks.

Crest recovery delivery: `44ef1cb` is pushed and both public Lineup runtime
fingerprints matched at 2026-11-19 04:34:46 UTC. Automatic source rollout is
verified; authenticated hosted acceptance remains distinct from the synthetic
browser and saved-data replay checks. Documentation-only delivery tracking
has no runtime/performance effect.

## Player-card match history — 2026-11-19

- Reconcile inconsistent player fixture league metadata using exact fixture IDs
  from the existing scoped worker calendar. Preserve original observations,
  fantasy scores and unresolved associations.
- Use fully dated completed rounds for chart dates when player fixture dates
  are missing and consolidate history gaps in the card information panel.
- See [player-card contract](selected_player_module.md#player-fixture-and-chart-dates--2026-11-19)
  and [verification](data_review_results.md#player-card-match-history--2026-11-19).
  Authenticated hosted verification remains pending.


## League refresh after manual transactions — 2026-11-22

- [x] Queue scoped factual acquisition from floating Refresh and successful manual buys/sales.
- [x] Preserve worker checkpoint and lease rules, publish observed results, and update the balance and player list from stored versions.
- [x] Apply the production migration, recorded as `20261123045201_worker_league_refresh`, and verify the service-only REST RPC.
- [ ] Verify authenticated hosted refresh timing and source publication.
- [x] Remove the League refresh entry from the Welcome page's Essentials list.

Contract and rollout are in [database-first sync](database_first_sync.md#explicit-league-refresh). Tests and performance limits are in [data review results](data_review_results.md).


## Completed market bid slot reconciliation — 2026-11-22 Pacific

- [x] Match completed market purchases during live readback and from saved pressroom and balance versions.
- [x] Apply and verify the service-only database migration, `20261123050735_reconcile_completed_market_bids`.
- [x] Verify the hosted release marker and both changed source hashes. Reconcile the affected reservation from saved Futmondo observations and verify its durable release.

See [completed market bids](scheduled_clauses.md#completed-market-bids) and [verification](data_review_results.md).


### Maximum clause input (2026-11-22, implemented locally)

Fixed decimal-comma entry in the existing All Players maximum clause filter. The table applies the inclusive euro limit to its existing stored clause prices. See [filter contract](players_table_module.md#maximum-clause-input--2026-11-22) and [verification](data_review_results.md#maximum-clause-input--2026-11-22).

### Disconnect dialog (2026-11-22, implemented locally)

Added a branded connection-loss dialog with a radar sweep over a fixed pitch and a browser reload button. The button changes to amber during the brief wait before navigation. See [reconnection behavior](docker_deployment.md#mobile-reconnection-retain-the-live-session-for-30-minutes) and [verification](data_review_results.md#disconnect-dialog--2026-11-22).

### Faster manual offers and clause confirmation — implemented locally, 2026-11-22 Pacific

Player-card market and direct-owner offers use the selected row and saved league rules to render immediately and send a single native write on confirmation. Existing database reservations are protected with a scoped dispatch RPC. Native rejections and uncertain results request factual refresh for the captured context. Clause price confirmation uses the card data and retains its submit-time preflight. Local completion criteria include held-response browser checks and isolated database dispatch validation. Hosted schema, latency and account outcome verification are rollout work. See [player-card timing](selected_player_module.md#manual-offer-and-purchase-timing--2026-11-22-pacific).

## Active manual offer reconciliation — 2026-11-22 Pacific

- [x] Trace the accepted bid to exact-scope saved own-offer and balance evidence.
- [x] Reconcile active offers from existing durable observations and make the balance-summary statuses and occupied squad slots explicit.
- [x] Verify the local observer, database grants and reconciliation, offline lifecycle and responsive summary. Apply the production migration and verify the scoped reservation repair.

### Scheduled lineups for confirmed arrivals — implemented locally 2026-11-23

The requested scope authorizes one user-approved immediate lineup and one approved lineup per verified pre-kickoff clause arrival. The elected worker uses separate encrypted access tied to that plan, stores progress durably, and verifies each guarded batch with readback. A confirmed manual save cancels pending stages. The production scheduling and replacement migrations are installed. Worker claim calls are visible in production. Live submission verification remains pending. [Lineup contract](lineup_module.md#staged-lineups-for-incoming-signings--2026-11-23).

### LigaRadar browser favicon — implemented locally 2026-11-23

- [x] Add a static field-and-radar SVG favicon and multi-size ICO fallback in the shared document head.
- [x] Verify local asset delivery, rendered head and offline Shiny lifecycle.

See [branding contract](progressive_loading.md#browser-favicon--2026-11-23) and
[data review](data_review_results.md#browser-favicon--2026-11-23). Production
deployment and hosted browser-tab appearance remain unverified.


### Round-based league plots — implemented locally 2026-11-23

- [x] Replace timestamp-based standings snapshots with one cumulative result per
  published round/subround from existing saved team histories and catalog IDs.
- [x] Keep missing scores unknown, preserve negative values, and share cumulative
  projections with rank progression; remove the single-round inspector.
- [x] Refine valuation dates, financial controls, blue bars, ownership crests and
  counts, toolbar spacing, and explanations for all five plots.

Local regression, responsive browser and performance results are recorded in
[data review](data_review_results.md#round-based-league-plots--2026-11-23).
Hosted rollout and identification of the screenshot's specific native score
revision remain unverified. No historical source data was changed.


### Standings loading and responsiveness follow-up — implemented locally 2026-11-23

- [x] Reproduce the catalog/team sequential loading barrier through real shared
  adapters and remove it without adding source acquisition.
- [x] Keep verified curves visible during other pending/failed histories; retain
  unknown scores and require complete league coverage for ranks.
- [x] Keep status recovery independent of chart visibility and suppress unchanged
  fact redraws/range resets across worker publications.
- [x] Verify delayed/failed reads, snapshot replay, mobile/desktop input
  responsiveness, idle browser work, existing layouts and the offline lifecycle.

Hosted blank/freeze verification remains separate from the reproduced local
loading defect. See [plot loading contract](plots_module.md#independent-saved-round-loading-and-redraw-reuse--2026-11-23)
and the dated verification in `data_review_results.md`.


### Saved-response review for the blank standings plot — 2026-11-23

- [x] Privately inspect exactly one complete saved team-round response under
  explicit owner approval; verify integrity, native field mapping and all 13
  available scores through the real saved-data loading and chart path.
- [x] Record only non-sensitive findings and remove temporary private files.
- [ ] Independently reproduce or verify recovery of the reported signed-in
  hosted blank/freeze. A single successful response does not certify every
  participant's coverage or hosted browser behavior.

No additional runtime change was required by this response review. See
`docs/data_review_results.md`, “Approved saved-round response review”.


### Points-axis crowding and rendering cost — implemented locally 2026-11-23

- [x] Reproduce the empty-array tick setting that drew labels/gridlines for
  every individual score and obscured the desktop chart.
- [x] Omit the invalid points tick step and use a bounded automatic tick hint;
  retain integer rank positions and all round/subround data.
- [x] Verify real rendered labels, non-overlap, contrast and responsiveness at
  390/1440 px in both themes with league-scale totals; retain loading/reuse checks.

The correction concerns rendering rather than missing source observations.
See the dated points-axis review in `docs/data_review_results.md`.
Signed-in hosted confirmation remains separate from local browser validation.

### Purchased-clause badge — implemented locally 2026-11-23 Pacific

- [x] Confirm the reported card's past opening and separate pending delivery
  in its saved production summary.
- [x] Display the reported purchase and future delivery in the existing card
  badge, and cover past openings and unknown transfer flags offline.
- [ ] Verify the updated badge on the hosted release after deployment.

See the clause status review in `docs/data_review_results.md`.

## Round-start lineup submission · 2026-11-23

Implemented locally. New plans optimize once over the projected squad and queue one approved lineup at the latest selected arrival. Existing persisted plans continue through the same worker contract. Production deployment is pending.

The pitch now serves as the review surface for an incoming lineup. Save opens a dated scheduling confirmation when the selection includes a signing. All-owned lineups use the manual save. Implemented locally.

Save visibility follow-up (implemented locally). The Lineup page includes the Save button in its initial markup and updates it in place for both manual and scheduled submissions.

Primary-position bench coverage is implemented locally for both current and projected squads. Full-coverage optimization reserves one player of each outfield primary position. The bench picker and pitch indicators show that same role.

Implemented locally: expected XI totals and direct manual edits for current squads, unsaved optimized lineups and approved schedules. Projected edits reuse the existing durable schedule and explicit replacement protocol.

Implemented locally: a queued XI opens on the regular editable pitch. The picker and score table share the projected squad; the optimizer can still explicitly exclude signings. Restoration reuses the existing schedule read and guards local edits and league/round scope.

## Plots information messages

Implemented locally. One status output supplies messages for the selected chart. Standings and Rank progression share the missing-score warning, and Money movements displays its own transfer status. The generic phone-layout note was removed.

## Welcome page Essentials copy

Implemented locally. The Squad status description ends with the availability summary. A new Essentials entry describes the existing incoming and leaving clause panels in My Team and their timing relative to next kickoff.

## LigaRadar header navigation

Implemented locally. Activating the LigaRadar title opens the existing Welcome tab in the current session through the same Shiny tab controller used by the notification bell.

## Loading animation close-up · 2026-11-23

Implemented locally. Once both teams have risen, the camera approaches a near-side midfielder. That player dissolves into the flock before the radar phase. The same sequence serves compact and fullscreen loaders.

Implemented locally: the queue describes each full lineup submission by its scheduled time. A single submission appears once, including when several signings arrive together.

The camera now completes a wide 180-degree orbit above the two teams before a 3.35-second approach to the midfielder. Implemented locally.

The account summary displays remaining purchase capacity from the existing squad ledger and hides the empty scheduled purchase disclosure.

## League transfer activity histogram · 2026-11-23

Implemented locally in Plots. Day, week and month groupings share the existing
durable championship Pressroom read with Cash & transfers. Calendar boundaries,
amount totals and local grouping were verified against offline fixtures.
Verification against the hosted release is pending.

### Money movements saved projection · 2026-11-23

Implemented locally. The chart reuses the saved transfer history in session or
requests the persisted two-column projection. Existing audited baselines cover
older snapshots and the reported unavailable path. Offline worker and chart
checks validate the read and fallback. Hosted validation of the projected
snapshot is pending the updated worker's next normal Pressroom publication.

## Historical bonus and calendar read recovery · 2026-11-24

- [x] Reuse persisted round rankings that agree with independently closed
  historical scores and isolate recorded position-payment discrepancies by round.
- [x] Restore sorted JSONB calendar fields and preserve the existing saved
  calculation during the worker's next publication.
- [x] Verify the seven previously confirmed award and postponement facts against
  the exact resolved competition and season in read-only production queries.
- [x] Apply the approved evidence repair in production and confirm all seven
  records retain their exact prior payloads and timestamps in the active scope.
- [ ] Verify a production ledger published after the repair. Resolve remaining
  conflicting position settlements and historical ownership with source evidence.

See [the verification record](data_review_results.md) for observed production
coverage, focused regression results and performance.

The November 24 camera revision carries the half-turn into the close-up in a single banked flight. Pitch framing during the flyby uses the establishing view to remove corner-driven vertical shifts. Implemented locally.

## Round 9 position settlement and saved ownership dates · 2026-11-24

- [x] Compare the round 9 payment with both archived and current official
  rankings. The archived snapshot reproduces the recorded payment, and the
  user confirmed the current 6th-place result in Futmondo.
- [x] Reuse official historical fixture dates and decode stored owner histories
  on a mixed evidence page. Verify the shared ledger, queue and offline lifecycle.
- [ ] Corroborate round 9 settlement against a second affected manager's payment
  or contemporaneous official standings. Verify production publication after the
  ownership fix and resolve remaining recipients from dated official history.

See [the investigation and checks](data_review_results.md).

The November 24 player captures established the
[past-season and statistics API contracts](har_api_reference.md#player-season-and-competition-statistics--2026-11-24-pacific)
for reference. The
[read-only award audit](data_review_results.md#player-captures-and-remaining-bonus-evidence--2026-11-24)
identifies the remaining historical ownership and settlement evidence.

The reference team's 231 source movements now reconcile exactly to its
official cash observation. The round 4 and 7 native award credits were
independently reconciled to the observed award tariffs and verified own
recipients. See [the source-level reconciliation](data_review_results.md#reference-cash-and-combined-award-reconciliation--2026-11-24).

The November 24 official history sweep resolved Kubo's round 9 ownership
and identified specific source limits for the 18 remaining award entries.
The approved production evidence is saved and verified. The parser now
preserves earlier observations in histories containing later loans.
See [the sweep and verification](data_review_results.md#best-xi-ownership-sweep-and-kubo-evidence--2026-11-24)
for the remaining evidence and publication checks.

The [postponed-match notice review](data_review_results.md#round-6-and-8-postponed-match-notices--2026-11-24)
verified the league's recorded September lineup lock, round 6's three
fixture stages and the round 8 postponement. Establishing the Best XI
and MVP recipient cutoff after transfers remains open pending direct
recipient evidence or a rule clarification from Futmondo.

The [Brugué cross-check](data_review_results.md#brugué-round-6-lineup-and-payout-cross-check--2026-11-24)
established ownership at the postponed match and settlement, absence
from the closed lineups, and no corresponding payment to the reference
team. The original roster cutoff remains a compatible explanation.

The [round 4 Market ownership audit](data_review_results.md#manu-sánchez-and-ochieng-round-4-ownership-resolved--2026-11-24)
reached the official transfer archive's terminal page and verified both
players' first Market purchases after settlement. Both scoped facts were
saved and read back. The updated signed-in calculation remains to be verified.

The [field-eligibility review](data_review_results.md#field-participation-for-best-xi-and-mvp--2026-11-24)
verified the scoped policy and Brugué's absence from every final field.
All fifteen other flagged award players were absent from their rounds'
saved fields. The shared ledger uses final lineups for the confirmed
league. Hosted recalculation remains to be verified.

## Standings load time and historical participation — 2026-11-25

- [x] Reconcile the reported warning against saved historical team scores and
  native rankings without exporting private response bodies.
- [x] Move the signed-in team's saved history into the initial batch and defer
  valuation history until its chart or date filter needs it.
- [x] Reuse official closed round rankings when team histories lack scores or
  participation evidence. Preserve genuine unknowns and unchanged curves.
- [ ] Verify signed-in cloud rollout and hosted first-curve latency.

See [plot contracts](plots_module.md#historical-participation-and-faster-first-curves--2026-11-25)
and [verification](data_review_results.md#standings-latency-and-historical-participation--2026-11-25).

## Team value and daily trend — 2026-11-25

The value card moved from Today's Market to My Team. Its second row shows the
net daily change across the current roster, with counts of rising and falling
players. The app reuses the existing saved team and roster observations. See
[the display and data contract](players_in_teams_module.md#team-value-and-daily-trend--2026-11-25)
and [local verification](data_review_results.md#team-value-and-daily-trend--2026-11-25).
Hosted rollout remains unverified.

## Round award player statistics — 2026-11-25

Round awards now includes player rankings across confirmed rounds. Its two
charts and searchable table reuse the persisted Best XI and MVP selections.
See the [statistics contract](round_mvps_module.md#player-award-statistics--2026-11-25)
and [verification results](data_review_results.md#round-award-player-statistics--2026-11-25).
Hosted rollout remains unverified.

The [club and position display](round_mvps_module.md#club-crests-and-positions--2026-11-25)
adds award-time identity to the charts and rankings. New snapshots retain the
official club and crest fields. Existing selections can use the same saved
player catalog as the round cards. See the [verification results](data_review_results.md#round-award-crests-and-positions--2026-11-25).

## Round award club statistics (2026-11-26)

- [x] Open Statistics first and let users switch between player and real-club rankings across confirmed rounds.
- [x] Verify award-time club attribution, round share and the tab and switch interactions locally. [Module contract](round_mvps_module.md#group-by-club-2026-11-26) · [Verification](data_review_results.md#round-award-club-statistics-2026-11-26)

## Scheduled lineup custom scoring — 2026-11-25

- [x] Trace the production schedule past roster ownership and reproduce the custom-scoring preflight failure with anonymized evidence.
- [x] Reuse scoped calendar scoring evidence and preserve nested settings in the persisted fallback.
- [x] Confirm the hosted worker reads back the scheduled lineup and persists the matching official selection.

See the [scoring contract](lineup_module.md#custom-scoring-in-scheduled-saves--2026-11-25) and [verification results](data_review_results.md#scheduled-lineup-custom-scoring--2026-11-25).

## Loading animation figurines (2026-11-26)

- [x] Remove the noses from both teams and verify the round heads and goal-facing shoes at desktop and mobile widths. [Browser checks](data_review_results.md#loading-animation-figurines-2026-11-26)

## Live-round bench substitutions · 2026-11-26

Implemented locally. The owned round pitch in Lineup and Classification shares one user-confirmed substitution and readback flow. Browsing reuses the worker calendar and durable round evidence. A successful readback publishes the effective pitch to both views and queues an idempotent database revision. The existing worker cadence and schema support the added fields. A deployed round change and authenticated write acceptance remain unverified. [Implementation contract](lineup_module.md#manual-bench-substitutions-in-a-running-round--2026-11-26)

## Announced La Liga club lineups · 2026-11-26

Implemented and checked locally. A dedicated external factual resource reuses scoped calendar, catalog, roster and team-sheet observations for current-round badges. Its SQL deadline affects only the external team-sheet job. The current-round manual-action preflight remains authoritative for both kickoff locks. The cadence migration was applied and verified in production. Live acceptance requires the updated worker, the Dokploy key and an announced La Liga fixture. [Implementation](lineup_module.md#announced-club-starting-elevens) · [Validation](data_review_results.md#la-liga-club-lineup-checker--2026-11-26)

### Manual check activation · 2026-11-26

The user replaced scheduled provider polling with an explicit per-fixture button. Production migration `20261127045106_manual_club_lineup_checks` parks the external checker between requests. Both pitch views read saved observations. Provider calls require a single-use request for the selected round, fixture and kickoff. [Verification](data_review_results.md#manual-club-lineup-checks--2026-11-26)

### Fixture retries and monthly credits · 2026-11-26

Production migration `20261127050858_club_lineup_fixture_limits` enforces two attempts per account and game across sessions. The worker reserves each uncached request against a 500-credit ceiling shared across accounts for any 31 days. A user-reported two-credit standings call was entered once in production. [Implementation](lineup_module.md#announced-club-starting-elevens)

Production migration `20261127051417_verified_club_lineup_leagues` binds manual permits to the verified membership competition. The published Futmondo catalog and provider endpoint parameters establish mappings for La Liga, the English Premier League and Italian Serie A. Unknown competitions make zero provider requests.

An explicit unpublished XI releases its provider credit reservation and retains the per-user attempt and retry deadline. [Provider contract and verification](data_review_results.md#fixture-limits-and-verified-leagues--2026-11-26)

### Shared StrikerAPI responses · 2026-11-26

The manual checker stores public schedules by league and UTC date, team sheets by league and game ID, and squads by league, club and season. A database hit needs no credit reservation. Cross-worker leases coalesce simultaneous acquisition and preserve each user's private fantasy mappings. [Storage contract](lineup_module.md#shared-provider-responses)

## Home notification count · 2026-11-26

Implemented locally. The Home Notifications button displays the existing account unread count alongside its label. [Notification display](notifications_module.md#home-notifications-button)

## My Team departure date heading · 2026-11-26

My Team displays the pending clause transfer date under **Leaving on**.

## Player table row height · 2026-11-26

Implemented and verified locally. The shared player table keeps single- and dual-position players aligned, including rows with a two-line name or offer. [Browser measurements](data_review_results.md#player-table-row-height--2026-11-26)

## Loading pitch soccer ball · 2026-11-26

Implemented locally. The shared pitch animation shows a rolling soccer ball with a random starting position and a short fading trail. [Rendering details](progressive_loading.md#pitch-murmuration-and-radar-loading-visual)

## Ground passes in the loading animation · 2026-11-26

Implemented locally. Short passes travel between players’ boots on the grass as the camera turns. [Loading pitch renderer](progressive_loading.md#pitch-murmuration-and-radar-loading-visual)

## Rival balance audit (2026-11-27)

Implemented and checked locally. The balance date follows the financial evidence used for each team. The worker can retain and reuse closed standings observed at payment when subsequent classification corrections change cash estimates. The round 12 backfill derives one scorecard from the saved history. Deployment and historical coverage are tracked in the [review results](data_review_results.md#rival-balance-audit-2026-11-27).

## Refreshing rival standings (2026-11-27)

Implemented the Rivals-specific route from the floating Refresh control to the verified finance job and its completed calculation timestamp. The existing database publisher and browser subscription deliver the checked standings. [Verification](data_review_results.md#rivals-refresh-2026-11-27)

## Kickoff cash in rival balances (2026-11-27)

The public rival ledger now uses the latest supported official closed-lineup budget and rolls it forward through subsequent transactions. Its dated cash observation is retained in the existing durable ledger. [Accounting behavior](rival_cash_accounting.md#cash-recorded-at-a-round-lock)

## Financial History player crests (2026-11-27)

The buy/sell pivot now displays club crests from the shared transfer ledger. [Verification](data_review_results.md#financial-history-player-crests-2026-11-27)

## Lineup drafts between editable rounds (2026-11-27)

Implemented and tested full-squad optimization from the persisted opening fixture while the next official lineup deadline is pending. Manual and scheduled submission keep their existing target checks. [Lineup behavior](lineup_module.md#drafting-between-editable-rounds-2026-11-27)

## Transparent loading pitch markings · 2026-11-27

Implemented locally. The animated pitch uses transparent field markings in both themes. [Rendering details](progressive_loading.md#pitch-murmuration-and-radar-loading-visual)

## Loading pitch goals · 2026-11-27

Implemented locally. Both ends of the animated and static loading pitch have netted goals. [Rendering details](progressive_loading.md#pitch-murmuration-and-radar-loading-visual)

## Current round match cards · 2026-11-28

Implemented and verified locally. Lineup now shows the selected in-progress round’s matches below the pitch using the existing stored calendar and match details. [Lineup behavior](lineup_module.md#current-round-match-cards--2026-11-28)

## Lineup match results · 2026-11-28

Deployed and verified against the production calendar on November 28. The existing worker calendar carries live and final scores for active and historical rounds, with fixture-timed checks during play. Cards and dialogs can display results independently of player points. [Result contract](lineup_module.md#live-and-final-match-results--2026-11-28)

## Checking a match on opening · 2026-11-28

Implemented the interactive single-fixture check for live and historical Lineup cards and applied the production match observation table. The score remains visible while the server retrieves player points for the selected match. [Behavior and persistence](lineup_module.md#checking-an-individual-match--2026-11-28)

## Club XI countdown · 2026-11-28

Implemented compact club XI controls on the two owned current-round pitches. Users can see how long remains until a check opens and tap **?** for the fixture and timing details. [Lineup module](lineup_module.md#announced-club-starting-elevens)

## Club XI badges on players · 2026-11-28

Implemented player-specific status and help on the owned starting XI and fantasy bench. Saved Elche sheets can be replayed for the two verified player identities. [Player badge behavior and identity evidence](lineup_module.md#player-badges-and-saved-elche-identities--2026-11-28)

## Club XI question mark timing · 2026-11-28

The owned pitch uses the fixture check window to decide when an unresolved starter or substitute gets a question mark. The existing deadline timer updates an open pitch automatically. [Lineup behavior](lineup_module.md#announced-club-starting-elevens)

## Match player points and events · 2026-11-28

Implemented the league-scoped default, within-club sorting, official round XI and bench highlights, and expandable player statistics with event icons. The existing match read persists the added fields and refreshes older observations on demand. [Match detail behavior](lineup_module.md#player-rows-in-live-and-finished-matches--2026-11-28)

## Match lineup button · 2026-11-28

Both owned pitches now name the action and the home and away clubs in each fixture control. [Lineup behavior](lineup_module.md#announced-club-starting-elevens)

## Neighborhood loading pitch · 2026-11-28

Implemented locally. The wider pitch has smaller players, clear markings and a three-row stand on one touchline. [Rendering details](progressive_loading.md#pitch-murmuration-and-radar-loading-visual)

## LigaRadar language support · 2026-11-28

Implemented a browser-local English and Spanish (Spain) selector and a shared presentation catalogue for R and JavaScript. The selector preserves the current Shiny session, data context and draft. Acquisition, persistence, transaction preflights and worker queues continue to operate on the original values. Login, Home, purchase confirmations, financial summaries and the main navigation flows have offline coverage. End-to-end bilingual coverage of every historical result and every third-party widget state remains open. [Presentation contract and verification](language.md)

## Player table labels and sidebar fit · 2026-11-28

Corrected Spanish player table headings and dynamic club, position and fantasy-owner filters. Reactable now distinguishes a custom header from its styling class. The complete awards link wraps within the existing sidebar. [Display-language contract](language.md)

## Rival history and table controls · 2026-11-28

Implemented and verified bilingual rival history tabs, round reward labels and Reactable row controls. The Spanish awards page title is independent of the sidebar label. [Language contract](language.md)

## Closed navigation on phones · 2026-11-28

Hide the signed-in mobile sidebar while retracted. Its translated menu labels remain available when the user opens it.

The Spanish login heading now reads “Bienvenid@ a Liga Radar”.

## Header language control · 2026-11-28

Moved language selection to the top bar before and after login. The compact ES/EN button opens both language choices and stays synchronized with open forms. [Language contract](language.md)

## Pick of the Round — implemented and production schema verified, 2026-11-28

League-scoped admins, published club pools, configurable exact pick counts, private submissions and shared official-score standings have isolated SQL, Shiny lifecycle and mobile coverage. Production migration `20261129061548_league_round_picks` installed the verified schema. Authenticated hosted gameplay remains a separate check. [Game contract](pick_of_the_round.md)

## Pick of the Round position rule · 2026-11-28

Implemented the optional league setting for distinct primary positions, including publication feasibility, frozen roles and duplicate-position rejection on replacement. Production Supabase migration `20261129065105_pick_distinct_positions` is installed. [Game rules](pick_of_the_round.md#round-position-rules)

## Welcome Games grid · 2026-11-28

Implemented the Games directory on signed-in Home. Pick of the Round is its first destination and uses the existing game and entry status. [Navigation contract](page_preferences.md)

## Login language button alignment · 2026-11-29

The public header places the ES/EN button at its right edge beside the theme control. The language choices open toward the centre of the screen.

## Squad Duels (2026-11-29)

The game summary above the tiles shows never-activated and deactivated leagues, the countdown to verified kickoff, and all opponents in the manager’s published draw. It reads the existing production schema and keeps the current matchup visible across game sections and historical rounds.

Game interiors use responsive section tiles. Squad Duels opens on My duel and keeps its League duels, Season standings and authorized Admin destinations together. Pick of the Round retains its five-section game menu. Both use the shared game tile label.

The league administrator enables or disables Squad Duels under **Games → Squad Duels → Admin**. The Games directory opens without a duel read. The game uses a blue accent in its tile and views, distinct from the purple Pick of the Round accent.

Implemented and verified locally. Games supports league-wide automatic entry, a durable random draw in the day before kickoff, evidence-backed kickoff squads, full-squad ranked scoring and corrected season standings. The service role owns factual recovery through existing read jobs. The production database migration was applied on 2026-11-29. Application and worker deployment status and authenticated league verification remain unverified. [Game contract](squad_duels.md) · [Verification](data_review_results.md#squad-duels-2026-11-29)

## Ronda de estadísticas · 2026-11-29

Implemented and verified locally. The four-category game uses permanent incremental picks, a full-entry early reveal, the championship map picker, and league-admin activation and pick count. Postponed matches and source corrections feed shared scores through the factual worker. Production migration and deployment are separate release steps. [Game rules and storage](stats_round.md) · [Verification](data_review_results.md#stats-round--2026-11-29)

The cards round awards four points per own goal, three per straight red or penalty conceded, two per missed penalty by the taker, and one per yellow. Stored cards-only match totals become eligible for factual recovery. The combined round continues to count goals, assists and cards. [Scoring rules](stats_round.md)

## Player valuation timestamp precision (2026-11-30)

Implemented and verified locally against Blanco’s saved worker observations. The player card recovers all 148 dated prices and translates valuation diagnostics into Spanish. [Card behavior](selected_player_module.md#blancos-valuation-history-and-the-two-refresh-controls-2026-11-30) · [Verification](data_review_results.md#blanco-valuation-replay-2026-11-30)

## Player-card market listing changes (2026-12-02)

Implemented and verified locally. Confirmed listing changes update the active card and survive reopening in the same session. The existing factual worker continues to populate durable observations. The English and Spanish direct-sale controls retain the separate sale preflight and confirmation. [Player-card behavior](selected_player_module.md#market-listing-edits-in-the-player-card-2026-12-02)


## Player table total average — 2026-12-02

Player tables: default to the source total average when the round count is blank; a supplied count selects the existing round window. See `data_review_results.md` for validation and performance review.

### Localized player-table filter (2026-12-02)

Implemented locally: accept authored Spanish position labels as well as stable select values in the shared player table. The reported live-session input has not been inspected; production verification remains necessary. See [player-table contract](players_table_module.md#localized-position-input-2026-12-02) and [checks](data_review_results.md#localized-player-table-filter-2026-12-02).

### My Team table filter reset (2026-12-02)

Implemented the browser-side reset of table search and column filters alongside the existing panel reset. See [player table behavior](players_table_module.md#table-filter-reset-2026-12-02) and [verification](data_review_results.md#my-team-table-filter-reset-2026-12-02).


### My Team offer controls (2026-12-02)

Implemented locally: `players_in_teams_UI()` groups the existing bulk-listing button immediately above received offers in the full-width offers grid cell. The button wraps on phones and retains its existing ID and confirmation flow. The observed-empty offers heading uses `(0)` in English and Spanish; observation notes and unavailable/partial states remain distinct. This is a presentation adjustment with no new capability. Verification and performance review are recorded in `data_review_results.md`.


### Pre-kickoff substitution eligibility (2026-12-02)

Implemented locally: correct the use of the round-lineup `locked` flag as a manual substitution prohibition. The owner's successful official Koke-for-Ilaix request and readback establish that `locked=true` can coexist with an accepted pre-kickoff substitution. Both fixture deadlines and statuses, live preflight, explicit confirmation and reconciliation remain enforced. See [contract and source evidence](lineup_module.md#pre-kickoff-substitution-eligibility--2026-12-02). Local checks and performance review are recorded in `data_review_results.md`; production deployment remains separate.

### Desktop club XI and external substitutions (2026-12-02)

Implemented and checked locally. The owned live pitch includes substitutes in fixture-check eligibility. The existing factual calendar pass can prioritize an expired owned lineup around kickoff. Production readback independently verified the reported external swap. Rollout of these code changes is separate.

### League refresh failure translation (2026-12-02)

Implemented and verified locally: register the missing league-update queue failure in the bilingual catalogue. Existing notification translation handles the selected language. No feature expansion or queue behavior change. See `data_review_results.md` for checks and limits; production deployment remains separate.

## Combined lineup and standings page · 2026-12-02 · implemented locally

- Replaced the two destinations with Lineup & standings / Alineación y clasificación, using My team (default), Rounds and Overall. My team supports current/past official formations and the existing upcoming manual/optimized editor. Rounds retains rival formation dialogs; Overall retains full/partial standings.
- Preserved independent selections, upcoming drafts, live substitution safeguards, existing archived results and canonical/legacy navigation compatibility. Added shared-catalogue translations for historical formation/bench labels and focus restoration after rival dialogs.
- Only the visible tab owns its data reads; current/past My team does not activate editor roster/transfer prerequisites. Existing durable scoped observations and freshness rules remain authoritative; no schema, dependency, worker cadence or source API change.
- Local exit criteria met: combined behavior and quota-like failure fixtures, existing editor/scoring/substitution/context/persistence regressions, Chromium at 390/768/1440 px in English/Spanish, and the full offline lifecycle (14 checks plus 10 pages). Packaging excludes tests/internal docs and includes the new composition module. See `docs/lineup_standings_module.md` and `docs/data_review_results.md`.
- Production rollout/data verification remains separate. The owner's December 2 Supabase quota notice reports restricted requests until December 6, 2026. No production database checks or billing/hosting changes were made, and this delivery does not claim that restriction is resolved.

## PostgreSQL and PostgREST on Dokploy · 2026-12-05 · approved destination

Move the durable store from hosted Supabase to a dedicated PostgreSQL service on the Contabo VM. Keep the existing REST contract through a private PostgREST service. The owner selected this destination for multi-year use. VM sizing can proceed from current peak resource use, free disk and restore space, without a growth observation period.

1. Inventory production versions, extensions, roles, grants, functions and the REST paths and authentication used by Shiny and every worker. Configure private networking, durable storage, server-only credentials and the existing account isolation. Preserve the external path expected by clients, including `/rest/v1`.
2. Restore an isolated copy with external jobs disabled. Compare schema, row counts and recent checkpoints. Exercise representative reads, RPCs and writes with synthetic accounts, including a cross-account isolation check. Verify encrypted records remain usable by their intended service. Set up encrypted off-host backups and restore one before cutover.
3. Schedule a short maintenance window. Pause all writers and reconcile in-flight jobs before the final copy. Verify the final data and switch all services together. Resume workers once, from their saved checkpoints, and check the first successful writes and application reads.
4. Retain the source until recovery is verified. Before the first destination write, rollback can point clients back to the source. After writes resume, pause writers and reconcile destination changes before reverting.

Production provisioning, VM sizing, restore verification and cutover are pending.

## Standings notice localization · 2026-12-06

The Overall and Rounds notices use the shared English and Spanish catalogue for partial standings, unsettled bonuses, gaps in historical coverage, saved calculations and stale rankings. See [classification notices](classification_module.md#standings-notices--2026-12-06).

The [cutover procedure](database_migration.md#moving-the-live-supabase-database-to-dokploy) covers source export, role and REST compatibility, validation with workers paused, and recovery after writes resume.

### Contabo restore rehearsal · 2026-12-08

The Supabase application snapshot was restored and verified in the separate Contabo database `ligaradar_rehearsal`. All 97 tables, 1,758,532 rows and 17 sequence states matched. Role-mapped privileges, source DDL hooks and representative PostgREST reads, RPCs and a rolled-back write were verified. Production remains on Supabase. Production gateway configuration, off-host backup recovery, the final frozen copy and coordinated app/worker cutover remain pending. See [the migration runbook](database_migration.md#contabo-rehearsal-performed-on-2026-12-08).

### Rehearsal REST gateway · 2026-12-08

Prepared the private Dokploy Compose stack and provisioned its dedicated SQL authenticator on the rehearsal database. The real Shiny preference transport and Python Store passed through the gateway prefix from the workspace. Deployment of the gateway and verification from the Contabo application image remain pending Dokploy or host access. Production continues using Supabase.

### Hosted rehearsal gateway verified · 2026-12-08

Deployed Rehearsal REST in Dokploy and verified Shiny and worker database access through the private /rest/v1 route from the running production application's image. The independent verifier exited successfully. Production continues using Supabase. Off-host backup recovery, the final frozen copy and production cutover remain separate.

### Production PostgreSQL and PostgREST cutover · 2026-12-08

Completed the production switch from Supabase to the Contabo `ligaradar` database. Shiny and the supervised worker were paused together, the frozen source was restored and verified, and the existing application image resumed against the private write-enabled REST gateway. The owner declined off-host backups. The Supabase copy was retained at the cutover point. See the [production migration record](database_migration.md#production-on-contabo--2026-12-08).

## Next-round departure markers (2026-12-08)

- [x] Mark affected starters and substitutes in the next-round editor using the same verified departure IDs as save validation. [Editor behavior](lineup_module.md)

## Round awards calendar notice translation (2026-12-08)

- [x] Translate both numbered calendar identity warnings alongside the existing confirmation count. [Round Awards statistics](round_mvps_module.md#player-award-statistics--2026-11-25)

## Player fixtures in split rounds (2026-12-08)

Implemented and replayed locally. The factual worker restores the numbered round by official identity before publishing the shared fixture calendar. The player card preserves the official form zero and round-tile distinction. See the player module and data review results for the December cutover audit.

## Players table averages during split rounds (2026-12-09)

Implemented and checked locally against the December 8 cutover snapshot. Recent averages use the saved fixture group for each identified club. See the Players table module and the corresponding data review for coverage.

## Squad investment subtitle localization (2026-12-10)

- [x] Render purchases and sales using the shared bilingual currency messages. [Rivals summary](rivals_module.md#squad-investment-card)


## Database readiness after the PostgreSQL cutover · 2026-12-10

The login readiness read now uses the interactive transport slot and existing bounded transient retry. The durable application access policy remains the authority for every new browser session. Focused local verification covers contention and a transient gateway rejection. Production attribution remains open until a failed probe can be correlated with the new server diagnostics. [Login contract](login_module.md#startup-database-check--2026-11-17) · [Verification](data_review_results.md#database-readiness-after-the-postgresql-cutover--2026-12-10)

## Market player averages during split rounds (2026-12-10)

Implemented and verified offline. Market and League Players use the same club fixture window. Market rows without a club ID use the persisted championship catalog by player ID. [Table contract](players_table_module.md) · [Verification](data_review_results.md#market-player-averages-during-split-rounds-2026-12-10)

## Overall rank movement · 2026-12-10

- [x] Implement source-backed Overall direction arrows and verified position counts with durable worker replay. [Source contract and comparison rules](classification_module.md#overall-rank-movement--2026-12-10)
- [ ] Verify the first live worker publication and the numbers against a league’s current and previous standings after deployment.

## League-wide formation unlocks (2026-12-11)

- [x] Map the league formation flag into the selector and explicit lineup preflight. Verify worker replay and cross-session database reuse offline. [Source contract](lineup_module.md#league-wide-formation-unlocks-2026-12-11) · [Verification](data_review_results.md#league-wide-formation-unlocks-2026-12-11)
- [ ] Confirm the editable formation selector for the affected league in the hosted app after deployment.

## Lineup editor language · 2026-12-11

Localized the editor feedback reported on the Spanish screen and verified client-side language switching in the offline browser. [Editor behavior](lineup_module.md#lineup-editor-language--2026-12-11) · [Verification](data_review_results.md#lineup-editor-language--2026-12-11)

## Position and player status on the upcoming pitch · 2026-12-11

Implemented manual out-of-position placements with persistent player warnings, source-backed zero scoring and localized status tooltips. Verified the manual request and readback in fixtures. [Lineup behavior](lineup_module.md#position-and-player-status-on-the-upcoming-pitch--2026-12-11) · [Verification](data_review_results.md#position-and-player-status-on-the-upcoming-pitch--2026-12-11)

## Recent averages during an in-progress matchday · 2026-12-11

- [x] Use each club's current or previous round in Market and League Players. Verify the saved fixture and score replay for both tables. [Table contract](players_table_module.md) · [Verification](data_review_results.md#recent-averages-during-an-in-progress-matchday--2026-12-11)
- [ ] Verify the affected Market and League Players views on the hosted build after rollout.
