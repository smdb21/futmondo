# Progressive login, Today, and player cards

## Pitch, murmuration, and radar loading visual

`fm_loading_visual(id, compact = FALSE)` in `loading_visual.R` returns a decorative,
theme-aware scene with a static SVG fallback and a browser canvas. The launch
preloader uses a 420px scene on desktop and landscape. On portrait phones up to
767px wide, the fullscreen launch scene fills the upper half of the visible
viewport, with the brand and loading text directly below. Authenticated `loading_leagues` and
`loading_today` states use its compact 168px variant with visible, accessible
status text. Error, empty, partial, and retry feedback keep their existing
behavior. The visual follows actual readiness and never delays completion to
finish an animation. It does not represent real player positions or progress.

The local `www/loading-visual.js` and `www/loading-visual.css` assets animate a
25.7-second loop. The pitch tilts into perspective and 22 table-football figures
rise facing their opposing goals. The camera banks across the formation in a descending
half-turn that flows directly into a close-up of the midfielder. Only that figure dissolves from
head to foot, releasing a flock in its kit colors.
The flock gathers into radar rings and reveals moving player dots before
returning to the flat pitch. The component uses the existing `--fm-*` colors and updates on light/dark changes. Its canvas is
hidden from assistive technology; the separate text supplies the loading status.
Reduced-motion preferences or unavailable canvas rendering retain the static
pitch/radar illustration.

The added 3D stage uses a small perspective projection in Canvas 2D rather than
a separate graphics engine: the pitch rotates from 1.2–3.2 seconds, players rise
from 2.2–5.2 seconds. From 5.45 to 12.7 seconds one continuous flight carries the
camera forward. Its sightline sweeps across the formation as it leans into
the turn, closes the distance and levels out on the midfielder. Nearby
players pass faster in the frame than those across the pitch.
The camera holds still as the close-up particles disperse into the flock from 12.7–14.4 seconds. The formed
flock moves across the sky for 4.3 seconds. Each particle keeps its body position until release, initially
travels upward on a curved path, then joins the cloud above the pitch. The
remaining figure is clipped from the head down in sync with release; the pitch
and ground shadows fade during departure. Radar assembly starts at 18.7 seconds,
player detection at 20.7, and the return to the pitch at 23.7. It uses the existing particle budget, local theme
colors and compact-size stroke scaling; no models, textures or network assets
are required. The extended loop never prolongs loading or changes readiness.

The playing surface spans 344 × 208 scene units. Its 105 m length sets a common
scale for the 1.80 m players, their shadows, the 22 cm ball and both 7.32 × 2.44 m
goal frames. Passes end at the boot in the same coordinates. The radar uses fixed
map symbols so its detections stay legible.

The stand follows the far touchline and turns behind the left goal. Its 20 open
rows, concourse, 28 covered rows and canopy meet along concentric quarter circles.
There are eight seating sectors along the touchline, three in the bend and five
behind the goal. They alternate the first club’s shirt and stripe colors.
The tunnel opens at halfway. Each row in the curve uses twelve joined segments,
precomputed with the straight rows and seat divisions when the renderer loads.
The opening camera fits the roof and the pitch in both dimensions. It holds the
tilted view before banking down towards the midfielder, then increases optical zoom
to frame that figure for the dissolve. The reduced-motion and canvas fallbacks
show the same sectors, row counts, tunnel and roof in a fixed elevation above the
pitch. Two transparent-roofed team dugouts face the field from the opposite
touchline, separated at halfway. Each has eight seats in its club’s primary
color. Their footprints and canopies participate in the camera fit, and the
static illustration uses the same placement and kit colors. The R helper builds
the shared static stand markup once when sourced.

The animated pitch has transparent boundaries, boxes, halfway line, center
circle and penalty spots. The canvas clears those shapes from the turf before drawing
the ball and players, letting the page background show through in either theme.
The lines stay clear of decorative dots throughout the loop. Particles first
appear on the midfielder during the close-up and fade with the radar rings.

Each page chooses an outfield player and a team for the opening pass. The
shared animation alternates a passing loop with a finishing loop, randomly
choosing which plays first. On a finishing loop the second pass finds a forward,
who traps the ball and shoots at the opposing goal while it is still in the wide
shot. The ball rises up to 1.6 m, crosses between the posts and settles in the net.
`drawBallPlay()` projects a ground shadow and draws a short trail at the ball’s
actual height. The ball carrier winds back, swings the boot through the release
point, and rocks side to side twice on receiving a pass. A shot has a larger
follow-through. The opposing keeper slides and tilts towards the shot just after
it reaches the net, then returns upright. The renderer computes the active pose
once for each moving figure and projects its head, faces and shadow with the
same tilt. Gestures settle before the camera isolates the midfielder. The ball fades with the camera approach and returns to the same
starting boot at the loop seam. Both loop types reuse the same clock and ball.

The private `cameraAt(t, instance)` helper computes the view once per frame,
fitting the establishing view to the canvas. During flight the framing uses
that reference view, so a rotating corner cannot shift or rescale the pitch. Camera rotation
eases to rest at takeoff, so particles leave stable body positions. `project()`
treats the existing pitch coordinates as the ground plane and positive Z as
height, reusing the camera's `px`, `py` and perspective-scale slots for projected
points. `raisedBoard()` draws the shallow edge and shadow; `risingPlayers()`
draws 22 anchored foosball figures with round heads, solid shirts, rigid lower
bodies and short shoes, using cached formation positions and a bounded lift
array. The first club faces +X toward the right goal; the second faces -X toward
the left. Shoes are 3 units high and 6.4 wide, spanning -1.6 to +3.2 in local X
(compared with the previous 5 high, 10 wide, -2.5 to +6 plate). The close-up particles sample the shoe at the same width. Shirt
width lies across pitch Y, with shallow depth along X. The shoes point toward
the opposing goal and each head is a plain circle. Cached front/back/side/top faces provide
volume; the camera eye position selects the visible face for each player.
`playerFace()` clips these faces at the descending local-Z dissolve boundary
without allocating intermediate vertices; its optional outline uses the current
stroke style for pale kits. `makeParticles()` assigns each existing
particle a height and lateral position on the featured player and a release time
when the particle budget changes. The material peels away over 0.85 seconds.
Viewport-height changes reuse this pool. `radar()` and its particle targets share
a fit factor for unusually short portrait scenes so the rings and crosshairs
remain visible. `readPalette()` keeps the field and radar beam on the existing
application theme while resolving the selected clubs' base/stripe colors and
contrast edges. Shirt stripes cover both the visible front/back and side faces;
particles sample those same surfaces. Radar dots retain the base fill and stripe
outline. White and pale kits keep light-theme edges, and black stripe particles
have a contrasting rim so colors remain readable in both themes.

The renderer chooses two classic club-inspired color schemes once per page load:
Real Madrid, Barcelona, Atlético Madrid, Real Betis, Inter, AC Milan, Dortmund,
Juventus, Manchester City or Liverpool. It picks the first club uniformly, then
an opponent from a different primary-color family. This avoids duplicate or
same-primary-color pairs. Both launch and compact loaders share the pair, which
stays fixed across loops, theme changes and remounts; a new page load makes a new
random selection (a repeat is possible). No selection is persisted or fetched.
`mount()` sets `data-fm-teams` to the two space-separated club IDs on each
`data-fm-loading` root for inspection. White Madrid and blue/garnet Barcelona
remain available, alongside the other schemes. Each private catalog entry has
a stable ID, primary-color family, dark/light base colors and optional stripe
colors and a light-theme edge. These decorative palettes use classic colors,
with shades adjusted for readability.

The mobile layout is scoped to `.waiter-overlay .fm-loading-launch`, including
safe-area padding and a `50dvh` drawing height (`50vh` fallback). Its inherited
`--fm-loading-mobile: 1` flag selects the fuller sky composition. The renderer
measures both dimensions on resize and uses uniform scaling with extra vertical
space; pitch geometry and molded figures are never stretched. The mobile flock
spans approximately 90% of the drawing width. The existing compact banner and
desktop/landscape layout retain their dimensions. Static SVG fallback also fits
inside this region without stretching; reduced-motion CSS takes precedence over
the drawing marker immediately. Browser viewport-height changes reuse the
existing resize observer; there is no new polling or per-frame DOM measurement.

Rendering is browser-only, with one shared animation scheduler capped at 30 FPS,
bounded particle counts (320, or 180 for phone/compact scenes), and pixel density capped
at 1.5. Geometry and palette values are reused between frames. Hidden documents,
hidden ancestors (including the retained waiter overlay), and removed components
stop drawing; dynamic mounts cannot create duplicate animation instances. Lost
canvas contexts restore the SVG until rendering is available again. Initial
markup, direct insertion of a component, and the existing startup/waiter hosts
are discovered automatically. A future container that inserts nested component
markup should declare `data-fm-loading-host`; unrelated table subtrees are not
rescanned. No server animation timer, reactive frame updates, source/DB request, persistence,
new dependency, or configuration is introduced. Existing factual observations
continue through the application's durable database-backed resource layer.

The focused offline browser fixture and measured rendering results are recorded
in `data_review_results.md`; production rendering remains a separate acceptance
step.

## Progressive resource loading

Authentication uses `fm_async_login(user_name, password, owner)` and the existing cooperative curl pool. It makes one uncached request, never retries authentication, clears password references after dispatch, and ignores replies belonging to a logged-out or superseded attempt. Pending submissions are disabled in the browser and guarded on the server. Login and shared-resource observers attach asynchronous completion handlers, then return `NULL`; returning the pending promise would make Shiny hold the session output flush and hide progressive loading feedback.

The session's `startup_stage` reactive records `signed_out`, `authenticating`, `loading_leagues`, `loading_today`, `ready`, `partial`, `empty`, or `failed`. Immediate browser feedback covers authentication. A global status covers authenticated loading, changing to a truthful slow-source notice after five seconds. Its single timer is cancelled on session end and superseding context/refresh; a closed-session guard prevents late writes. Navigation is available after league selection. Failed startup retries refresh only unavailable primary resources.

Today fetches team information and market independently. Cash uses `budget`; observed team value uses `teamValue`/`team_value`. Neither waits for affordability, roster, pressroom, lineup, historical averages, or notification count. Optional work begins after both primary requests settle, including an empty or failed result. Each failed primary resource has its own retry. A missing amount is not zero.

`factual_read_adapter(..., state_only=TRUE)` exposes the existing shared state without raising a loading validation. It retains scoped keys, TTL checks, bounded registries, pending coalescing, and refresh behavior. Existing callers retain the validating value interface. `async_adapter_fetch(..., is_current)` checks ownership before every replay/read; obsolete work stops before another paginated request. Already-issued shared HTTP is not cancelled merely because one card closes.

Cards render the captured clicked row's identity and statistics without re-evaluating optional table enrichment. Plotly output/binding construction starts only after the browser acknowledges that identity has painted (two animation frames after its output update), so initial widget loading cannot hold the first useful card display. The acknowledgment checks player identity to reject obsolete events; it creates no timer polling. Summary, scoring lineup, stored points, stored values, profile, matches, acquisition capacity, and own listings resolve independently. Stored points wait for summary/scoring context; live summary points can display before database reads finish. `assemble_player_card_history` performs pure reconciliation using the existing history rules. Observation persistence waits for the stored-points read to settle so comparisons use available previous records.

The player-box header now depends only on the selected row. Action controls subscribe to summary and verified capacity/listing state, independently of history, valuation, profile and scoring completion. Team lineup and own-listing resources exclude the selected player from their context, so switching cards shares an already pending team read while preserving account/league/team/session isolation. A held-source regression reduced header updates from five to one and optional action reconstructions from three to zero, with seven source reads in both cases. Existing acquisition freshness and manual-action checks remain in place.

The HTTP scheduler keeps its four-connection limit and reserves one of those connections for interactive work: at most three normal requests can be active. Historical lineup reads now have interactive priority for both their database and source stages. Eligible normal requests retain FIFO ordering and the existing four-interactive-dispatch fairness rule. This trades background concurrency from four to three so slow backfills cannot occupy every connection. Admission remains bounded at 32 requests; a full admission budget still reports its existing read-limit failure. In a real loopback test, a foreground request completed in 42 ms while three 400 ms background requests remained active, with no duplicate requests and a peak of four connections. These are synthetic timings, not hosted latency guarantees.

The lineup read also opts into progressive saved-data publication. After the existing database GET returns a validated expired snapshot, the shared state publishes it as loading/stale while the same acquisition continues to the source request. The preview retains its original observation timestamp and source deadline; it is never saved as a fresh acquisition. Fresh saved snapshots still skip the source, and successful fresh results replace the preview and use the existing persistence path. A relay keeps same-context refreshes subscribed to their coalesced pending read; settlement retires that relay and late callbacks cannot replace a later generation. Account, league, team, round and session guards remain in force. With an identical 500 ms synthetic source delay, first saved-lineup availability improved from 1,091 ms to 453 ms; fresh completion stayed about 1.1 seconds, with one database read, one source read and one save in both runs. Cold lineups without a usable saved snapshot still depend on source response time.

Verification for these loading changes: transport-priority checks (10), progressive saved-lineup checks (6), refresh/coalescing checks (2), card-work checks (7), existing progressive loading (16), card availability/rechecks and existing-offer controls passed. An isolated release excluding unrelated working-tree edits passed the shared-cache checks (10), lineup expiry, card-work and pending-save checks, deployment checks, and full offline lifecycle (13 checks plus eight tabs). Targeted Chromium checks at 1440/390/360 px showed player identity in 403/439/364 ms and zero added history/profile reads on warm reopen, with all external HTTP blocked. This targeted run adapted the existing browser fixture to select the named player independently of sorting, accept the intentionally collapsed recent-round panel, and omit its unrelated transfer-loading precondition. The unmodified all-up browser script failed those fixture preconditions and is not reported as passing. Production network timings and hosted rollout were not verified. Sol implemented; Luna investigated scheduling and independently reviewed generation/fairness guards; the primary agent reviewed the final changes and isolated release. No schema, dependencies or source-timeout changes were made.

Card rendering no longer runs transaction preflights or synchronous listing reads. Passive acquisition eligibility uses asynchronous capacity and verified summary state. Controls remain disabled while evidence loads. Actual manual actions retain their existing final preflights and uncertain-response protections.

Ordinary opens reuse fresh resources. Refresh history invalidates only selected summary/history/matches and its team's scoring lineup, including the real inner adapter cache keys. Profile, acquisition, and listings remain reusable. Closing, switching players, league changes, and logout invalidate consumers and prevent obsolete replay/pagination.

## Recent rounds

`build_player_recent_rounds(points, matches, context, limit=5)` returns round groups and unassociated fixtures. It preserves zero, negative and unavailable scores. An exact source match or round ID can align records with no contradictory context. Round-number fallback requires verified competition and season. The player card can verify the scope of fixtures with unique match IDs in the existing synced league calendar. Conflicting duplicate match IDs remain unassociated. Identical rows are deduplicated, and multiple fixtures within a round share its total. See [player fixture and chart dates](selected_player_module.md#player-fixture-and-chart-dates--2026-11-19).

The card displays one wrapping Recent rounds section above the profile, covering up to 50 available point rounds. This section is collapsed by default using native details/summary controls; clicking or keyboard-activating the heading reveals its content without another request. A reactive rebuild resets the disclosure to collapsed. Association is performed before the display limit, so older paired matches are not mislabeled as unassociated. Known associations show points, result, and date in the same box; unverified matches remain visible with an explicit association-unavailable label. Current player responses do not need optional season/competition or stable identifiers to display their corresponding round together; saved-only or contradictory records may remain unassociated. Repeated provisional badges were replaced by one expandable explanation that source finality is not always provided. Per-player explicit logical true/false flags produce final/provisional status; missing, malformed, or conflicting evidence stays unknown through reconciliation and persistence. Round completion cannot finalize points. Older saved provisional labels have uncertain provenance and are not bulk rewritten. Unknown or nonpositive height/weight is omitted.

## Performance review and verification

No dependencies, database queries/schema, connection limits, polling loops, or unattended automation were added. Primary content is dispatched first; optional reads reuse existing bounded shared caches. Each card uses eight fixed resource slots and the existing four-connection transport pool. Browser-only dismissal handlers are namespaced and replaced on reopen. Timing metrics retain at most 64 samples with fixed stage labels and elapsed seconds; they contain no credentials or account/player identifiers. Server timings describe scheduling/acquisition completion, while browser acceptance checks measure visible rendering. `testServer` state checks alone cannot establish that a real browser receives intermediate output flushes.

Local focused checks: 15 progressive delayed-resource groups passed; five login feedback checks passed; three Today amount/cache checks passed; six profile endpoint checks passed; UI reliability checks passed; four real local HTTP async checks passed, including dispatch at 0.0258 seconds, heartbeat before delayed response, and zero warm composite-card requests. The vectorized recent-round builder averaged 0.00355 seconds for 1,000 fixture rows across 100 local runs. Fixtures exercise identity before source completion, partial sections, warm reopening, scoped history context, obsolete consumers, duplicate login protection, logout during authentication, primary prioritization, and failed-only retry. Plotly empty-fixture warnings are expected. The mandatory offline lifecycle passed 12 checks and all nine tabs with zero HTTP/live database mutation attempts, including prior-session callback cleanup and simulated post-login navigation. Independent point/fixture association and browser acceptance results are recorded in the integrated review.

Finality regression checks use synthetic fields to verify conservative parser behavior; those checks do not prove that a live API supplies those flags. The finality helper averaged 0.0000281 seconds per synthetic point over 10,000 runs and adds no requests, caches, or timers. Focused contracts (13), data service (10), observation recording (8), history persistence (7), trend plot (10), async transport (4), independent history, and the mandatory 12-check/nine-tab lifecycle passed after unknown-state propagation. No live login, transaction, hosted cold-start benchmark, or production latency guarantee is implied by synthetic results. External source latency remains visible through section loading and safe error states.


## Stable tables and explicit refresh (2026-10-31)

The banner clock updates once per second using the already-loaded round and finance states. It does not invalidate or poll team information, market listings, rounds or player histories. Global Refresh, a targeted retry, or a confirmed relevant transaction still invalidates the existing shared resources. Navigation reuses the root primary snapshot; page-owned factual reads retain their cache check on resume.

Player tables mount on account/league/team, visible column schema, or requested-N changes. Published average changes use `updateReactable` for data only and a JavaScript cell renderer; integer and double numeric storage share a schema. Other visible field changes regenerate the widget because existing R cell formatters produce static rendered content; this prevents stale prices, offers or player details. The current page is retained within its valid range, selection is remapped using player IDs, and source timestamps/hidden coverage-only changes do not send an update. Search and browser filters remain attached to the same widget. History progress is a separate output and can legitimately advance while a one-time backfill is running; it does not rebuild the player table. Inactive `recent_player_points_source` clients do not evaluate their player-row source, so hidden pages cannot demand or restart history acquisition. Existing two-read concurrency, five-second history publication, queue/memory bounds and manual transaction preflights remain in effect.


## Welcome readiness and Background sync flush isolation — 2026-11-15

`server.R` now evaluates `startup_primary_ready` and `startup_stage` from the
existing Today team/market resource projections on both Welcome (`login`) and
Today. Previously Welcome unconditionally returned false and continuously
showed “Loading today's market…”, including after successful data retrieval.
The notice now clears when both primary results settle, and actual partial/
failed results retain their existing error/retry behavior. Other page gates,
context changes and Today’s settled-context latch remain unchanged. This reuses
shared database-backed observations and does not acquire a second copy.

The local `authorize()` helper inside `fm_worker_session()` starts its existing
async worker RPC and returns `invisible(NULL)`. Its callers are observers;
returning the promise made Shiny wait for credential renewal/settings writes
before flushing unrelated UI. Acknowledgement/error callbacks still update
policy and feedback, with the existing account and generation guards. This
restores rendering/navigation while a request is pending rather than treating
an unacknowledged write as successful. No source acquisition or refresh cadence
is changed. Test fixtures block live I/O and retain original persisted-source
freshness semantics. See `test_welcome_primary_loading.R`,
`test_worker_renewal_flush.R` and `test_startup_admin_browser_app.R` / `.cjs`.

## Browser favicon — 2026-11-23

The shared document head in `ui.R` declares `www/favicon.svg` and a
`www/favicon.ico` fallback (16, 32 and 48 px). The static square artwork adapts
the existing field-and-radar mark with thicker lines and a dark green backdrop
for small tabs in either browser theme. Relative asset URLs preserve deployment
subpaths; the version query permits future cache invalidation. Both files ship
as public static assets, without account data, scripting or external services.
This is branding only and adds no feature or Welcome inventory entry.
