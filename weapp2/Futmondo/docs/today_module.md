# Today's market

Today's market displays observed cash and current market listings. League transfers has its own sidebar entry and Home shortcut. It shares the same resource observations as the corresponding detailed screens.

The page heading and Current balance card share a horizontal inset. The balance card has its own interior padding, including while the balance is loading or unavailable. The latest-round average control follows the [shared Players table layout](players_table_module.md#latest-round-average-control).

The view contains no generated buy/sell advice, target bids, predicted points, or model scores. Missing financial evidence is shown as unavailable rather than replaced with guessed amounts. Manual actions remain in their explicit player/market controls.

`today_UI(id)` creates the namespaced screen. `today_Server()` consumes reactive login, league/team context and refresh state. Hidden views must not start unrelated collection work.

The application server passes `primary_sources` to `today_Server(..., primary_sources=NULL)`: `{team_state,market_state,retry_team,retry_market}`. The first two are reactive resource-state functions; the last two retry only the corresponding read. Today and the global round banner therefore use the exact same account/league/team data and pending request. The optional argument defaults to standalone module-owned reads for isolated consumers/tests. Global and confirmed-market refreshes invalidate the shared states; one active-session 60-second version refresh serves both primary fields and the banner.

Banner display finances use team information plus normalized own outgoing bids from these states, independently of full acquisition capacity. Missing held funds or market evidence leaves the projected balance unknown. These display calculations never replace the final manual-action preflight.


Initial primary-settled state is latched per account/league/team, so login-time coach confirmation refreshes team/staff/balance without suspending player-table enrichment or reopening startup UI. The coach preference and status appear on Lineup. See [coach and round awards](coach_and_round_awards.md).

## Market presentation (2026-11-01)

The page heading is **Today's market**. As of 2026-11-15, the introductory information icon and its market/balances/transfers tooltip are omitted at the owner’s request. Its market table starts with **Free Agents Only** checked. This is a table-specific initial setting; users can uncheck it or use Clear Filters to see owned listings too. The navigation label is **Today's market**. The team page appears in navigation as **My team**. No retrieval, financial calculation, action or refresh behavior changed.

The **Current balance** card uses the active theme's text color. On 2026-11-25, **Team value** moved to My Team, which reuses the same team information for its [value and daily trend card](players_in_teams_module.md#team-value-and-daily-trend--2026-11-25).

## League transfers (2026-11-29)

`league_transfers_UI(id)` and `league_transfers_Server()` display the selected league’s saved pressroom history on the independent `league_transfers` page. Opening the page reads the history without waiting for the market or balance to load. The table orders completed transfers newest first and paginates the full result. Dates use the account’s display timezone. The coverage disclosure flags partial history.

Each row shows the player, price, buyer, seller and transfer type. The league directory supplies team names, with captured names as fallback. Historical club metadata supplies the crest. Rows missing club metadata can reuse the shared market observation. New method evidence from the same account, league and team’s rival ledger updates the rows without rereading history. System counterparties are labeled LigaRadar. The page does not initiate a finance calculation.

All six League transfers column headings, sort controls and the five transfer-type labels follow the selected language. Player and team names retain their source text. Price uses the numeric amount for sorting and the shared currency formatter for display. A zero amount displays as zero. Missing prices appear blank and sort last in both directions. Switching languages retains the current sort and pagination.

Date compares the complete source instant in either direction. This distinguishes transfers across years, within the same displayed minute and through repeated daylight-saving hours. Unknown dates sort last. Name compares player names independently of the crest rendered beside them.
