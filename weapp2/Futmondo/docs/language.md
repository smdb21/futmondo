# LigaRadar display languages

The top bar has an EN or ES button beside the LigaRadar title and the signed-in notification bell. It opens the English and Español (España) choices before and after login. Dialogs use a synchronized copy so a language change can be made inside an open form. The options support touch, Tab, arrow keys, and Escape. The initial language is English. Choosing Español (España) stores the preference in the browser. Each open tab has its own active language. Changing it does not send a Shiny input, reload the page, or call the worker. It updates labels on the existing controls, so the selection, focus, draft amounts, and pending manual-action state belong to the same form.

## Writing messages

Use `www/messages.json` for both languages. Every key has an `en` and an `es-ES` string with the same named placeholders. A transaction confirmation, a validation message and a statistic each get a key that describes their meaning. Team and player names are opaque arguments. They can contain punctuation, markup-like text, or literal braces.

In R, `fm_msg("offer.accept", team = team, amount = fm_money_arg(price))` returns a marked HTML span with a readable English fallback. `fm_message_text()` renders one complete message in a specified language. `fm_count_msg()` selects a zero, singular or plural key at the call site. Add each form the underlying data can produce. Keep amounts, dates and numbers typed until display time. Pass the selected display zone to `fm_date_arg()` or use its session-aware default. Render date-only observations as civil dates. Missing values and zero have separate representations.

In JavaScript, `fmLanguage.bind(element, key, args)` associates a label with its source values. `fmLanguage.message()` produces a complete string and `fmLanguage.argument()` formats a typed argument. Use text nodes for names and user data. Table sorting and select values retain the underlying numbers and identifiers. Mark contextual titles, placeholders and accessibility labels with their own catalogue keys.

## Presentation inventory

| Surface | Presentation paths |
| --- | --- |
| Public and signed-in shell | Login, feature descriptions, authentication and access feedback, sidebar, Home, accounts, league and time zone controls |
| Market, squad and player cards | Filters, positions, table headings, offer editors and premiums, listing previews, confirmation and rejection dialogs, clause scheduling and saved outcomes |
| Football and financial analysis | Standings, lineup states, goalkeeper and match statistics, award plurals, plot axes and hover labels, balance explanations and reconciliation notes |
| Runtime components | Shiny notifications and disclosures, selectize options, Reactable controls, modals, loading states and Plotly figures |
| Saved and official data | Worker feedback and historical public error references, scheduled clause status, Futmondo announcement templates and optional offer amounts |

`fm_static_labels()` annotates the app-authored shell. Dynamic player and team fields should be marked at their display sites. `fm_known_message()` supports existing app-authored strings at explicit presentation boundaries. The client observes inserted UI nodes and caches formatters. It updates mounted table cells, titles and visible chart traces using their original values. An unfamiliar saved string retains its original text. The catalogue and language choice require no database migration.

The official client looks up `text.notification.<type>.<action>` and uses the points namespace for round notifications. Its template arguments include the actor, the direct object's name, the championship and the optional amount. The notification parser now retains the amount when supplied. A saved notification without that field cannot establish a price. For the removal announcement, both official locale files contain Spanish, so LigaRadar labels the original language. Reviewed 28 November 2026. [Official client](https://app.futmondo.com/main.dart.js) · [English resources](https://app.futmondo.com/assets/assets/translations/en.json) · [Spanish resources](https://app.futmondo.com/assets/assets/translations/es.json)

## Verification

Run `Rscript test/test_language_catalogue.R`, `node test/test_language_client.cjs` and `Rscript test/test_shiny_simulation.R`. The catalogue check renders both versions of every entry, checks placeholder identity and exercises generated counts, signed balances, missing values and opaque names. The R syntax-tree check and JavaScript source check flag direct unregistered presentation literals in supported UI calls. Runtime text passed through variables, custom widgets or new third-party output still requires a screen or fixture check.

For the browser test, run `Rscript test/test_browser_app.R` and `Rscript test/test_player_offer_browser.R --language` in separate processes, then `node test/test_language_browser.cjs`. Both fixtures use synthetic data. The test accepts `FUTMONDO_PLAYWRIGHT` and `FUTMONDO_TEST_CHROMIUM` for an existing Playwright installation and Chromium executable. It checks isolated sessions at 1440 and 360 pixels, screen overflow, a live purchase draft, signed-in navigation and counters for source reads and submissions. Start a fresh purchase fixture for each test run.

## Player tables and filters

A styled Reactable header keeps its explicit translation even when the column also sets a header class. Recent-round average, value, clause and trend headings each have a complete singular and plural message. The sort button and column filter use the same translated column label. Changing language edits those labels in place.

Selectize retains the original IDs for clubs, player positions and fantasy owners. Its reserved options can be found by typing their English or Spanish label. Real clubs and fantasy owners keep their supplied names, including a club called “All clubs” or an owner called “Free agents”. Run `Rscript test/test_player_table_sticky_browser.R --language` and then `node test/test_player_table_language.cjs` to exercise the populated table at phone and desktop sizes. The standard bilingual browser test also checks that every line of the Spanish round awards link fits inside the sidebar.

## Rival history and pagination

The awards page has its own heading key, independent of the sidebar link. The two rival detail tabs keep stable history and roster values. `rivals_bonus_message()` uses the reward kind, round, settlement, points, position and inclusion status from the ledger to build the display label. Unknown free-text concepts and supplied player names remain literal. Translation uses the stored rows, including older ledgers, without recalculating balances.

Reactable's row count and page-size control use the shared browser catalogue. Updating the text around the existing select preserves the chosen size and page. The page summary also responds when React updates its text node. Run `Rscript test/test_rival_summary_browser_app.R --language` and then `node test/test_rival_history_language.cjs` to check the populated Spanish and English history on desktop and mobile.

## League refresh failure notification (2026-12-02)

The rejected-request message from `fm_worker_refresh_league()` is registered as `worker.update_queue_failed`. Both the default notification and server feedback already pass through `fm_known_message()`, so the shared catalogue now supplies English and Spanish (Spain) without changing queue behavior. The separate unsuccessful queue-result message retains its existing key.
