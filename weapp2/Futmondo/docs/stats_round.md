# Ronda de estadísticas · Stats Round

Open **Games → Stats Round**. The amber summary uses the same labelled rows as the other games. Activation, the next round, local kickoff and countdown come first, followed by the scoring category and acknowledged picks out of the required total. A paused game still shows an already published upcoming round. A countdown runs in the browser. When the verified calendar ends, the summary says there is no upcoming round. An incomplete calendar leaves the kickoff unconfirmed.

The league administrator enables the game and sets the number of players per manager, initially four. The next verified future round opens automatically with a frozen player pool, category and pick count. Changes to the count apply to the next unopened round. Deactivation pauses new rounds, and an already open round finishes normally. The cycle resumes at its next category after reactivation. In the game menu, **Configuration** opens the activation switch and the **Players per manager** field, including while the game is inactive. The database checks the league administrator’s role when reading and saving these settings.

| Round in the cycle | Scoring |
|---|---|
| 1 | 1 per goal |
| 2 | 1 per assist |
| 3 | 4 per own goal, 3 per straight red, 3 per penalty conceded, 2 per missed penalty and 1 per yellow |
| 4 | 1 per goal, assist, yellow card or red card |

Use the map, club filter, primary position or player search to choose from the championship. Several managers can pick the same player. **Save and lock** shows how many players will be added. Each saved pick is permanent for the round. A manager may return before first kickoff to fill any remaining slots.

Filling every slot reveals other managers’ saved choices, including partial entries. Refresh shows additional saves. The first kickoff closes selection and reveals all saved entries to league members. A manager who saves two of four players earns the points from those two players. The results show each contribution and the entry total. Season standings accumulate scored entries, mark unresolved entries as pending, and share ranks for equal scores.

In round three the defender earns three points for conceding a penalty even if the taker misses. The taker earns two points for the miss. Two yellows leading to a dismissal earn two points. An own goal, a straight red, three yellows, a penalty conceded and a missed penalty add up to 15 points.

## Storage and acquisition

The server-only `stat_change` RPC verifies membership and league administration for settings. Pick saves lock the round, check database time and frozen eligibility, and insert distinct player IDs under a compound primary key. Retrying an acknowledged addition is idempotent. An uncertain response prompts a readback. The server checks reveal eligibility in `stat_read` before returning other managers’ player identities. Its menu response contains the current manager’s count. Standings return aggregated scores. Browsing and saving use the database.

Opening the game reads `stat_read` for the signed-in account, selected championship and season. An existing member can see the summary and their saved permissions before the independent Pick of the Round visit finishes. When a first visit establishes membership or designates an administrator, Stats Round rechecks the earlier denial or member role. Leaving the game or switching leagues clears the previous state and discards late responses.

The desktop menu stays above the selected section. On phones, **Game menu** returns from a section to the summary and tiles. Each game read includes the summary and role, so returning to the menu can reuse the current response. An explicit refresh reads the latest state.

The existing match-detail worker calls `stat_sync` with its verified championship, source competition, season and scoring context. Publication uses the saved fixture calendar, championship player catalog and club directory. The frozen pool retains IDs, names, club and primary role, the catalog observation time and the calendar observation time. Fixture rescheduling updates the expected matches and cutoff. A closed round stays closed.

The authenticated match read is `POST /2/match/fetchmatch` with `query.matchId`. The official client and the local capture identify `answer.match.{h,a}.ps[]`, player identity at `p._id`, participation at `s.st`, and counts at `s.data.{goals,goal_assist,yellow_card,red_card}`. For missed penalties, the official client exposes `penalty_missed` and the captured match supplies `att_pen_miss`. Use the official field when present, otherwise the captured field. The weighted round uses `own_goals` and `penalty_conceded` from the same player. Futmondo’s scoring code suppresses the direct-red award for a second-yellow dismissal. LigaRadar counts both yellows once when the provider marks `second_yellow`, including sheets that already include it in `yellow_card`. A sheet reporting two yellows and a red without a separate second-yellow field also counts as two yellows. Four-count legacy observations stay pending for worker recovery. The capture includes 45 rows with explicit counts and eight non-called rows. Unused substitutes can have reported statistics.

`stat_match_counts()` reads both source lineups, including bench bookings, and retains missing event counts. Each final report requires identifiable players on both sides and eleven starters per side. A non-called player with no events and a player absent from a full final match sheet contribute zero to that fixture. Unknown participation or incomplete sides require recovery. A missing category count stays pending for the affected player. PostgreSQL stores the match observation, source timestamp when supplied, finality, completeness, and counts. A later official match report saved from the Lineup match card updates the same score in its existing database write. It applies newer corrections and sums across all expected matches, including delayed fixtures. No player scores are copied per manager.

`stat_worker_calendar()` uses the existing factual match lane. Unresolved fixtures with saved picks can re-enter its six-request batch after leaving the rolling lineup window. A failed projection write remains eligible for replay from the durable worker snapshot. The browser map and position filters operate locally. [Match source contract](lineup_module.md#player-rows-in-live-and-finished-matches--2026-11-28) · [Official client](https://app.futmondo.com/main.dart.js)
