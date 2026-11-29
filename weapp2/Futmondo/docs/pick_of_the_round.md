# Pick of the Round

From the signed-in Welcome page, open **Games** and choose **Pick of the Round**. The game tile shows the current round and entry status on desktop.

The game opens on a five-tile menu. **Season standings** shows the league table. **Make picks** opens the selected round’s entry form. **Other managers’ picks** shows the reveal deadline for an open round and the saved entries and results for a closed round. **Configuration** opens league settings and round setup for league game admins. Other managers see a locked, disabled tile. **Instructions** explains how to submit picks, the deadline, the reveal and scoring in four short steps. **Game menu** returns to the five choices.

The game tile, the open game and its surrounding navigation use lavender text in the dark theme and deep purple text in the light theme. Game tiles and pages share the game identifier in `data-fm-game` so the directory and the selected game use the same color.

League admins set **Players per manager**, initially one. In each upcoming round they can inherit that value or override it. They choose real clubs, exclude individual players, preview the exact pool and publish. **Copy last round** copies the previous published round’s clubs, exclusions and explicit override. An inherited count follows the current league default. Missing clubs and exclusions are identified when copying. Players may appear in several managers’ entries.

## Clubs and player exclusions

Round setup joins the saved championship player catalog to Futmondo’s saved club directory by `teamId`. The directory provides the selectable clubs’ names. A player assigned to a club outside this championship stays in the source catalog and is ineligible for a new round here. The directory comes from the existing worker request to `POST /1/league/championshipteams` with `query.championshipId`. Each object in `answer[]` supplies the club’s `id` and `name`. [Club directory contract](har_api_reference.md#2-post-1leaguechampionshipteams)

**Exclude players** lists players from the currently selected eligible clubs. Removing a club immediately removes its players from the list and clears their exclusions. Adding it back makes its players available again. Draft saves, publication and **Copy last round** intersect exclusions with the current club selection. Published rounds keep their frozen player pools.

## Map and player selection

**Make picks** opens with Spain’s club map expanded whenever the eligible pool contains a mapped club. A crest filters the pool to one club. A numbered marker opens the eligible clubs in that metropolitan area. Madrid includes Getafe and Leganés when eligible. Nearby cities keep separate markers, with short leader lines where markers would overlap on a phone. The club menu also includes clubs outside the map. The map includes the Balearic Islands and a Canary Islands inset. Its bundled outline is simplified from [Natural Earth’s public-domain boundaries](https://www.naturalearthdata.com/downloads/50m-cultural-vectors/50m-admin-0-countries-2/). [LaLiga club directory](https://www.laliga.com/en-GB/laliga-easports/clubs)

The club and primary-position filters intersect. Both operate on the published pool already in the browser. Selected players remain visible across filter changes. Each pick shows its club crest, primary role and a saved or unsaved indicator. The entry shows the pick count and save state. When editing a saved entry, expand **Saved entry** to compare with the recorded players. In a distinct-position round a check marks each occupied role. The number required for that round still governs submission.

Publication stores the primary role and the club logo with each eligible player in the existing round JSON. For older pools missing these fields, the display reuses the saved championship catalog. It matches roles by player ID and crests by the frozen club ID, using the existing club badge-name lookup as a fallback. Catalog enrichment affects display and filtering only. The published eligibility, saved IDs and position rule stay authoritative. An unresolved role is labelled in both languages and is available under **All positions**. Player choices, admin exclusions and previews, stored selections and revealed results share the same crest and role presentation.

## Different positions

In **League settings and admins**, enable **Require a different primary position for every pick** and save the league default. Each new publication freezes the current rule along with the player pool and count. Existing published rounds retain their rules. The draft preview shows how many of goalkeeper (GK), defender (DEF), midfielder (MID) and forward (FWD) are represented after exclusions. To publish, the pool must contain enough distinct positions and every eligible player must have a verified primary role. For example, a three-pick round can use GK, DEF and FWD, or any other three different positions.

The picker labels each eligible player with their frozen primary position. Secondary roles do not change a player's category. A repeated position disables **Save entry**. The database independently checks the submitted player IDs against their frozen positions on every entry and replacement. With the switch off, any combination of eligible players is allowed.

## Enrollment and permissions

Opening a verified fantasy league records the signed-in account’s first LigaRadar visit. Historic team creation and the overwritable last-league preference cannot establish who first used LigaRadar. Existing leagues therefore use the first verified post-migration visit. League settings and role grants are serialized per championship. Admins can appoint and remove other verified visitors. The last active admin must appoint a successor before stepping down. If every admin loses verified championship membership, the next verified visitor takes over. Game roles persist across seasons and give no site-wide administration privileges.

## Source and storage

The factual worker’s championship catalog already calls `POST /5/league/championshipplayers` with the fantasy championship ID. Its `answer.players[]` array has the source player ID, name and real club `teamId`. The captured catalog had 511 rows and a club ID on every row. The parser stamps complete coverage when it retained every source row with a usable name, unique player ID and club ID. Older snapshots without this evidence become eligible on the next successful normal catalog acquisition. The fixture calendar supplies the first kickoff with verified complete dates, championship, source competition and season. Publication rechecks source freshness and persists the exact preview, source observation time, deadline and required count. Browsing and saving game entries use LigaRadar data. [Catalog contract](har_api_reference.md#23-post-5leaguechampionshipplayers) · [Fixture calendar](lineup_module.md#source-and-payload)

The migration adds server-only `pick_leagues`, `pick_members`, `pick_rounds` and `pick_entries` with RLS. `pick_change` takes the authenticated actor, championship, season, action and action data. It checks verified membership and permissions, serializes changes under the league row lock, and validates the revision before changing a stored draft or entry. An entry is one array of distinct eligible player IDs. Replacements happen in one transaction and the database clock governs acceptance. A failed or uncertain acknowledgement leaves the manager able to reload the recorded entry.

`pick_read` takes actor, championship, season, optional round and the compact-summary flag `p_home`. The Games grid reads one round and the manager’s entry. The game page returns season round metadata, the selected pool, members, the actor’s selected entry and revealed entries. An admin cannot read another manager’s entry through the game before the frozen cutoff. The score query looks up each distinct revealed round/player once against the existing latest-score view using the frozen competition and scoring version. No separate score cache or copy of season totals is needed.

## Results

Each submitted entry earns the sum of its selected players’ reported points. Zero and negative scores count. Missing picks add nothing. A missing player score keeps the entry total pending. Season standings show the sum of fully scored entries and mark pending or open results provisional. An entrant with only unresolved totals has no numeric subtotal. A closed round with numeric totals and no explicitly provisional scores settles the game, with all highest-scoring entries sharing the win. This is the side competition’s settlement rule. Original player-score finality metadata is preserved. Source corrections flow through to both result tables. Earlier and later fixture groups in the same round share one frozen cutoff.

`picks_Server()` supplies the Games tile status and the page refresh action. The picker, preview, club exclusions and progress count operate locally. The open page waits for the cutoff with a session-owned timer and adopts new calendar observations to reread revealed scores. The game reload action runs a bounded asynchronous database request. Changing a pick does not change the manager’s official lineup, points, balance or transactions.
