# League restarts within a football season

After the Futmondo administrator resets manager points and money, a LigaRadar administrator selects the championship and opens **Admin → League restart**. Enter the actual reset time in UTC and the first official round that scores for managers in the new period. Enter the opening cash per team only when the same allocation is known for every team. Review the championship, time, round and amount before confirming. Register each subsequent restart the same way. This action records the event in LigaRadar. The administrator performs the championship reset separately in Futmondo.

For example, if a reset takes effect at noon between rounds 19 and 20, enter noon in UTC and round 20. A transfer at exactly noon belongs to the new period. A transfer at 11:59 belongs to the previous period even if it first appears in a later sync. Round-only manager scores use the selected first round, including when the administrator restarts during a round. The source supplies a single manager score per round. Player scores, appearances, prices and the official football calendar continue under the same source season and scoring system.

## Stored history and balances

`league_play_periods` has one row per championship, source season and effective instant. `first_round` records the official round number, `opening_cash` the optional common allocation in euros and `registered_at` the confirmation time. The application role can insert and read markers. Repeating an identical confirmation is safe. A conflicting round or opening amount for the same instant fails verification. With no markers, all records belong to the original period.

For transfers and money movements, the period runs from the effective instant up to the next restart. Team standings and cash observations use the original observation instant, with recording time as the fallback for older rows lacking an observation time. Daily standings select the last eligible observation per team and UTC day. Registering a restart writes one marker and preserves existing facts. To identify the period of every stored transfer, including the original period with a null start, use this read-only query.

```sql
SELECT t.id, t.transaction_date, p.effective_at AS period_start
FROM public.market_transactions AS t
LEFT JOIN LATERAL (
    SELECT effective_at
    FROM public.league_play_periods
    WHERE championship_id = t.championship_id
      AND season = t.season
      AND effective_at <= t.transaction_date
    ORDER BY effective_at DESC
    LIMIT 1
) AS p ON true;
```

The active cash ledger uses an observed team-specific opening allocation first, then the confirmed common allocation if supplied. Without either, opening cash is unknown. A dated payment that Futmondo actually made in the new period counts on its payment date.

## Viewing a previous period

After the first registered restart, league members can use **Season period** on any of these four pages. The choice follows the member between pages for that league in the current session. Choose **Current period** to return to play. Dates appear in the account timezone.

| Page | What the selected period shows |
| --- | --- |
| Standings | The dated team standings and the winner or joint leaders of the last complete saved classification. Official positions take precedence. When positions are missing, points determine rank and squad value breaks a points tie. Incomplete standings or missing values needed to break a first-place tie leave the winner unconfirmed. |
| Rivals | Each team’s last recorded cash balance and observation time, recorded purchases and sales, and the saved ledger’s estimated balance and points, position, Best XI and MVP rewards. Cash and estimates have separate timestamps. |
| My Team | The most recent saved squad for the member’s account within the period, with player names, values and the observation time. The read uses both complete lineup snapshots and the worker’s own-team roster history. |
| League transfers | Transfers ordered by transaction time, newest first, in pages of 25. A missing buyer or seller identifies the Futmondo market. |

`league_archive_server()` resolves the registered period in the authenticated championship and source season. `archive_read()` loads the visible page from the database. The server-only `league_period_results()` reader verifies the closing marker, resolves its immediate predecessor, selects standings observed within those boundaries, and aggregates recorded transfers. Historical standings retain team names from new directory observations. Older observations use the known directory name or team ID. A historical financial manifest supplies the original account team and scoring context, including when those changed at the restart. Each view identifies unavailable evidence. Individual player history continues across the full football season.

## Reads and rollout

Apply the restart registry migration and then `scripts/migrations/20261129142512_league_period_standings.sql` before deploying the app and factual worker. The archive migration adds a nullable historical team name and a restricted standings reader. Existing facts can be read immediately. The browser reads the registry alongside its existing database snapshot poll, in batches of up to 100 markers. Short-lived checks reuse each lookup for 30 seconds in the app and 15 seconds in the worker. Historical Refresh reloads the selected archive from the database. The worker stores the verified own-team roster from the existing acquisition with its observation time, account, championship, competition and source season. Transfer baselines and calculated financial snapshots use period-specific durable identities.
