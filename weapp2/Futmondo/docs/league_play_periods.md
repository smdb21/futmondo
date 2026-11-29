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

The active cash ledger uses an observed team-specific opening allocation first, then the confirmed common allocation if supplied. Without either, opening cash is unknown. Public transfers, manager points and reward estimates use the current period. A dated payment that Futmondo actually made in the new period counts on its payment date. The current standings and ledger show the active period. Earlier periods remain available in the database.

## Reads and rollout

Apply `scripts/migrations/20261129090009_league_play_periods.sql` before deploying the app and factual worker. Existing installations need no backfill. The browser reads the latest marker alongside its existing database snapshot poll and before reading period-sensitive database history. The worker reads it when claiming league work. Short-lived checks reuse each lookup for 30 seconds in the app and 15 seconds in the worker. The existing worker cadence supplies replacement snapshots after a restart. Transfer baselines and calculated financial snapshots use period-specific durable identities. Individual player records retain their existing keys.
