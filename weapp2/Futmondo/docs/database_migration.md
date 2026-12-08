# Database migration and rollback

The app's factual redesign does not require deleting historical data. New installations use `scripts/schema.sql`. The two forward migrations below target an existing database with the earlier history migrations already applied.

## Existing installation

1. Back up the database and record the deployed schema/application version.
2. Rehearse `scripts/migrations/20261027034734_factual_history_indexes.sql` in an isolated or staging database. It adds query indexes and explicit server-only grants without rewriting records or unknown timestamps.
3. Deploy and verify the factual application. Check representative player cards, histories, league switching, and manual transaction preflights.
4. Apply `scripts/migrations/20261027034735_retire_prediction_automation.sql` only after no retained application code needs those objects.

Retirement drops the obsolete automation RPCs and moves feature tables into `retired_features`. It revokes schema/table/sequence access from API roles, including the service role. Existing feature records remain available to the database owner for audit. Factual histories, transaction rows, catalog identities, and source timestamps remain in place.

Retirement refuses to overwrite a pre-existing archived table of the same name. Both migrations are repeatable. Already-applied historical migration files remain immutable records; do not rerun them after retirement.

## Rollback

Each migration is transactional. An error rolls back its operations. Before applying, rehearse the statements with `ROLLBACK` replacing the final `COMMIT`; the isolated test exercises this path.

After a successful commit, restore a compatible factual application revision if a UI regression occurs. Additive indexes can remain. Retired tables are recoverable by the database owner from the archive or backup, but restoring their public schema access or executable RPCs would reactivate excluded features and is not the application rollback path.

If factual data reconciliation fails, stop the rollout and restore the reviewed database backup using the hosting backup mechanism. Do not reset all tables or manufacture missing season/time context to force validation through.

## Verification and production state

`node test/test_factual_schema.cjs` exercises both new and existing schemas, repeatability, source-time preservation, access restrictions, and pre-commit rollback in isolated PostgreSQL. This does not substitute for a production backup or establish production concurrency characteristics.

Both production migrations were applied and verified on 2026-10-27 UTC at the user’s request. Supabase recorded versions `20261027071111` and `20261027071142`; application deployment remains pending. See [production rollout evidence](production_migration_20261027.md) for unchanged-row checksums, privileges, migration history, and remaining hosted checks.

## Moving the live Supabase database to Dokploy

1. **Establish both SQL connections.** From the private deployment network, connect with the five server-side settings named `LIGARADAR_POSTGRESDB_HOST`, `LIGARADAR_POSTGRESDB_PORT`, `LIGARADAR_POSTGRESDB_DBNAME`, `LIGARADAR_POSTGRESDB_USER` and `LIGARADAR_POSTGRESDB_PASSWORD`. Verify the expected user and database, server major version, TLS status and destination contents in a read-only transaction. Obtain a direct or session-mode SQL connection to the Supabase source for export. The application's REST key alone cannot produce a PostgreSQL dump.
2. **Prepare the restore.** Inventory application-owned schemas (including applicable archives), extensions, role memberships, ownership, grants, RLS policies, sequences and security-definer functions from the live source. Record the applied migration history. Check version compatibility and free space for the dump, restored tables and indexes. Prepare required extensions and equivalent least-privilege roles, including names referenced by grants. Identify provider-managed dependencies explicitly. Take a consistent custom-format pg_dump of the inventoried application objects and data. Store it encrypted with restricted access.
3. **Rehearse in a separate database.** Restore with pg_restore configured to stop on the first error. Preserve reviewed ownership and permissions. Keep the rehearsal worker disconnected from Futmondo. Compare the source and restore against the same snapshot, including per-table counts, key history totals, sequence state, job states and worker checkpoints. Preserve encryption keys through the server secret store so remembered sessions and worker records remain decryptable.
4. **Verify the private REST service.** Provide the existing `/rest/v1` route and a destination-issued server token compatible with PostgREST role selection. The Python worker sends the configured key as both `apikey` and `Authorization: Bearer`. Exercise Shiny and worker reads, pagination, an upsert and representative RPCs against isolated synthetic records. Check isolation across two accounts and rejection of unauthenticated requests. Confirm both clients reuse persisted results after restart. Restore an encrypted off-host backup to a separate database.
5. **Switch once.** Inventory every writer, including interactive sessions and scheduled actions. Pause dispatch, drain active writes and reconcile uncertain external submissions. Capture the final source dump and validation totals while writers are stopped. Restore to a clean destination, verify parity, switch the REST endpoint and credential for every service together, and verify reads before reopening writes. Resume workers from their saved checkpoints. Check for duplicate or missed jobs, successful writes, REST errors and latency.
6. **Keep a recovery path.** Keep the source intact with writers disabled through acceptance. Before the first destination write, clients can return directly to the source. After that point, stop writes and reconcile destination changes and external action outcomes before switching back. Record the restore result and cutover time in the review log.
