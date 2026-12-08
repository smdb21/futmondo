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

### Contabo rehearsal performed on 2026-12-08

The verified destination was `ligaradar_rehearsal` on PostgreSQL 18.7. Production continued using Supabase PostgreSQL 17.6. The source connection used the five server-side SUPABASE_DB settings and the Supabase CA. The destination connection used the LIGARADAR_POSTGRESDB credentials and the owner's public certificate. Both external connections used full certificate and hostname verification.

For the final copy, repeat these details established during the rehearsal.

1. Use a compatible PostgreSQL client. Version 18.7 exported one consistent custom-format archive with schema filters for `public`, `retired_features` and `supabase_migrations`. Encrypt the archive and verify its checksum before restore. The schema filters omit database-wide event triggers even when the trigger function belongs to a selected schema.
2. Create a clean UTF-8 database from template0 with ICU locale `en-US` and the source's equivalent libc locale. Restrict database connections before opening it. Restore the complete archive, including post-data constraints and indexes. The pick tables have circular foreign keys. Loading their table data into a database with constraints already installed requires different handling.
3. Resolve role names before applying ACLs and default privileges. The rehearsal mapped object owner `postgres` to the target database owner. The `anon`, `authenticated`, `service_role` and `supabase_admin` privilege references mapped to four rehearsal-specific NOLOGIN roles. The service role retained its RLS bypass for authenticated server operations. Review the production equivalents before cutover. Reuse the empty template's public schema and preserve its database-owner semantics.
4. Restore the source definition of the `ensure_rls` event trigger on new public tables. Install the two source notification functions in the extensions schema and recreate their event triggers, `pgrst_ddl_watch` and `pgrst_drop_watch`. Verify automatic RLS with transactional DDL and verify delivery of the schema reload notification on both create and drop.
5. Compare each table and sequence with the exported archive. The rehearsal accumulated SHA-256 digests of PostgreSQL text COPY rows modulo 2^256, including the COPY escaping, null markers and terminating newline, and compared row counts independently. This preserves duplicate multiplicity and tolerates differences in physical row order. The destination computed the equivalent fingerprints in a read-only repeatable-read transaction. Check sequence values and called flags separately.
6. Keep the live PostgREST gateway, server JWT, app and worker switch, and final write pause as cutover steps. A temporary local PostgREST service verified the restored database. Supabase platform GraphQL hooks, Auth, Storage, Vault and Realtime infrastructure were outside the application snapshot. The source Realtime publication includes `public.futmondo_players`. Confirm any consumers before retiring that publication.

See [the rehearsal evidence](data_review_results.md#contabo-restore-rehearsal--2026-12-08) for counts, behavioral checks and operational limits.

## Production on Contabo · 2026-12-08

The owner approved the production cutover and explicitly declined backups. No recurring backup or off-host destination was configured. Supabase retains the original database as of the write pause. Recovery after new Contabo writes requires reconciling those writes and any external action outcomes before redirecting clients. The frozen source cannot recover subsequent history by itself.

Production now uses the `ligaradar` PostgreSQL database, ICU locale `en-US`, and the private `http://ligaradar-prod-rest:8080/rest/v1/` endpoint. The original empty target used a different locale and was preserved as `ligaradar_initial_empty`. The isolated rehearsal remains in `ligaradar_rehearsal`. Copy and restoration covered the application schemas and migration history described above.

The production JWT maps to the NOLOGIN `lr_prod_service_role` through the separate NOINHERIT `lr_prod_authenticator`. The gateway commits application transactions, verifies the PostgreSQL server identity and exposes its HTTP listener only on the Docker network. The database certificate expires December 8, 2027 at 21:24 UTC and the initial service token expires that day at 23:19 UTC. Renew the certificate and update the gateway trust material before expiry. Issue the replacement server token and reload the app and worker with the new value. Keep the production and rehearsal credentials separate.
