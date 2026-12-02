const assert = require('node:assert/strict');
const fs = require('node:fs');
const {PGlite} = require('@electric-sql/pglite');

(async () => {
  const db = new PGlite();
  const checks = async () => (await db.query(`select championship_id, competition_id, season, scoring_version,
    player_id, result_status, point_count from player_round_dataset where row_kind='check'
    order by championship_id, competition_id, season, scoring_version, player_id`)).rows;
  try {
    await db.exec('create role anon; create role authenticated; create role service_role bypassrls;');
    await db.exec(fs.readFileSync('scripts/schema.sql', 'utf8'));
    assert.deepEqual(await checks(), []);
    const scopes = [['a','c','25','s'], ['a','c','25','t'], ['a','c','26','s'], ['a','d','25','s'], ['b','c','25','s']];
    for (const scope of scopes) {
      await db.query(`insert into player_round_history_checks
        (championship_id,competition_id,season,scoring_version,player_id,checked_at,result_status,point_count)
        values ($1,$2,$3,$4,'p','2026-01-02','empty',0), ($1,$2,$3,$4,'p','2026-01-01','scores',3),
               ($1,$2,$3,$4,'q','2026-01-01','scores',2)`, scope);
    }
    const expected = scopes.flatMap(([championship_id, competition_id, season, scoring_version]) =>
      [['p','empty',0], ['q','scores',2]].map(([player_id,result_status,point_count]) =>
        ({championship_id,competition_id,season,scoring_version,player_id,result_status,point_count})));
    assert.deepEqual(await checks(), expected);
    await db.exec(fs.readFileSync('scripts/migrations/20261202162115_latest_player_round_checks.sql', 'utf8'));
    await db.exec('set role service_role');
    assert.deepEqual(await checks(), expected);
    await db.exec('set role authenticated');
    await assert.rejects(checks(), /permission denied/);
    console.log('PASS latest and empty checks, delayed revisions, scope boundaries, fresh setup, migration and access.');
  } finally { await db.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
