const assert = require('node:assert/strict');
const fs = require('node:fs');
const {PGlite} = require((process.env.FUTMONDO_TEST_NODE_MODULES || '/tmp/futmondo-review-tools/node_modules') + '/@electric-sql/pglite');
const migration = fs.readFileSync('scripts/migrations/20261129060657_launch_season_history.sql','utf8');

async function main() {
  const db = new PGlite();
  try {
    await db.exec('CREATE ROLE anon; CREATE ROLE authenticated; CREATE ROLE service_role BYPASSRLS;');
    await db.exec(fs.readFileSync('scripts/schema.sql','utf8'));
    const row = {player_id:'p',championship_id:'g',competition_id:'league',round:14,source_round_key:'number:14',
      scoring_version:'rules',score_status:'final',observed_at:'2026-11-28T12:00:00Z',points:-2};
    const write = value => db.query('SELECT public.match_history_write($1::jsonb)',[JSON.stringify(value)]);
    await write(row);
    await write({...row,season:'unknown',observed_at:'2026-11-28T13:00:00Z',points:0});
    await write({...row,season:'older'});
    assert.deepEqual((await db.query('SELECT DISTINCT season FROM match_history_entities ORDER BY season')).rows.map(x=>x.season),
      ['2025-2026','older']);
    // Seed the pre-migration representation directly. Its first observation
    // duplicates a saved fact and its second observation is a distinct revision.
    await db.exec(`ALTER TABLE match_history_entities DISABLE TRIGGER fill_record_season;
      INSERT INTO match_history_entities(player_id,championship_id,competition_id,season,scoring_version,round,source_round_key)
        SELECT player_id,championship_id,competition_id,'unknown',scoring_version,round,source_round_key FROM match_history_entities WHERE season='2025-2026';
      INSERT INTO match_history_states(entity_id,signature,points,score_status)
        SELECT old.entity_id,s.signature,s.points,s.score_status FROM match_history_entities old,match_history_states s
        JOIN match_history_entities known USING(entity_id) WHERE old.season='unknown' AND known.season='2025-2026' AND s.points=-2;
      INSERT INTO match_history_times SELECT entity_id,state_id,t FROM match_history_states
        CROSS JOIN (VALUES ('2026-11-28T12:00Z'::timestamptz),('2026-11-28T14:00Z'::timestamptz)) v(t)
        WHERE entity_id=(SELECT entity_id FROM match_history_entities WHERE season='unknown');
      ALTER TABLE match_history_entities ENABLE TRIGGER fill_record_season;`);
    // Recreate the original writer bodies so the rehearsal takes the upgrade path.
    await db.exec(`DO $$ DECLARE w regprocedure; BEGIN
      FOREACH w IN ARRAY ARRAY['price_history_write(jsonb,text,boolean)'::regprocedure,
        'match_history_write(jsonb,text,boolean)'::regprocedure,'finance_history_write(jsonb,text,boolean)'::regprocedure,
        'membership_write(jsonb,boolean)'::regprocedure] LOOP
        EXECUTE replace(pg_get_functiondef(w),'r.season := public.record_season(r.season);','');
      END LOOP;
    END $$;`);
    // A conflicting exact-time value must abort before either revision is removed.
    await db.exec("UPDATE match_history_states SET points=99 WHERE entity_id=(SELECT entity_id FROM match_history_entities WHERE season='unknown')");
    await assert.rejects(db.exec('BEGIN;'+migration+'COMMIT;'),/Conflicting match evidence/);
    await db.exec("ROLLBACK; UPDATE match_history_states SET points=-2 WHERE entity_id=(SELECT entity_id FROM match_history_entities WHERE season='unknown')");
    await db.exec('BEGIN;'+migration+'COMMIT;');
    const {rows} = await db.query("SELECT points::int p FROM player_match_observations WHERE season='2025-2026' ORDER BY observed_at");
    assert.deepEqual(rows.map(x=>x.p),[-2,0,-2]);
    await write({...row,season:' ',observed_at:'2026-11-28T15:00:00Z',points:7});
    assert.equal((await db.query("SELECT count(*)::int n FROM player_match_observations WHERE season='2025-2026' AND points=7")).rows[0].n,1);
    assert.equal((await db.query("SELECT count(*)::int n FROM player_match_observations WHERE season='older'")).rows[0].n,1);
    console.log('PASS launch-season writes, isolated explicit season, conflict rollback, identical timestamps, signed scores and retained revisions');
  } finally { await db.close(); }
}
main().catch(e=>{console.error(e.message);process.exitCode=1;});
