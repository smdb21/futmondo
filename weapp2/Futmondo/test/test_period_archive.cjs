const assert = require('node:assert/strict');
const fs = require('node:fs');
const {PGlite} = require((process.env.FUTMONDO_TEST_NODE_MODULES || '/tmp/futmondo-review-tools/node_modules') + '/@electric-sql/pglite');

(async function verify() {
  const db = new PGlite();
  try {
    await db.exec('CREATE ROLE anon; CREATE ROLE authenticated; CREATE ROLE service_role BYPASSRLS;');
    await db.exec(fs.readFileSync('scripts/schema.sql','utf8'));
    await db.exec(`INSERT INTO championships(id,name) VALUES ('l','league'),('x','other');
      INSERT INTO user_teams(id,championship_id,name) VALUES ('a','l','Alpha'),('b','l','Beta'),('other','x','Other');
      INSERT INTO league_play_periods(championship_id,season,effective_at,first_round) VALUES
        ('l','s','2026-01-02T12:00Z',10),('l','s','2026-02-01T12:00Z',20);
      INSERT INTO user_team_history(user_team_id,championship_id,competition_id,season,points,team_value,active_teams_count,observed_at,recorded_at) VALUES
        ('a','l','c','s',0,60,2,'2026-01-02T11:59Z','2026-01-04T00:00Z'),
        ('b','l','c','s',-3,80,2,'2026-01-02T11:59Z','2026-01-04T00:00Z'),
        ('a','l','c','s',3,50,2,'2026-01-02T12:00Z','2026-01-02T12:00Z'),
        ('b','l','c','s',3,70,2,'2026-01-02T12:00Z','2026-01-02T12:00Z'),
        ('a','l','c','s',1000,1000,2,'2026-02-01T12:00Z','2026-02-01T12:00Z'),
        ('a','l','c','another',999,999,1,'2026-01-01T11:00Z','2026-01-01T11:00Z');
      INSERT INTO market_transactions(championship_id,competition_id,season,price,buyer_team_id,seller_team_id,transaction_date)
        VALUES ('l','c','s',20,'a',NULL,'2026-01-02T11:59:59Z'),('l','c','s',50,'b','a','2026-01-02T12:00Z');
      UPDATE user_team_history SET team_name='Previous name' WHERE user_team_id='a' AND points=0;
      SELECT finance_history_write(jsonb_build_object('account_id',viewer,'championship_id','l','competition_id','c',
        'season','s','evidence_type','team','source_id',team,'payload',jsonb_build_object('budget',cash),
        'observed_at','2026-01-02T09:00Z'),null,false) FROM (VALUES('viewer','a',-7),('foreign','b',999)) f(viewer,team,cash);
      SET ROLE service_role;`);
    const read = async (end) => (await db.query("SELECT * FROM league_period_results('l','c','s',$1,'viewer')",[end])).rows;
    const first = await read('2026-01-02T12:00Z');
    assert.deepEqual(first.map(r=>r.points),[0,-3]);
    assert.equal(first[0].team_name,'Previous name');
    assert.equal(Number(first[0].observed_cash),-7);
    assert.equal(first[1].observed_cash,null);
    assert.equal(Number(first[0].spent),20);
    assert.ok(first.every(r=>r.complete_standings));
    const middle = await read('2026-02-01T12:00Z');
    assert.deepEqual(middle.map(r=>r.team_id),['b','a']);
    assert.equal(Number(middle[0].spent),50);
    assert.equal(Number(middle[1].sales),50);
    assert.equal(middle[1].observed_cash,null);
    assert.deepEqual(await read('2026-01-30T12:00Z'),[]);
    await db.exec("SET ROLE authenticated");
    await assert.rejects(read('2026-01-02T12:00Z'),/permission denied/);
    await db.exec(`RESET ROLE;
      INSERT INTO user_team_history(user_team_id,championship_id,competition_id,season,points,team_value,active_teams_count,observed_at)
      SELECT t,'l','c','s',i,100,2,'2025-12-01T00:00:00Z'::timestamptz+i*interval '1 minute'
      FROM generate_series(1,5000) i CROSS JOIN (VALUES('a'),('b')) u(t);
      ANALYZE user_team_history; SET ROLE service_role;`);
    const start = performance.now();
    for(let i=0;i<5;i++)assert.equal((await read('2026-01-02T12:00Z'))[0].points,0);
    console.log('Mean standings read across 10,000 additional observations (PGlite ms)',((performance.now()-start)/5).toFixed(1));
    console.log("PASS two closed periods, exact restart, late standings, transfer totals, signed scores and private balances");
  } finally {await db.close();}
})().catch(e=>{console.error(e.message);process.exitCode=1;});
