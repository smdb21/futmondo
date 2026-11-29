const assert = require('node:assert/strict');
const fs = require('node:fs');
const {PGlite} = require((process.env.FUTMONDO_TEST_NODE_MODULES || '/tmp/futmondo-review-tools/node_modules') + '/@electric-sql/pglite');

async function verify() {
  const db = new PGlite();
  try {
    await db.exec('CREATE ROLE anon; CREATE ROLE authenticated; CREATE ROLE service_role BYPASSRLS;');
    await db.exec(fs.readFileSync('scripts/schema.sql','utf8'));
    await db.exec(`INSERT INTO championships(id,name) VALUES('a','A'),('b','B');
      INSERT INTO user_teams(id,championship_id,name) VALUES('t','a','Team');
      INSERT INTO user_team_history(user_team_id,championship_id,competition_id,season,points,budget,observed_at,recorded_at)
        VALUES ('t','a','c','s',99,1000,'2026-02-01T11:59Z','2026-02-02T11:00Z'),
               ('t','a','c','s',0,80,'2026-02-01T12:00Z','2026-02-01T12:02Z'),
               ('t','a','c','s',-3,65,'2026-02-02T12:00Z','2026-02-02T12:03Z');
      INSERT INTO league_play_periods(championship_id,season,effective_at,first_round) VALUES
        ('a','s','2026-02-01T12:00Z',20),('b','s','2026-02-01T10:00Z',19),('a','s','2026-02-02T12:00Z',21);
      SET ROLE service_role;`);
    const daily = time => db.query('SELECT points,budget FROM league_period_team_history_daily($1,$2,$3,$4) ORDER BY recorded_at',['a','c','s',time]);
    assert.deepEqual((await daily('2026-02-01T12:00Z')).rows.map(r=>r.points),[0,-3]);
    assert.deepEqual((await daily('2026-02-02T12:00Z')).rows.map(r=>Number(r.budget)),[65]);
    assert.equal((await db.query('SELECT count(*)::int n FROM user_team_history')).rows[0].n,3);
    await assert.rejects(db.query("DELETE FROM league_play_periods"),/permission denied/);
    await db.exec("SET ROLE anon");
    await assert.rejects(db.query("SELECT * FROM league_play_periods"),/permission denied/);
    await assert.rejects(db.query("SELECT * FROM league_period_team_history_daily('a','c','s',now())"),/permission denied/);
    console.log('PASS append-only reset markers, late observations, same-day restart, zero and negative team points, private daily projection');
  } finally { await db.close(); }
}
verify().catch(error=>{console.error(error.message);process.exitCode=1;});
