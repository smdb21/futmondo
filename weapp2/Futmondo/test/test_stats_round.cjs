const fs = require('node:fs');
const assert = require('node:assert/strict');
const {PGlite} = require('@electric-sql/pglite');

(async () => {
  const db = new PGlite();
  const query = async (sql,args=[]) => (await db.query(sql,args)).rows;
  const rpc = async (sql,args) => (await query('select '+sql+' as value',args))[0].value;
  try {
    await db.exec('create role anon; create role authenticated; create role service_role bypassrls;');
    const schema=fs.readFileSync('scripts/schema.sql','utf8');
    const upgrade=fs.readFileSync('scripts/migrations/20261130021031_stats_round_taker_penalty.sql','utf8');
    const schedule=fs.readFileSync('scripts/migrations/20261130175854_stats_round_pick_schedule.sql','utf8');
    assert.ok(schema.includes(upgrade));
    assert.ok(schema.includes(schedule));
    await db.exec(schema.replace(upgrade,'').replace(schedule,''));
    await db.exec('set role service_role');
    const ctx = {league:{season:'26',competition_id:'comp',scoring_version:'s'}};
    await query("insert into worker_accounts(account_id,verified_leagues) values ('owner',$1),('rival',$1),('viewer',$1)",[ctx]);
    await query("insert into pick_leagues(league) values ('league')");
    await query("insert into pick_members(league,account,label,admin) values ('league','owner','Owner',true),('league','rival','Rival',false),('league','viewer','Viewer',false)");
    const read = (actor,view,round=null) => rpc("stat_read($1,'league','26',$2,$3)",[actor,round,view]);
    const change = (actor,action,data) => rpc("stat_change($1,'league','26',$2,$3)",[actor,action,data]);
    const sync = (action,data={}) => rpc("stat_sync('league','26','comp','s',$1,$2)",[action,data]);
    const configure = (actor,enabled,required) => change(actor,'configure',{enabled,required});
    const add = (actor,round,...players) => change(actor,'add',{round,players});
    const pool = Object.fromEntries('abcde'.split('').map(id=>[id,{name:id}]));
    const now = new Date().toISOString(), future = new Date(Date.now()+86400000).toISOString();
    const open = round => sync('open',{round,kickoff:future,valid_until:future,calendar_at:now,catalog_at:now,
      fixtures:['m'+round,'delayed'+round],number:Number(round),pool});
    const close = round => query("update stat_rounds set kickoff=now()-interval '1 hour' where round_id=$1",[round]);
    assert.equal((await read('owner','menu')).required,4);
    assert.ok((await read('outsider','entry')).error);
    assert.ok((await configure('rival',true,3)).error);
    await configure('owner',true,4);
    // Upgrade an enabled league with an existing published Pick and a nearer advanced fixture.
    await query(`insert into pick_rounds(league,season,round_id,competition,scoring,number,deadline,clubs,exclusions,required)
      values ('league','26','1','comp','s',1,$1,'{}','{}',1),
             ('league','26','draft','comp','s',2,now()+interval '1 hour','{}','{}',null),
             ('league','26','foreign','other','s',3,now()+interval '1 hour','{}','{}',2),
             ('league','26','other-scoring','comp','other',4,now()+interval '1 hour','{}','{}',2),
             ('league','25','other-season','comp','s',5,now()+interval '1 hour','{}','{}',2)`,[future]);
    await db.exec('reset role');
    await db.exec(schedule);
    assert.equal((await query("select has_function_privilege('authenticated','stat_preferred_pick(text,text,text,text)','EXECUTE') as allowed"))[0].allowed,false);
    await db.exec('set role service_role');
    assert.equal((await sync('work')).preferred.id,'1');
    assert.equal((await read('owner','entry')).preferred.id,'1');
    assert.deepEqual(await read('outsider','entry'),{error:'permission'});
    await open('23');
    assert.equal((await read('owner','entry')).round,null);
    await open('1');
    assert.equal((await read('owner','entry')).round.required,4);
    assert.equal((await read('owner','menu')).preferred,null);
    const rosterSweep=await sync('work',{feed:'get_championship_players'});
    assert.equal(rosterSweep.open,false);
    assert.equal(rosterSweep.rounds,null);
    const fixtureSweep=await sync('work',{feed:'get_finished_rounds'});
    assert.ok(fixtureSweep.rounds['1']);
    assert.equal(fixtureSweep.matches,null);
    await add('rival','1','a');
    await add('owner','1','b');
    await add('owner','1','a','b'); // retry overlaps a locked pick
    const privateView = await read('owner','results');
    assert.equal(privateView.round.reveal,false);
    assert.equal(privateView.entries,null);
    assert.equal(privateView.round.names,null);
    assert.equal(privateView.upcoming.saved,2);
    assert.ok((await add('owner','1','x')).error);
    const race = await Promise.all([add('owner','1','c','d'),add('owner','1','c','e')]);
    assert.equal(race.filter(x=>x.ok).length,1);
    assert.ok((await change('owner','remove',{round:'1',players:['b']})).error);
    let result = await read('owner','results');
    assert.deepEqual(Object.keys(result.entries.find(e=>e.label==='Rival').players),['a']);
    assert.equal((await read('viewer','results')).entries,null);
    await configure('owner',false,2);
    assert.equal((await read('owner','entry')).round.required,4);
    await close('1');
    assert.equal((await read('owner','entry')).preferred,null);
    await open('2');
    assert.equal((await read('viewer','results')).rounds.length,1);
    assert.ok((await add('rival','1','e')).error);
    assert.equal((await read('viewer','results')).round.reveal,true);
    assert.equal((await sync('work')).matches.m1.recover,true);
    await configure('owner',true,2);
    const match = (round,id,players,at=now) => ({id,round,players,kickoff:now,complete:true,final:true,observed_at:at});
    for (let i=1;i<=5;i++) {
      const round=String(i);
      if(i>1) {
        await open(round);
        assert.equal((await read('owner','entry')).round.category,(i-1)%4);
        for (const actor of ['owner','rival']) await add(actor,round,'a');
        await close(round);
      }
      const stats = {a:[2,1,14,7,1,1,1,1,3],b:[0,0,0,0,0,0,0,0,0]};
      if(i===3) {
        await sync('record',{matches:[match(round,'m'+round,{a:[2,1,4,7]},new Date(Date.now()-172800000).toISOString())]});
        const legacy=(await query("select complete,players->'a'->2 as points from stat_matches where round_id='3' and match_id='m3'"))[0];
        assert.deepEqual(legacy,{complete:false,points:null});
        assert.ok((await sync('work')).matches.m3.recover);
      }
      await sync('record',{matches:[match(round,'m'+round,stats)]});
      assert.equal((await read('viewer','results',round)).entries[0].points,null);
      await sync('record',{matches:[match(round,'delayed'+round,{})]});
      if (i===3) {
        assert.equal((await read('viewer','results',round)).entries[0].points,14);
        await db.exec('reset role');
        await db.exec(upgrade);
        await db.exec('set role service_role');
        assert.equal((await read('viewer','results',round)).entries[0].points,15);
        // Replaying a previous worker's +1 subtotal must still produce +2 per miss.
        await sync('record',{matches:[match(round,'m'+round,stats,future)]});
        await sync('record',{matches:[match(round,'m'+round,{a:[2,1,4,7]},future)]});
        assert.equal((await read('viewer','results',round)).entries[0].points,15);
      }
      result = await read('viewer','results',round);
      for(const e of result.entries) assert.equal(e.points,[2,1,15,7,2][i-1]);
    }
    await query("insert into lineup_match_details(account_id,championship_id,competition_id,season,scoring_version,round_id,match_id,observed_at,valid_until,complete,payload,stat_events) values ('owner','league','comp','26','s','5','m5',$1,$1,true,'{}',$2)",[future,
      {kickoff:now,final:true,players:{a:[3,1,4,8]}}]);
    await sync('record',{matches:[match('5','m5',{a:[2,1,4,7]})]});
    const start=performance.now();
    const standings=await read('viewer','standings');
    assert.deepEqual(standings.standings.map(x=>[x.rank,x.points]),[[1,28],[1,28],[3,0]]);
    assert.equal(standings.round,null);
    console.log('PASS 5-round rotation, incremental saves, privacy, partial scoring, delayed fixtures, corrections, shared ranks.');
    console.log('Season read:',Math.round(performance.now()-start),'ms;',JSON.stringify(standings).length,'bytes.');
    const acl=await rpc("has_function_privilege('authenticated','stat_read(text,text,text,text,text)','execute')",[]);
    assert.equal(acl,false);
  } finally { await db.close(); }
})().catch(e=>{console.error(e.message,e.detail||'',e.where||'');process.exitCode=1;});
