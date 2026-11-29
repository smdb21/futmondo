const assert = require('node:assert/strict');
const fs = require('node:fs');
const { PGlite } = require('@electric-sql/pglite');

(async () => {
  const db = new PGlite();
  const q = async (sql, args=[]) => (await db.query(sql,args)).rows;
  try {
    await db.exec('create role anon; create role authenticated; create role service_role bypassrls;');
    await db.exec(fs.readFileSync('scripts/schema.sql','utf8'));
    await db.exec('set role service_role');
    const scope = {league:{competition_id:'comp',season:'26',scoring_version:'s'}};
    await q("insert into worker_accounts(account_id,verified_leagues) values ('owner',$1),('viewer',$1)",[scope]);
    await q("insert into pick_leagues(league) values ('league')");
    await q("insert into pick_members(league,account,label,admin) values ('league','owner','Owner',true)");
    const enable = async (actor,on) => (await q("select duel_enable($1,'league',$2) v",[actor,on]))[0].v;
    assert.ok((await enable('viewer',true)).error);
    assert.ok((await enable('owner',true)).ok);
    const teams = n => Object.fromEntries(Array.from({length:n},(_,i)=>['t'+i,'Team '+i]));
    const draw = (id,n,hours) => q("select duel_publish('league','26','comp','s',$1,1,now()+$2*interval '1 hour',now(),$3)",[id,hours,teams(n)]);
    await draw('early',4,25); await draw('started',4,-1);
    assert.equal((await q('select * from duel_rounds')).length,0);
    await draw('even',6,23);
    const pairs = async id => (await q('select pairs from duel_rounds where round_id=$1',[id]))[0].pairs;
    const first = await pairs('even');
    assert.equal(new Set(first.flat()).size,6);
    await Promise.all([draw('even',4,1),draw('even',3,1)]);
    assert.deepEqual(await pairs('even'),first);
    const doubles = new Set();
    for(let i=0;i<5;i++) {
      const id='odd'+i;
      await draw(id,5,2);
      const matches=await pairs(id);
      assert.equal(matches.length,3);
      assert.equal(new Set(matches.flat()).size,5);
      const double=matches.flat().find((t,j,all)=>all.indexOf(t)<j);
      assert.equal(new Set(matches.filter(p=>p.includes(double)).flat().filter(t=>t!==double)).size,2);
      doubles.add(double);
    }
    assert.equal(doubles.size,5);
    await draw('single',1,1); await draw('single',4,1);
    assert.deepEqual(await pairs('single'),[]);
    await enable('owner',false); await draw('disabled',4,2);
    assert.equal((await q("select * from duel_rounds where round_id='disabled'")).length,0);
    const cut = new Date(Date.now()-7200000).toISOString(), closed = new Date(Date.now()-3600000).toISOString();
    const record = async () => q("select duel_record('league','26','even',$1,clock_timestamp(),true,$2)",[cut,
      {t0:{at:cut,players:{a:'A',b:'B',c:'C'},squad:{a:'A',b:'B',c:'C'},history_at:closed}}]);
    await record();await record();
    await q("update duel_rounds set closed_at=$1 where round_id='even'",[closed]);
    const point = async (score,when,scoring='s',round='even') => q("select match_history_write($1)",[
      {championship_id:'league',season:'26',competition_id:'comp',scoring_version:scoring,round:1,round_id:round,
        source_round_key:'id:'+round,player_id:'a',points:score,score_status:'final',observed_at:when}]);
    await point(-2,closed);
    await point(99,new Date().toISOString(),'other');
    await point(88,new Date().toISOString(),'s','other');
    const read = async actor => (await q("select duel_read($1,'league','26','even',false) v",[actor]))[0].v;
    assert.ok((await read('outsider')).error);
    assert.equal((await read('viewer')).details[0].scores.a.points,-2);
    await point(0,new Date().toISOString());
    await q("insert into player_round_history_checks(championship_id,season,competition_id,scoring_version,player_id,checked_at,result_status,point_count,reported_rounds) values ('league','26','comp','s','b',now(),'empty',0,'[]')");
    const result=await read('viewer');
    assert.deepEqual(result.details[0].pairs,first);
    assert.equal(result.details[0].scores.a.points,0);
    assert.equal(result.details[0].scores.b.status,'unscored');
    assert.equal(result.details[0].scores.c.status,null);
    assert.equal(result.rounds.length,6);
    assert.equal(result.details.length,1);
    assert.equal((await q('select * from duel_work()')).length,0);
    await q("update worker_accounts set enabled=true,encrypted_token='offline',credential_id='offline' where account_id='owner'");
    await q("insert into worker_snapshots(account_id,resource_key,context,handler,version,observed_at,checked_at,valid_until,completeness,status,json_bytes,sha256,parts) values ('owner',repeat('a',64),$1,'get_teams',gen_random_uuid(),now(),now(),now()+interval '1 hour','complete','ok',1,repeat('a',64),1)",[{championship_id:'league',season:'26',competition_id:'comp',scoring_version:'s',user_team_id:''}]);
    const work = (await q('select duel_work() v'))[0].v;
    assert.equal(work.sources[0].handler,'get_teams');
    assert.equal(Object.keys(work.rounds.even.pending).length,5);
    const soon=new Date(Date.now()+30000).toISOString();
    const proof={season:'26',competition_id:'comp',scoring_version:'s',valid_until:soon,observed_at:closed,
      teams:teams(3),rounds:[{id:'late',number:2,kickoff:soon}]};
    await q("select duel_enable('owner','league',true,$1)",[proof]);
    assert.equal((await pairs('late')).length,2);
    // The production season query uses the same independent 8 / 6.5 example as the R fixture.
    await q("update duel_rounds set pairs=$2,teams=$3,finished=true,closed_at=$1 where round_id='late'",[closed,[['a','b'],['a','c']],{a:'Alpha',b:'Beta',c:'Gamma'}]);
    for (const [team,points] of Object.entries({a:Array(14).fill(7),b:[...Array(6).fill(8),...Array(8).fill(6)],c:[...Array(7).fill(8),7,...Array(6).fill(6)]})) {
      const squad=Object.fromEntries(points.map((_,i)=>[team+i,team+i]));
      await q("insert into duel_squads values ('league','26','late',$1,$2,$3,$3,$2)",[team,closed,squad]);
      await q("select match_history_write($1)",[points.map((v,i)=>({championship_id:'league',season:'26',competition_id:'comp',scoring_version:'s',round:2,round_id:'late',source_round_key:'id:late',player_id:team+i,points:v,score_status:'final',observed_at:closed}))]);
    }
    const standings=async()=>(await q("select duel_read('viewer','league','26',null,true) v"))[0].v;
    const start=performance.now(), table=await standings();
    assert.equal(table.details,null);
    assert.equal(table.standings.find(t=>t.team==='a').points,7.25);
    console.log('Season read, 42 scored players:',Math.round(performance.now()-start),'ms;',JSON.stringify(table).length,'JSON characters');
    await q("select match_history_write($1)",[{championship_id:'league',season:'26',competition_id:'comp',scoring_version:'s',round:2,round_id:'late',source_round_key:'id:late',player_id:'b0',points:-2,score_status:'final',observed_at:new Date().toISOString()}]);
    assert.equal((await standings()).standings.find(t=>t.team==='a').points,7.75);
    assert.deepEqual(await pairs('late'),[['a','b'],['a','c']]);
    await db.exec(`
      insert into duel_rounds(league,season,round_id,number,competition,scoring,kickoff,calendar_at,closed_at,finished,teams,pairs)
      select 'league','perf','r'||n,n,'comp','s',now()-interval '2 days',now(),now(),true,
         (select jsonb_object_agg('t'||i,'Team '||i) from generate_series(1,20) i),
         (select jsonb_agg(jsonb_build_array('t'||i,'t'||(i+1))) from generate_series(1,19,2) i) from generate_series(1,12) n;
      insert into duel_squads select r.league,r.season,r.round_id,'t'||i,r.kickoff,s.value,s.value,now()
       from duel_rounds r cross join generate_series(1,20) i cross join lateral
       (select jsonb_object_agg(i||'p'||n,'Player '||n) value from generate_series(1,16) n) s where r.season='perf';
      insert into match_history_entities(player_id,championship_id,competition_id,season,scoring_version,round,source_round_key)
       select k,'league','comp','perf','s',r.number,'id:'||r.round_id from duel_squads s join duel_rounds r using(league,season,round_id)
       cross join lateral jsonb_object_keys(s.squad) k where r.season='perf';
      insert into match_history_states(entity_id,signature,points,score_status,round_id)
       select entity_id,'fixture',mod(entity_id,17)-3,'final','r'||round from match_history_entities where season='perf';
      insert into match_history_times select e.entity_id,s.state_id,now() from match_history_entities e join match_history_states s using(entity_id) where season='perf';
      analyze match_history_entities; analyze match_history_states; analyze match_history_times;
    `);
    const time=performance.now();
    const projection=(await q("select duel_read('viewer','league','perf',null,true) v"))[0].v;
    assert.equal(projection.standings.length,20);
    assert.ok(projection.standings.every(t=>t.played===12));
    console.log('12 rounds × 20 teams × 16 players:',Math.round(performance.now()-time),'ms;',JSON.stringify(projection).length,'JSON characters; one standings RPC');
    console.log('PASS SQL draws, least-double rotation, restart, activation bounds, disable, access, closed squad, scoped score correction and confirmed absence');
  } finally {await db.close();}
})().catch(e=>{console.error(e.message,e.where||'');process.exitCode=1;});
