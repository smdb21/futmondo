const assert = require('node:assert/strict');
const fs = require('node:fs');
const { PGlite } = require('@electric-sql/pglite');

(async () => {
  const db = new PGlite();
  try {
    await db.exec('CREATE ROLE anon; CREATE ROLE authenticated; CREATE ROLE service_role BYPASSRLS');
    const migration=fs.readFileSync('scripts/migrations/20261129055424_league_round_picks.sql','utf8');
    const schema=fs.readFileSync('scripts/schema.sql','utf8');
    assert.ok(schema.includes(migration));
    const positions=fs.readFileSync('scripts/migrations/20261129064643_pick_distinct_positions.sql','utf8');
    assert.ok(schema.includes(positions));
    const modes=fs.readFileSync('scripts/migrations/20261129154330_pick_round_position_mode.sql','utf8');
    assert.ok(schema.includes(modes));
    const roles=fs.readFileSync('scripts/migrations/20261129161105_league_administration.sql','utf8');
    assert.ok(schema.includes(roles));
    // Replay the upgrade from before the first game release. Later games may reference these tables.
    await db.exec(schema.slice(0,schema.indexOf(roles)).replace(migration,'').replace(positions,'').replace(modes,''));
    await db.exec(migration);
    await db.exec(positions);
    await db.exec('SET ROLE service_role');
    const q = async (sql, args=[]) => (await db.query(sql, args)).rows;
    const membership = { league: { competition_id: 'comp', season: '26', scoring_version: 'stats' } };
    for (const account of ['a','b','c'])
      await q('INSERT INTO worker_accounts(account_id,verified_leagues) VALUES($1,$2)',[account,membership]);
    const change = async (account, action, data, season='26',league='league') =>
      (await q('SELECT pick_change($1,$2,$3,$4,$5) AS v',[account,league,season,action,data]))[0].v;
    const read = async (account, round=null, home=false) =>
      (await q('SELECT pick_read($1,$2,$3,$4,$5) AS v',[account,'league','26',round,home]))[0].v;
    const ok = v => assert.equal(v.ok,true,JSON.stringify(v));
    const error = v => assert.ok(v.error,JSON.stringify(v));
    const visits = await Promise.all(['a','b','c'].map(id=>change(id,'visit',{label:'Manager '+id})));
    visits.forEach(ok);
    const [founder] = await q('SELECT account FROM pick_members WHERE admin');
    assert.equal((await q('SELECT account FROM pick_members WHERE admin')).length,1);
    const a=founder.account, [b,c]=['a','b','c'].filter(x=>x!==a);
    error(await change(b,'default',{count:3,previous:1}));
    error(await change(a,'visit',{},'26','another-league'));
    error(await change(a,'role',{account:a,admin:false}));
    ok(await change(a,'role',{account:b,admin:true}));
    ok(await change(b,'default',{count:3,previous:1}));
    error(await change(a,'default',{count:7,previous:1}));
    const data = {round_id:'r1', number:1, competition_id:'comp',scoring_version:'stats',
      deadline:new Date(Date.now()+3600000).toISOString(), clubs:['X'], exclusions:['p4'],
      source_at:new Date().toISOString(), revision:0, expected:3};
    const pool = Object.fromEntries(['p1','p2','p3'].map(id=>[id,{name:id,club:'X',club_label:'Club X'}]));
    ok(await change(a,'draft',data)); assert.equal((await read(c)).rounds,null);
    error(await change(b,'publish',{...data,pool}));
    error(await change(b,'publish',{...data,revision:1,pool:{p1:pool.p1}}));
    error(await change(b,'publish',{...data,revision:1,pool:{...pool,p4:pool.p1}}));
    ok(await change(b,'publish',{...data,revision:1,pool}));
    ok(await change(a,'default',{previous:3,count:2}));
    assert.equal((await read(c,'r1')).required,3);
    error(await change(a,'draft',{...data,revision:2}));
    ok(await change(a,'publish',{...data,round_id:'r2',number:2,override:1,expected:1,pool}));
    const submit=(account,players,revision=0,round_id='r1')=>change(account,'entry',{players,revision,round_id});
    for (const id of [a,b,c]) ok(await submit(id,Object.keys(pool)));
    for (const invalid of [['p1'],['p1','p1','p2'],['p1','p2','p4']]) error(await submit(b,invalid,1));
    error(await submit(b,Object.keys(pool)));
    assert.deepEqual((await read(b)).own.players,Object.keys(pool));
    assert.equal((await read(a)).entries,null);
    assert.equal((await read(a)).scores,null);
    assert.equal((await read(c,null,true)).pool,undefined);
    ok(await submit(b,['p3'],0,'r2'));
    const settings={previous:2,count:2,previous_positions:false,distinct_positions:true};
    error(await change(c,'default',settings));
    error(await change(a,'default',{...settings,count:5}));
    ok(await change(a,'default',settings));
    error(await change(b,'default',settings));
    assert.equal((await read(a,'r1')).distinct_positions,false);
    const restricted={...data,round_id:'positions',number:3,expected:2};
    error(await change(a,'publish',{...restricted,pool})); // stale preview
    restricted.expected_positions=true;
    error(await change(a,'publish',{...restricted,pool})); // missing roles
    const positioned={p1:{...pool.p1,position:'MID'},p2:{...pool.p2,position:'MID'}};
    error(await change(a,'publish',{...restricted,pool:positioned}));
    positioned.p3={...pool.p3,position:'GK'};
    ok(await change(a,'publish',{...restricted,pool:positioned}));
    assert.equal((await read(c,'positions')).distinct_positions,true);
    ok(await change(a,'default',{...settings,previous_positions:true,distinct_positions:false}));
    ok(await submit(c,['p1','p3'],0,'positions'));
    error(await change(c,'entry',{round_id:'positions',revision:1,players:['p1','p2'],distinct_positions:false}));
    assert.deepEqual((await read(c,'positions')).own.players,['p1','p3']);

    // Migrate with an existing two-position round and a saved entry.
    await db.exec('RESET ROLE');
    await db.exec(modes);
    await db.exec('SET ROLE service_role');
    assert.equal((await read(c,'positions')).required,2);
    ok(await submit(c,['p2','p3'],1,'positions'));
    error(await submit(c,['p1','p2'],2,'positions'));
    error(await change(a,'default',settings));
    ok(await change(a,'default',{...settings,count:4}));
    const round={...data,round_id:'four',number:4,expected:4,position_mode:'distinct'};
    const four={...positioned,p5:{...pool.p1,position:'DEF'},p6:{...pool.p2,position:'FWD'}};
    error(await change(a,'draft',{...round,override:3}));
    error(await change(a,'publish',{...round,expected:3,pool:four}));
    error(await change(a,'publish',{...round,pool:positioned}));
    ok(await change(a,'publish',{...round,pool:four}));
    error(await submit(c,['p1','p2','p5','p6'],0,'four'));
    error(await submit(c,['p1','p3','p5'],0,'four'));
    ok(await submit(c,['p1','p3','p5','p6'],0,'four'));

    const single={...round,round_id:'mid',number:5,expected:2,override:2,position_mode:'MID'};
    error(await change(c,'draft',single));
    error(await change(a,'draft',{...single,position_mode:'invalid'}));
    ok(await change(a,'draft',single));
    const draft=(await read(a,'mid')).rounds.find(r=>r.round_id==='mid');
    assert.equal(draft.position_mode,'MID');
    error(await change(a,'publish',{...single,revision:1,pool:positioned}));
    error(await change(a,'publish',{...single,revision:1,position_mode:null,pool:positioned}));
    error(await change(a,'publish',{...single,pool:{p1:four.p1,p2:four.p2}}));
    ok(await change(a,'publish',{...single,revision:1,pool:{p1:four.p1,p2:four.p2}}));
    ok(await submit(c,['p1','p2'],0,'mid'));
    error(await submit(c,['p1','p3'],1,'mid'));
    assert.deepEqual((await read(c,'mid')).own.players,['p1','p2']);
    ok(await change(a,'publish',{...single,round_id:'any',number:6,position_mode:'any',pool:four}));
    ok(await submit(c,['p1','p2'],0,'any'));

    await q("UPDATE pick_rounds SET deadline=clock_timestamp()-interval '1 second'");
    error(await submit(b,Object.keys(pool),1));
    let result=await read(a,'r1');
    assert.equal(result.entries.length,8);
    assert.equal(result.scores.length,14); // Distinct round/player pairs across eight entries
    const writeScore=async(id,round,points,at,scope='stats')=>{
      const row={player_id:id,championship_id:'league',competition_id:'comp',season:'26',scoring_version:scope,
        round,source_round_key:'id:r'+round,round_id:'r'+round,points,score_status:'final',observed_at:at};
      await q('SELECT match_history_write($1)',[JSON.stringify([row])]);
    };
    for (const [i,p] of [8,0,-2].entries()) await writeScore('p'+(i+1),1,p,'2026-01-01');
    await writeScore('p2',1,99,'2026-01-03','other');
    const start=performance.now();
    for(let i=0;i<10;i++) result=await read(a,'r1');
    console.log('Mean full season read (3 managers, 8 entries):',((performance.now()-start)/10).toFixed(2),'ms');
    const points=result.scores.filter(s=>s.round==='r1').map(s=>Number(s.points)).sort((a,b)=>a-b);
    assert.deepEqual(points,[-2,0,8]);
    assert.equal(result.scores.find(s=>s.round==='r2').points,null);
    await writeScore('p1',1,5,'2026-01-02');
    assert.equal(Number((await read(b)).scores.find(s=>s.id==='p1' && s.round==='r1').points),5);
    await db.exec('RESET ROLE');
    // PostgREST resolves the JSON keys supplied by the app as named SQL arguments.
    const visitAsMember = actor => q(
      'SELECT pick_change(p_actor=>$1,p_league=>$2,p_season=>$3,p_super=>$4,p_action=>$5,p_data=>$6) AS v',
      [actor,'league','26',false,'visit',{label:'Manager '+actor}]);
    const dates=[7,8,9,10].map(number=>({id:'g'+number,number,kickoff:new Date(Date.now()+number*100000).toISOString()}));
    const game=async(actor,id=null,superuser=false)=>(await q(
      'SELECT pick_read(p_actor=>$1,p_league=>$2,p_season=>$3,p_round=>$4,p_home=>false,p_super=>$5,p_calendar=>$6) v',
      [actor,'league','26',id,superuser,JSON.stringify(dates)]) )[0].v;
    await assert.rejects(visitAsMember(a), err => err.code==='42883');
    await assert.rejects(game(a), err => err.code==='42883');
    await db.exec(roles);
    await db.exec('SET ROLE service_role');
    ok((await visitAsMember(a))[0].v);
    const admin=async(actor,action,data={},superuser=false,league='league')=>
      (await q('SELECT pick_admin($1,$2,$3,$4,$5) v',[actor,league,superuser,action,data]))[0].v;
    let state=await admin(a,'read');
    assert.equal(state.owner,a);
    assert.equal((await admin(c,'read')).members.length,1);
    error(await change(a,'role',{account:c,admin:true}));
    error(await admin(c,'nominate',{account:b,revision:state.revision}));
    ok(await admin(a,'nominate',{account:b,revision:state.revision}));
    assert.equal((await admin(b,'read')).owner,a);
    error(await admin(c,'accept',{revision:1}));
    ok(await admin(b,'decline',{revision:1}));
    ok(await admin('outside','nominate',{account:b,revision:2},true));
    ok(await admin(a,'withdraw',{revision:3}));
    error(await admin(b,'accept',{revision:3}));
    ok(await admin(a,'nominate',{account:c,revision:4}));
    ok(await admin(c,'accept',{revision:5}));
    error(await admin(c,'accept',{revision:5}));
    assert.equal((await admin(a,'read')).owner,c);
    error(await change(a,'default',{count:3,previous:4}));
    error(await admin('outside','directory'));
    assert.equal((await admin('outside','directory',{},true)).leagues[0].id,'league');
    error(await admin(a,'read',{},false,'foreign'));
    const remoteState=await admin('outside','read',{},true);
    assert.equal(remoteState.context.competition_id,'comp');
    assert.equal((await admin(a,'read')).context,null);
    error(await change('outside','entry',{round_id:'r1',players:['p1'],revision:0}));
    const newRound=(number)=>({...single,round_id:'g'+number,number,deadline:dates[number-7].kickoff,expected:2,
      pool:{p1:four.p1,p2:four.p2}});
    ok(await change(c,'policy',{mode:'rotate',revision:0,first:7}));
    assert.deepEqual((await game(a)).assigned_rounds,['g7','g10']);
    ok(await change(b,'draft',newRound(8)));
    error(await change(b,'publish',newRound(7)));
    ok(await change(a,'publish',newRound(7)));
    ok(await submit(b,['p1','p2'],0,'g7'));
    ok(await submit(b,['p2','p1'],1,'g7'));
    let display=await game(b,'r1');
    assert.equal(display.upcoming.entries,1);
    assert.equal(display.upcoming.saved,true);
    assert.equal(display.upcoming.manager,a);
    assert.ok(display.entries.every(e=>e.round!=='g7'));
    assert.equal((await game(a)).upcoming.saved,false);
    ok(await change(c,'policy',{mode:'fixed',account:c,revision:1}));
    assert.deepEqual((await game(b)).assigned_rounds,['g8']);
    ok(await change(b,'publish',{...newRound(8),revision:1}));
    assert.equal((await game(c,'g8')).rounds.find(r=>r.round_id==='g8').manager,b);
    assert.equal((await game(c,'mid')).rounds.find(r=>r.round_id==='mid').manager,null);
    const remoteChange=async(action,params)=>(await q('SELECT pick_change($1,$2,$3,$4,$5,true) v',
      ['outside','league','26',action,params]))[0].v;
    error(await remoteChange('entry',{round_id:'g7',players:['p1','p2'],revision:0}));
    ok(await remoteChange('draft',newRound(9)));
    assert.equal((await game('outside','g9',true)).rounds.find(r=>r.round_id==='g9').manager,c);
    assert.ok((await game('outside','g7',true)).entries.every(e=>e.round!=='g7'));
    const t=performance.now();
    for(let i=0;i<10;i++) await game(a);
    console.log('Mean game read with upcoming summary and assignments:',((performance.now()-t)/10).toFixed(2),'ms');
    await q('UPDATE worker_accounts SET verified_leagues=\'{}\' WHERE account_id IN ($1,$2)',[a,b]);
    error(await read(a)); ok(await change(c,'visit',{label:'C'}));
    assert.equal((await read(c)).admin,true);
    for(const role of ['anon','authenticated']){
      assert.equal((await q("SELECT has_function_privilege($1,'pick_read(text,text,text,text,boolean,boolean,jsonb)','execute') AS granted",[role]))[0].granted,false);
      assert.equal((await q("SELECT has_table_privilege($1,'pick_entries','select') AS granted",[role]))[0].granted,false);
    }
    await q("UPDATE pick_rounds SET deadline=clock_timestamp()-interval '1 hour' WHERE round_id IN ('g7','g8')");
    assert.equal((await game(c)).upcoming.required,null);
    assert.equal((await game(c)).upcoming.entries,0);
    assert.equal((await read(c)).upcoming,null);
    for (const id of [a,b]) await q("UPDATE worker_accounts SET verified_leagues=jsonb_set(verified_leagues,'{new}', $2::jsonb) WHERE account_id=$1",
      [id,membership.league]);
    const cold=(await q("SELECT pick_read('outside','new','26',NULL,false,true,'[]') v"))[0].v;
    assert.equal(cold.default_count,1);
    ok((await q("SELECT pick_change('outside','new','26','default',$1,true) v",[{count:2,previous:1}]))[0].v);
    assert.equal((await q("SELECT count(*)::int n FROM pick_members WHERE league='new' AND admin"))[0].n,0);
    const [firstVisit,secondVisit]=await Promise.all([a,b].map(id=>change(id,'visit',{label:'Same name'},'26','new')));
    ok(firstVisit); ok(secondVisit);
    state=await admin(a,'read',{},false,'new');
    const successor=state.owner===a?b:a;
    const founderState=await admin(state.owner,'read',{},false,'new');
    assert.equal(founderState.members.length,2);
    assert.equal(founderState.members[0].label,founderState.members[1].label);
    ok(await admin(state.owner,'nominate',{account:successor,revision:founderState.revision},false,'new'));
    const rev=(await admin(successor,'read',{},false,'new')).revision;
    const decisions=await Promise.all(['accept','accept'].map(action=>admin(successor,action,{revision:rev},false,'new')));
    assert.equal(decisions.filter(v=>v.ok).length,1);
    assert.equal((await admin(successor,'read',{},false,'new')).owner,successor);
    await q("UPDATE worker_accounts SET verified_leagues=verified_leagues-'new' WHERE account_id=$1",[successor]);
    ok(await change(state.owner,'visit',{label:'Same name'},'26','new'));
    assert.equal((await admin(state.owner,'read',{},false,'new')).owner,state.owner);
    for (const fn of ['pick_admin(text,text,boolean,text,jsonb)','pick_change(text,text,text,text,jsonb,boolean)',
      'pick_setup_snapshot(text,text,text,text,text)']) {
      for (const role of ['anon','authenticated']) {
        assert.equal((await q('SELECT has_function_privilege($1,$2,$3) AS ok',[role,fn,'execute']))[0].ok,false);
      }
    }
    console.log('PASS membership, round rules, entry isolation, locking, score revisions and grants');
  } finally { await db.close(); }
})().catch(e=>{ console.error(e.message); process.exitCode=1; });
