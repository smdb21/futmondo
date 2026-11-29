"""Factual-worker integration with typed, compressed synthetic snapshots only."""
import unittest
from datetime import datetime, timezone, timedelta
from types import SimpleNamespace

from worker.duels import SquadDuels, instant, project, reconstruct
from worker.main import plain, pack_snapshot, unpack_snapshot


def wire(value):
    if isinstance(value, dict):
        return dict(kind='list', names=list(value), values=[wire(v) for v in value.values()])
    return dict(kind='character', values=[value])


def frame(**columns):
    return dict(kind='frame',count=len(next(iter(columns.values()))),meta={},
                columns={k:dict(kind='character',values=v) for k,v in columns.items()})


class Evidence(unittest.IsolatedAsyncioTestCase):
    async def test_worker_cutoff_and_restart(self):
        cut = datetime(2026, 11, 29, 12, tzinfo=timezone.utc)
        stamp = lambda minutes: (cut + timedelta(minutes=minutes)).isoformat()
        history = frame(id=['buy','sell','locker:paid','delivered'], created=[stamp(-1),stamp(1),stamp(-5),stamp(-4)],
                        player_id=['new','new','unmoved','arrives'], player_name=['New','New','Unmoved','Arrives'],
                        buyer_team_id=['a','b','a','a'], seller_team_id=['','a','b','b'],
                        delivery_at=[None,None,None,stamp(2)])
        history['meta']['full_history_at'] = wire(stamp(-60))
        ledger = project(history,dict(handler='get_championship_pressroom'),plain)
        before = dict(at=stamp(-2),players={'held':'Held'})
        after = dict(at=stamp(3),players={'held':'Held','arrives':'Arrives'})
        expected = {'held':'Held','new':'New'}
        for anchor in (before,after):
            self.assertEqual(reconstruct('a',anchor,cut,ledger,instant(stamp(4))),expected)
        self.assertIsNone(reconstruct('a',after,cut,None,instant(stamp(4))))
        self.assertIsNone(reconstruct('a',after,cut,ledger,instant(stamp(1))))
        self.assertIsNone(reconstruct('a',after,cut,(instant(stamp(1)),ledger[1]),instant(stamp(4))))
        self.assertIsNone(reconstruct('a',dict(at=stamp(-2),players={'new':'New'}),cut,ledger,instant(stamp(4))))

        ctx=dict(account_id='worker',championship_id='league',competition_id='comp',season='26')
        calendar=frame(round_id=['round'],round_number=[1],first_kickoff=[stamp(0)],is_finished=[False],partially_played=[False])
        fixtures=wire(dict(status='ok',scope=ctx,valid_until=instant(stamp(10)).timestamp()))
        fixtures['names'].append('matches')
        fixtures['values'].append(dict(kind='list',names=['rounds'],values=[frame(round_id=['round'],complete=[True])]))
        calendar['meta']=dict(complete=wire(True),catalog_status=wire('ok'),fixture_calendar=fixtures)
        directory=frame(teamid=['a','b'],teamname=['Alpha','Beta'])
        roster=frame(id=['held','arrives'],name=['Held','Arrives'])
        partial = dict(handler='get_players_from_team',status='partial')
        self.assertIsNone(project(roster,partial,plain))
        roster['meta']['roster_source_count'] = wire(2)
        self.assertEqual(project(roster,partial,plain),after['players'])
        chunks={}
        def source(name,node,at,team=''):
            parts,size,sha=pack_snapshot(node)
            chunks[sha]=parts
            return dict(handler=name,team=team,account_id='worker',resource_key=sha,version=sha,json_bytes=size,
                        parts=len(parts),sha256=sha,observed_at=stamp(at),valid_until=stamp(10))
        sources=[source('get_finished_rounds',calendar,-3),source('get_teams',directory,-3),
                 source('get_players_from_team',roster,3,'a'),source('get_championship_pressroom',history,4)]
        calls=[]
        async def request(method,path,**kw):
            calls.append((method,path,kw))
            if method=='GET':
                return [dict(data=data) for data in chunks[kw['params']['version'][3:]]]
        worker=SimpleNamespace(store=SimpleNamespace(request=request))
        scope=dict(league='league',season='26',competition='comp',scoring='s',enabled=True,sources=sources,rounds={})
        processor=SquadDuels(worker,unpack_snapshot,plain)
        await processor.sync(scope,instant(stamp(-1)))
        self.assertEqual(calls[-1][1],'rpc/duel_publish')
        self.assertEqual(calls[-1][2]['json']['p_teams'],{'a':'Alpha','b':'Beta'})
        scope['enabled']=False
        scope['rounds']={'round':dict(kickoff=stamp(0),calendar_at=stamp(-3),finished=False,
                                      pending={'a':dict(at=None,players=None),'b':dict(at=None,players=None)})}
        processor=SquadDuels(worker,unpack_snapshot,plain)  # No process memory survives.
        await processor.sync(scope,instant(stamp(5)))
        self.assertEqual(calls[-1][1],'rpc/duel_record')
        self.assertEqual(calls[-1][2]['json']['p_squads']['a']['squad'],expected)
        self.assertEqual(calls[-2][2]['json']['p_teams'],['b'])
        initial=len([c for c in calls if c[0]=='GET'])
        await processor.sync(scope,instant(stamp(6)))
        self.assertEqual(len([c for c in calls if c[0]=='GET']),initial)
        self.assertEqual(sum(c[1]=='rpc/duel_publish' for c in calls),1)


if __name__=='__main__':
    unittest.main()
