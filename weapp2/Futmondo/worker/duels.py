"""Build league games from acknowledged factual snapshots. No Futmondo transport."""
import asyncio
from collections import OrderedDict
from datetime import datetime, timedelta, timezone
import logging

LOG = logging.getLogger(__name__)


def instant(value):
    if isinstance(value, (int, float)):
        return datetime.fromtimestamp(value, timezone.utc)
    parsed = datetime.fromisoformat(value.replace('Z', '+00:00'))
    if parsed.tzinfo is None:
        raise ValueError('Missing source timezone')
    return parsed


def project(node, source, decode):
    """Read only the needed columns. Keep audited empty feeds distinct from missing feeds."""
    if node['kind'] != 'frame':
        return None
    cols = node['columns']
    n = node['count']
    meta = {key: decode(value) for key, value in (node.get('meta') or {}).items()
            if key in ('full_history_at', 'league_period', 'fetch_status', 'complete', 'catalog_status', 'roster_source_count')}
    if meta.get('fetch_status', 'ok') not in ('ok', 'empty'):
        return None

    def rows(*fields):
        if any(key not in cols for key in fields):
            raise ValueError('Incomplete source fields')
        return zip(*(cols[key]['values'] for key in fields), strict=True)

    kind = source['handler']
    if kind in ('get_teams', 'get_players_from_team'):
        if kind == 'get_players_from_team' and (source.get('status') == 'partial' or 'roster_source_count' in meta):
            if meta.get('roster_source_count') != n:
                return None
        fields = ('teamid', 'teamname') if kind == 'get_teams' else ('id', 'name')
        result = dict(rows(*fields))
        if len(result) != n or any(not k or not v for k, v in result.items()):
            return None
        return result
    if kind == 'get_finished_rounds':
        if not meta.get('complete') or meta.get('catalog_status') != 'ok':
            return None
        def members(value):
            return dict(zip(value.get('names') or [], value.get('values') or [], strict=True))
        fixture = members((node.get('meta') or {}).get('fixture_calendar', {}))
        if ('status' not in fixture or decode(fixture['status']) != 'ok' or
                ('refresh_error' in fixture and decode(fixture['refresh_error']))):
            return None
        context = decode(fixture['scope'])
        if any(context.get(k) != source[k] for k in ('account_id','championship_id','competition_id','season')):
            return None
        coverage = members(fixture['matches'])['rounds']['columns']
        verified = {key for key, ok in zip(coverage['round_id']['values'], coverage['complete']['values'], strict=True) if ok}
        valid_until = decode(fixture['valid_until'])
        calendar = {}
        for key, number, kickoff, finished, partial in rows(
                'round_id', 'round_number', 'first_kickoff', 'is_finished', 'partially_played'):
            if key in calendar:
                return None
            if key in verified and kickoff and number and finished is not None:
                calendar[key] = dict(number=number, kickoff=kickoff, finished=finished and not partial, partial=partial, valid_until=valid_until)
        return calendar
    if not meta.get('full_history_at'):
        return None
    deliveries = cols.get('delivery_at', {}).get('values', [None] * n)
    events = []
    for (key, created, player, name, buyer, seller), delivery in zip(rows(
            'id', 'created', 'player_id', 'player_name', 'buyer_team_id', 'seller_team_id'), deliveries, strict=True):
        if key.startswith('locker:'):  # Payment, awaiting delivery in the pressroom.
            continue
        at = instant(delivery or created)
        events.append((at, player, name, buyer, seller))
    return (instant(meta['league_period']) if meta.get('league_period') else None, sorted(events, key=lambda x: x[0]))


def reconstruct(team, anchor, cutoff, ledger, through):
    start = instant(anchor['at'])
    low, high = sorted((start, cutoff))
    if ledger is None or through < high or (ledger[0] is not None and ledger[0] > low):
        return None
    result = dict(anchor['players'])
    backwards = start > cutoff
    relevant = [e for e in ledger[1] if low < e[0] <= high and team in e[3:]]
    seen = set()
    for at, player, name, buyer, seller in reversed(relevant) if backwards else relevant:
        if not player or buyer == seller or (at, player) in seen:
            return None
        seen.add((at, player))
        joins = (seller if backwards else buyer) == team
        if joins == (player in result):
            return None  # Disagreement between effective history and this anchor.
        if joins:
            if not name:
                return None
            result[player] = name
        else:
            del result[player]
    return result


class SquadDuels:
    def __init__(self, worker, unpack, decode):
        self.worker = worker
        self.store = worker.store
        self.unpack = unpack
        self.decode = decode
        self.cache = OrderedDict()
        self.bytes = 0

    async def rpc(self, name, **args):
        return await self.store.request('POST', 'rpc/duel_' + name, json=args)

    async def fact(self, source):
        if not source:
            return None
        key = source['version']
        if key in self.cache:
            self.cache.move_to_end(key)
            return self.cache[key][1]
        size = source['json_bytes']
        try:
            chunks = await self.store.request('GET', 'worker_chunks', params=dict(
                account_id='eq.' + source['account_id'], resource_key='eq.' + source['resource_key'],
                version='eq.' + key, select='data', order='part.asc'))
            def extract():
                return project(self.unpack(source, [row['data'] for row in chunks]), source, self.decode)
            result = await asyncio.to_thread(extract) if size > 131072 else extract()
        except Exception:
            # A retired, malformed or temporarily unreadable snapshot affects its own evidence only.
            LOG.warning('worker_duels code=factual_snapshot_unavailable handler=%s', source['handler'])
            return None
        while self.cache and (len(self.cache) >= 128 or self.bytes + size > 8 * 1024 ** 2):
            self.bytes -= self.cache.popitem(last=False)[1][0]
        if size <= 8 * 1024 ** 2:
            self.cache[key] = (size, result)
            self.bytes += size
        return result

    async def sync(self, scope, now):
        sources = {(s['handler'], s['team']): s for s in scope['sources']}
        common = dict(p_league=scope['league'], p_season=scope['season'])
        cal = sources.get(('get_finished_rounds', ''))
        if cal:
            cal = dict(cal, championship_id=scope['league'], competition_id=scope['competition'], season=scope['season'])
        calendar = await self.fact(cal) or {}
        directory = sources.get(('get_teams', ''))
        next_draw = None
        for key, r in calendar.items():
            cutoff = instant(r['kickoff'])
            opens = cutoff - timedelta(days=1)
            if scope['enabled'] and key not in scope['rounds'] and now < opens and (next_draw is None or opens < next_draw):
                next_draw = opens
            if (scope['enabled'] and key not in scope['rounds'] and not r['finished'] and not r['partial']
                    and now < cutoff <= now + timedelta(days=1) and directory
                    and min(instant(r['valid_until']), instant(cal['valid_until']), instant(directory['valid_until'])) >= now):
                teams = await self.fact(directory)
                if teams is not None:
                    await self.rpc('publish', **common, p_competition=scope['competition'], p_scoring=scope['scoring'],
                                   p_round=key, p_number=r['number'], p_kickoff=r['kickoff'],
                                   p_calendar_at=cal['observed_at'], p_teams=teams)

        for key, saved in scope['rounds'].items():
            r = calendar.get(key)
            newer = r and instant(cal['observed_at']) >= instant(saved['calendar_at'])
            kickoff = r['kickoff'] if newer else saved['kickoff']
            finished = r['finished'] if newer else saved['finished']
            cutoff = instant(kickoff)
            changed = cutoff != instant(saved['kickoff']) or finished != saved['finished']
            updates = {}
            feed = sources.get(('get_championship_pressroom', ''))
            missing = []
            audit = False
            for team, old in (saved['pending'] or {}).items():
                anchor = old if old['at'] else None
                source = sources.get(('get_players_from_team', team))
                through = instant(feed['observed_at']) if feed else None
                candidates = [anchor] if anchor else []
                if source and (not anchor or instant(source['observed_at']) != instant(anchor['at'])):
                    at = instant(source['observed_at'])
                    if not anchor or abs(at-cutoff)<abs(instant(anchor['at'])-cutoff) or (through and now>=cutoff and at<=through):
                        players = await self.fact(source)
                        if players is not None:
                            candidates.append(dict(at=source['observed_at'], players=players))
                if not candidates:
                    missing.append(team)
                    continue
                candidates.sort(key=lambda item: abs(instant(item['at'])-cutoff))
                if candidates[0] is not old:
                    updates[team] = candidates[0]
                if now < cutoff:
                    continue
                certified = []
                for item in candidates:
                    if through and through >= max(cutoff, instant(item['at'])):
                        squad = reconstruct(team, item, cutoff, await self.fact(feed), through)
                        if squad is not None:
                            certified.append(dict(item, squad=squad, history_at=feed['observed_at']))
                if certified and all(item['squad'].keys()==certified[0]['squad'].keys() for item in certified):
                    updates[team] = certified[0]
                else:
                    missing.append(team)
                    audit |= bool(through and through>=max(cutoff,instant(candidates[0]['at'])))
            if missing and (not saved.get('recovery_at') or now-instant(saved['recovery_at'])>=timedelta(minutes=5)):
                await self.rpc('recover', **common, p_round=key, p_teams=missing, p_audit=audit)
            if updates or changed:
                await self.rpc('record', **common, p_round=key, p_squads=updates, p_kickoff=kickoff,
                               p_finished=finished, p_calendar_at=cal['observed_at'] if newer else saved['calendar_at'])

        return next_draw

    async def run(self):
        while not self.worker.stop.is_set():
            wake = datetime.now(timezone.utc) + timedelta(minutes=1)
            if self.worker.leader:
                try:
                    for scope in await self.rpc('work'):
                        try:
                            opens = await self.sync(scope, datetime.now(timezone.utc))
                            if opens:
                                wake = min(wake, opens)
                        except Exception:
                            LOG.warning('worker_duels code=scope_sync_failed')
                except Exception:
                    LOG.warning('worker_duels code=work_read_failed')
            try:
                await asyncio.wait_for(self.worker.stop.wait(), max(0.05, (wake-datetime.now(timezone.utc)).total_seconds()))
            except asyncio.TimeoutError:
                pass
