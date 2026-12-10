"""Durable Python acquisition service; R owns existing parsing/accounting semantics."""
from __future__ import annotations
import asyncio
import base64
import contextlib
import gzip
import hashlib
import hmac
import io
import json
import logging
import os
import re
import signal
import ssl
import sys
import time
import uuid
from datetime import datetime, timezone
from email.utils import parsedate_to_datetime
from pathlib import Path
from urllib.parse import urlparse
from zoneinfo import ZoneInfo
import httpx
from worker.striker import LEAGUES, Striker
from nacl.secret import SecretBox

LOG = logging.getLogger('futmondo.worker')
SOURCE = 'https://api.futmondo.com'
READ_PATHS = frozenset('''/1/user/information /2/user/activechampionships /2/championship/teams
/1/userteam/roster /1/userteam/rounds /1/userteam/dreamteam /1/userteam/nightmareteam
/1/userteam/roundlineup /1/userteam/lineup /1/market/players /1/market/myplayers
/1/market/rosterbids /1/player/summary /1/player/fullprofile /2/player/matches
/1/locker/pressroom /2/locker/news /5/league/championshipplayers
/1/league/championshipteams /1/userteam/information /1/userteam/moneymovements
/1/notification/list /1/notification/unread /1/ranking/round /1/ranking/general /1/league/rounds
/1/league/getdtconfig /1/championship/information /1/league/information
/1/league/matches /1/league/players /1/userteam/availables /1/match/list /2/match/fetchmatch /2/league/list /2/league/matches /5/strategy/availables'''.split())
# Database writes are prepared by the existing factual persistence functions only.
FACT_TABLES = frozenset('''championships real_clubs players user_teams user_team_history player_history
market_transactions round_dream_team player_daily_snapshots auction_observations bid_observations
market_observations player_match_observations league_rule_snapshots player_round_history_checks
rival_finance_evidence complete_history_baselines league_context_observations player_membership_observations'''.split())
SECRET_FIELD = re.compile(r'(^|_)(token|password|pwd|authorization|cookie|secret|login|api_?key)($|_)', re.I)
MAX_JSON = 16 * 1024 * 1024
CHUNK = 128 * 1024
STAT_FEEDS = ('get_finished_rounds', 'get_championship_players', 'get_real_clubs')

class WorkerFailure(Exception):
    """Only fixed safe codes may leave a worker boundary."""
    def __init__(self, code, retry_after=0):
        super().__init__(code)
        self.code = code
        self.retry_after = retry_after


def canonical(value):
    return json.dumps(value, sort_keys=True, ensure_ascii=False, separators=(',', ':'), allow_nan=False)


def stamp(epoch=None):
    return datetime.fromtimestamp(time.time() if epoch is None else epoch, timezone.utc).isoformat()


def source_response_rejected(body):
    """Explicit Futmondo application errors are not successful observations."""
    def rejected(value):
        if isinstance(value, str):
            return value.startswith('api.error.')
        if isinstance(value, dict):
            code = value.get('code')
            error = value.get('error')
            return error is True or (isinstance(error, str) and error.startswith('api.error.')) or (isinstance(code, str) and code.startswith('api.error.'))
        return False
    return rejected(body) or (isinstance(body, dict) and rejected(body.get('answer')))


def source_rejection_detail(body):
    """Only bounded machine codes; never messages, IDs, or response bodies."""
    values = [body, body.get('answer') if isinstance(body, dict) else None]
    for value in values:
        candidates = [value] if isinstance(value, str) else (
            [value.get('code'), value.get('error')] if isinstance(value, dict) else [])
        for code in candidates:
            if isinstance(code, str) and len(code) <= 120 and re.fullmatch(
                    r'api\.[a-z_]{1,32}(?:\.[a-z_]{1,32}){1,5}', code, flags=re.ASCII):
                return code
    return 'unclassified'


DB_DIAGNOSTIC_PATHS = FACT_TABLES | frozenset("""worker_accounts worker_jobs worker_chunks
worker_snapshots worker_checkpoints worker_health worker_schedule_policy
rpc/worker_read rpc/worker_read_cached rpc/worker_checkpoint_ack rpc/worker_claim rpc/worker_guard rpc/worker_prepare_source
rpc/worker_checkpoint rpc/worker_write_fact rpc/worker_publish rpc/worker_publish_child
rpc/worker_enqueue_batch rpc/worker_league_refresh rpc/worker_maintenance rpc/worker_cleanup_batch rpc/worker_release rpc/worker_guard_activity rpc/worker_admin_monitor
rpc/clause_observe rpc/clause_cleanup rpc/clause_retire_context rpc/clause_claim
rival_finance_evidence_latest rival_finance_evidence_versions finance_history_states player_round_dataset""".split())


def plain(node):
    """Decode safe R nodes for discovery, never executable R serialization."""
    kind = node['kind']
    if kind == 'null':
        return None
    if kind == 'list':
        values = [plain(x) for x in node['values']]
        return dict(zip(node['names'], values)) if node.get('names') is not None else values
    if kind == 'frame':
        columns = {k: plain(v) for k, v in node['columns'].items()}
        return [{k: (v if isinstance(v, list) else [v])[i] for k, v in columns.items()} for i in range(node['count'])]
    values = node['values']
    return values[0] if len(values) == 1 else values


def assert_factual(value, depth=0):
    if depth > 30:
        raise WorkerFailure('payload_depth')
    if isinstance(value, dict):
        for key, item in value.items():
            if SECRET_FIELD.search(key):
                raise WorkerFailure('credential_in_fact')
            assert_factual(item, depth + 1)
    elif isinstance(value, list):
        for item in value:
            assert_factual(item, depth + 1)


BASKETBALL_SPORTS = frozenset(('basket', 'basketball', 'baloncesto'))


def filter_football_leagues(body):
    """Remove source-identified basketball; do not guess sport from names."""
    answer = body.get('answer') if isinstance(body, dict) else None
    if not isinstance(answer, dict) or not isinstance(answer.get('championships'), list):
        return body
    leagues = {str(x.get('id') or x.get('_id') or ''): x for x in answer.get('leagues', []) if isinstance(x, dict)}
    def supported(champ):
        league = champ.get('league', '')
        lid = str(league.get('id') or league.get('_id') or '') if isinstance(league, dict) else str(league)
        return all(str(sport or '').strip().lower() not in BASKETBALL_SPORTS
                   for sport in (champ.get('sport'), leagues.get(lid, {}).get('sport')))
    answer['championships'] = [x for x in answer['championships'] if isinstance(x, dict) and supported(x)]
    return body


def encrypt_access(auth, account, generation, key):
    payload = canonical(dict(version=1, account_id=account, generation=str(generation), auth=auth))
    return base64.b64encode(SecretBox(bytes.fromhex(key)).encrypt(payload.encode())).decode()


def decrypt_access(account, key):
    try:
        raw = SecretBox(bytes.fromhex(key)).decrypt(base64.b64decode(account['encrypted_token'], validate=True))
        data = json.loads(raw)
        if data['version'] != 1 or data['account_id'] != account['account_id'] or str(data['generation']) != str(account.get('credential_id', '')):
            raise ValueError()
        # Generation is an encryption binding, independent of job-generation increments.
        auth = data['auth']
        if str(auth['userid']) != account['account_id'] or not auth['token']:
            raise ValueError()
        return auth
    except Exception:
        raise WorkerFailure('credential_configuration') from None


def quiet_interval(account, seconds, now=None):
    local = (now or datetime.now(timezone.utc)).astimezone(ZoneInfo(account['timezone']))
    start, end = account['quiet_start'], account['quiet_end']
    quiet = start <= local.hour < end if start < end else (local.hour >= start or local.hour < end) if start > end else False
    return max(seconds, 3600) if quiet else seconds


def pack_snapshot(value):
    assert_factual(value)
    data = canonical(value).encode()
    if len(data) > MAX_JSON:
        raise WorkerFailure('snapshot_size')
    compressed = gzip.compress(data, mtime=0)
    encoded = base64.b64encode(compressed).decode()
    parts = [encoded[i:i + CHUNK] for i in range(0, len(encoded), CHUNK)]
    if len(parts) > 128:
        raise WorkerFailure('snapshot_size')
    return parts, len(data), hashlib.sha256(compressed).hexdigest()


def unpack_snapshot(manifest, chunks):
    if len(chunks) != manifest['parts'] or not 0 < manifest['json_bytes'] <= MAX_JSON:
        raise WorkerFailure('snapshot_incomplete')
    compressed = base64.b64decode(''.join(chunks), validate=True)
    if hashlib.sha256(compressed).hexdigest() != manifest['sha256']:
        raise WorkerFailure('snapshot_corrupt')
    with gzip.GzipFile(fileobj=io.BytesIO(compressed)) as stream:
        raw = stream.read(manifest['json_bytes'] + 1)
    if len(raw) != manifest['json_bytes']:
        raise WorkerFailure('snapshot_size')
    result = json.loads(raw)
    assert_factual(result)
    return result


class Store:
    def __init__(self, client, url, key):
        self.client = client
        self.url = re.sub(r'(/rest/v1)+$', '', url.rstrip('/')) + '/rest/v1/'
        self.headers = {'apikey': key, 'Authorization': 'Bearer ' + key}
        self.diagnostic_times = {}
        self.snapshot_cache = {}
        self.snapshot_cache_bytes = 0
        self.evidence_payloads = {}
        self.evidence_bytes = 0
        self.period_cache = {}
        self.traffic = {}
        self.traffic_started = time.monotonic()

    def diagnostic(self, method, path, status, detail):
        # Fixed endpoint names only: no query filters, identifiers, SQL or bodies.
        endpoint = path if path in DB_DIAGNOSTIC_PATHS else 'other'
        method = method if method in ('GET', 'POST', 'PATCH', 'DELETE') else 'other'
        key = (method, endpoint, status, detail)
        now = time.monotonic()
        if now - self.diagnostic_times.get(key, float('-inf')) < 60:
            return
        if len(self.diagnostic_times) >= 128:
            self.diagnostic_times.pop(next(iter(self.diagnostic_times)))
        self.diagnostic_times[key] = now
        LOG.warning('worker_database method=%s endpoint=%s status=%s detail=%s',
                    method, endpoint, status, detail)

    async def request(self, method, path, **kwargs):
        params = kwargs.get('params')
        fields = {'account_id', 'championship_id', 'competition_id', 'season',
                  'evidence_type', 'source_id', 'observed_at', 'payload'}
        # Only the complete factual-row contract is optimized. Projections, complex
        # filters and alternative headers keep their original request semantics.
        if (method == 'GET' and path == 'rival_finance_evidence_latest' and set(kwargs) == {'params'}
                and isinstance(params, dict) and isinstance(params.get('select'), str)
                and set(params['select'].split(',')) == fields
                and isinstance(params.get('account_id'), str) and params['account_id'].startswith('eq.')
                and len(params['account_id']) > 3
                and set(params) <= fields | {'select', 'limit', 'offset', 'order'}
                and 'payload' not in params
                and isinstance(params.get('order', ''), str)
                and all(term.split('.')[0] in fields - {'payload'}
                        for term in params.get('order', '').split(',') if term)):
            return await self.read_evidence(params)
        return await self.raw_request(method, path, **kwargs)

    async def read_evidence(self, params):
        account = params['account_id'][3:]
        metadata = dict(params, select='account_id,championship_id,competition_id,season,evidence_type,source_id,observed_at,state_id')
        rows = await self.raw_request('GET', 'rival_finance_evidence_versions', params=metadata)
        required = {'account_id', 'championship_id', 'competition_id', 'season',
                    'evidence_type', 'source_id', 'observed_at', 'state_id'}
        if not isinstance(rows, list) or any(not isinstance(row, dict) or set(row) != required or row.get('account_id') != account
                or type(row.get('state_id')) is not int or row['state_id'] <= 0 for row in rows):
            raise WorkerFailure('database_evidence_shape')
        # Capture references so eviction during another request cannot invalidate this read.
        payloads = {row['state_id']: self.evidence_payloads[(account, row['state_id'])]
                    for row in rows if (account, row['state_id']) in self.evidence_payloads}
        missing = sorted({row['state_id'] for row in rows} - payloads.keys())
        for offset in range(0, len(missing), 128):
            ids = missing[offset:offset + 128]
            values = await self.raw_request('GET', 'finance_history_states', params={
                'state_id': 'in.(' + ','.join(map(str, ids)) + ')', 'select': 'state_id,payload', 'limit': len(ids)})
            if (not isinstance(values, list) or len(values) != len(ids)
                    or any(not isinstance(value, dict) or type(value.get('state_id')) is not int
                           or not isinstance(value.get('payload'), dict) for value in values)
                    or {value['state_id'] for value in values} != set(ids)):
                raise WorkerFailure('database_evidence_incomplete')
            for value in values:
                encoded = canonical(value['payload']).encode()
                payloads[value['state_id']] = encoded
                key = (account, value['state_id'])
                if key in self.evidence_payloads:
                    self.evidence_bytes -= len(self.evidence_payloads.pop(key))
                if len(encoded) <= 16 * 1024 * 1024:
                    while self.evidence_payloads and (len(self.evidence_payloads) >= 4096 or
                            self.evidence_bytes + len(encoded) > 16 * 1024 * 1024):
                        self.evidence_bytes -= len(self.evidence_payloads.pop(next(iter(self.evidence_payloads))))
                    self.evidence_payloads[key] = encoded
                    self.evidence_bytes += len(encoded)
        # Fresh identities, ordering and timestamps always come from this DB read.
        # Reused payloads correspond to immutable normalized states, not hash guesses.
        return [dict({key: value for key, value in row.items() if key != 'state_id'},
                     payload=json.loads(payloads[row['state_id']])) for row in rows]

    async def raw_request(self, method, path, **kwargs):
        headers = dict(self.headers, **kwargs.pop('headers', {}))
        try:
            response = await self.client.request(method, self.url + path, headers=headers, **kwargs)
        except httpx.HTTPError as error:
            detail = next((name for cls, name in (
                (httpx.ConnectTimeout, 'connect_timeout'), (httpx.ReadTimeout, 'read_timeout'),
                (httpx.WriteTimeout, 'write_timeout'), (httpx.PoolTimeout, 'pool_timeout'),
                (httpx.ConnectError, 'connect_error'), (httpx.RemoteProtocolError, 'remote_protocol'))
                if isinstance(error, cls)), 'transport_error')
            self.diagnostic(method, path, 'connection', detail)
            raise WorkerFailure('database_connection') from None
        endpoint = path if path in DB_DIAGNOSTIC_PATHS else 'other'
        counters = self.traffic.setdefault(endpoint, [0, 0, 0])
        counters[0] += 1
        counters[1] += len(response.content)
        counters[2] += response.num_bytes_downloaded
        if response.status_code not in range(200, 300):
            detail = 'unknown'
            try:
                payload = response.json()
                code = payload.get('code') if isinstance(payload, dict) else None
                if isinstance(code, str) and re.fullmatch(r'(?:[0-9A-Z]{5}|PGRST[0-9]{3})', code, flags=re.ASCII):
                    detail = code
            except ValueError:
                pass
            self.diagnostic(method, path, response.status_code, detail)
            raise WorkerFailure('database_' + str(response.status_code))
        return response.json() if response.content else None

    def report_traffic(self):
        elapsed = max(1, round(time.monotonic() - self.traffic_started))
        for endpoint, (calls, decoded, wire) in self.traffic.items():
            LOG.info('worker_traffic seconds=%d endpoint=%s calls=%d decoded_bytes=%d wire_body_bytes=%d',
                     elapsed, endpoint, calls, decoded, wire)
        self.traffic.clear()
        self.traffic_started = time.monotonic()

    def evict_snapshot(self, key):
        old = self.snapshot_cache.pop(key, None)
        if old:
            self.snapshot_cache_bytes -= old[1]

    async def read_cached(self, params):
        account = params['p_account']
        versions = dict(params.get('p_versions', {}))
        # Only empty-version worker reads participate. Preserve explicit caller versions.
        wanted = {key for key, version in versions.items() if not version}
        cached = {}
        for key in wanted:
            item = self.snapshot_cache.get((account, key))
            if item:
                cached[key] = item[0]
                versions[key] = item[0]['manifest']['version']
        result = await self.request('POST', 'rpc/worker_read_cached', json=dict(params, p_versions=versions))
        if not isinstance(result, dict):
            return result
        resources = list(result.get('resources', []))
        for item in result.pop('unchanged', []):
            key = item['key']
            old = cached.get(key)
            if old and old['manifest']['version'] == item['manifest']['version']:
                # Latest DB metadata controls expiry/status; only immutable chunks are reused.
                resources.append(dict(item, chunks=old['chunks']))
        present = {item['key'] for item in resources}
        for key in wanted - present:
            self.evict_snapshot((account, key))
        for item in resources:
            key = item['key']
            if key not in wanted:
                continue
            cache_key = (account, key)
            self.evict_snapshot(cache_key)
            if key not in cached or item['chunks'] is not cached[key]['chunks']:
                unpack_snapshot(item['manifest'], item['chunks'])  # Never retain corrupt payloads.
            # Base64 chunks are ASCII. Count without re-encoding the entire payload.
            size = len(canonical({k: v for k, v in item.items() if k != 'chunks'}).encode()) + sum(
                len(chunk) + 4 for chunk in item['chunks']) + 16
            if size > 8 * 1024 * 1024:
                continue
            while self.snapshot_cache and (len(self.snapshot_cache) >= 128 or
                    self.snapshot_cache_bytes + size > 8 * 1024 * 1024):
                self.evict_snapshot(next(iter(self.snapshot_cache)))
            self.snapshot_cache[cache_key] = (item, size)
            self.snapshot_cache_bytes += size
        result['resources'] = resources
        return result

    async def rpc(self, name, **params):
        if name == 'read':
            return await self.read_cached(params)
        return await self.request('POST', 'rpc/worker_' + name, json=params)

    async def account(self, identity):
        rows = await self.request('GET', 'worker_accounts', params={'account_id': 'eq.' + identity, 'limit': '1'})
        if len(rows) != 1:
            raise WorkerFailure('access_revoked')
        return rows[0]

    async def league_periods(self, context):
        league, season = context.get('championship_id'), context.get('season')
        if not league:
            return {}
        # Mirror fm_record_season for legacy launch-season descriptors.
        if not season or season == 'unknown':
            season = '2025-2026'
        key = (league, season)
        now = time.monotonic()
        cached = self.period_cache.get(key)
        if cached and now < cached[0]:
            return cached[1]
        query = dict(championship_id='eq.' + league, season='eq.' + season,
                     select='season,effective_at,first_round,opening_cash,registered_at', order='effective_at.desc', limit=1)
        rows = await self.request('GET', 'league_play_periods', params=query)
        if not isinstance(rows, list) or len(rows) > 1:
            raise WorkerFailure('database_period_shape')
        if rows and (not isinstance(rows[0], dict) or rows[0].get('season') != season
                     or not isinstance(rows[0].get('first_round'), int) or rows[0]['first_round'] < 1
                     or not rows[0].get('effective_at')):
            raise WorkerFailure('database_period_shape')
        result = {league: rows[0]} if rows else {}
        if len(self.period_cache) >= 128 and key not in self.period_cache:
            self.period_cache.pop(next(iter(self.period_cache)))
        self.period_cache[key] = (now + 15, result)
        return result


class Helper:
    def __init__(self, root):
        self.root = root
        self.process = None
        self.stderr_task = None
        self.lock = asyncio.Lock()

    async def start(self):
        # The helper cannot inherit credentials or source authentication from its parent.
        env = {k: v for k, v in os.environ.items() if k in
               ('PATH', 'LANG', 'LC_ALL', 'R_LIBS', 'R_LIBS_USER', 'R_LIBS_SITE', 'R_HOME', 'TMPDIR', 'OPENBLAS_NUM_THREADS', 'OMP_NUM_THREADS')}
        # Only public configuration reaches the R helper.
        env['FUTMONDO_XI_COVERAGE'] = ','.join(LEAGUES) if os.getenv('STRIKER_API_KEY') else 'not_configured'
        env['FUTMONDO_WORKER_HELPER'] = 'true'
        env['FUTMONDO_CLAUSE_OBSERVATIONS_ENABLED'] = 'true' if os.getenv('FUTMONDO_CLAUSE_SCHEDULING_ENABLED', 'false').lower() == 'true' else 'false'
        self.process = await asyncio.create_subprocess_exec('Rscript', '--vanilla', str(self.root / 'worker' / 'helper.R'),
            cwd=str(self.root), env=env, stdin=asyncio.subprocess.PIPE, stdout=asyncio.subprocess.PIPE,
            stderr=asyncio.subprocess.PIPE, limit=24 * 1024 * 1024)
        self.stderr_task = asyncio.create_task(self.discard_stderr())
        first = await asyncio.wait_for(self.process.stdout.readline(), 60)
        if json.loads(first).get('type') != 'ready':
            raise WorkerFailure('helper_startup')

    async def discard_stderr(self):
        # R/parser exception strings can contain private values. Never forward them.
        while await self.process.stderr.read(65536):
            pass

    async def send(self, data):
        self.process.stdin.write((canonical(data) + '\n').encode())
        await self.process.stdin.drain()

    async def run(self, descriptor, exchange):
        async with self.lock:
            if not self.process or self.process.returncode is not None:
                await self.start()
            await self.send({'type': 'run', 'descriptor': descriptor})
            while True:
                line = await asyncio.wait_for(self.process.stdout.readline(), 90)
                if not line:
                    raise WorkerFailure('helper_exit')
                message = json.loads(line)
                if message.get('type') == 'result':
                    return message
                if message.get('type') == 'failure':
                    code = message.get('code')
                    # Only bounded counters and enumerated queue/status labels
                    # may reach logs/database errors; never exception messages.
                    timeout_pattern = (r'finance_timeout_s[01]_b\d{1,4}_q\d{1,4}_o\d{1,4}_t\d{1,4}'
                        r'_ts(?:ready|empty|loading|unavailable|unknown)'
                        + ''.join('_' + kind + r'\d{1,4}' for kind in
                            ('saved', 'seed', 'team', 'lineup', 'ranking', 'notifications', 'ownership', 'ownership_catalog')))
                    safe_timeout = isinstance(code, str) and (code == 'finance_timeout' or re.fullmatch(timeout_pattern, code, flags=re.ASCII))
                    diagnostic_codes = {'resource_parse_codec_class', 'resource_parse_codec_value',
                        'resource_parse_codec_secret', 'resource_parse_incomplete', 'resource_parse_database_shape'}
                    resources = ('get_financial_snapshot|get_acquisition_capacity|get_team_acquisition_capacity|'
                        'get_players_from_team|get_market_players|get_real_clubs|get_user_team_info|get_championships|'
                        'get_championship_players|get_teams|get_lineup_from_team|get_roster_bids|get_my_market_players|'
                        'get_player_summary|get_player_full_profile|get_player_matches|get_player_card_history|'
                        'get_resolved_league_context|get_classification_round_catalog|get_classification_round_ranking|'
                        'get_classification_general_ranking|get_user_team_rounds|get_round_lineup_snapshot|'
                        'classification_ranking|league_finances_calc|'
                        'get_notifications|get_notification_unread|information|activechampionships|teams|roster|rounds|'
                        'dreamteam|nightmareteam|roundlineup|lineup|championshipplayers|championshipteams|players|summary|'
                        'fullprofile|matches|pressroom|news|moneymovements|rosterbids|myplayers|getdtconfig|unread|list|database|read|'
                        'get_player_recent_points|get_championship_pressroom|get_money_movements|get_finished_rounds|'
                        'get_finished_round_catalog|get_round_dreamteam|get_active_championships|read_player_points_history|'
                        'calculate_league_finances|market|real_clubs|championships|team_info|user_team_info|roster_bids|'
                        'my_market_players|acq_capacity|financial_snapshot|player_summary|player_summary_points|'
                        'player_profile|player_matches|notifications_list|notifications_unread')
                    safe_diagnostic = isinstance(code, str) and (code in diagnostic_codes or re.fullmatch(
                        r'resource_parse_(?:http|network|parser|schema|read_budget|unknown)_(?:' + resources + r')(?:_[1-5][0-9]{2})?', code, flags=re.ASCII))
                    raise WorkerFailure(code if safe_timeout or safe_diagnostic else 'resource_parse')
                if message.get('type') not in ('http', 'database', 'persist', 'resource', 'discovery_resource', 'progress', 'history_ack', 'clause_observation', 'club_xi_request', 'club_xi', 'stat_round'):
                    raise WorkerFailure('helper_protocol')
                try:
                    response = await exchange(message)
                except WorkerFailure as error:
                    # Send fixed codes only; do not convert auth/revocation into optional-source success.
                    if error.code.startswith(('purchase_', 'lineup_')) or error.code in ('access_revoked', 'source_authentication', 'source_rate_limited',
                            'context_superseded', 'league_membership_unverified', 'source_context',
                            'source_route_denied', 'credential_in_fact',
                            'snapshot_corrupt', 'snapshot_size', 'snapshot_incomplete') or (error.code == 'source_rejected' and descriptor['handler'] != 'fm_worker_finances') or message['type'] in ('persist', 'progress'):
                        raise
                    response = {'error': error.code}
                await self.send(response)

    async def close(self):
        if self.process and self.process.returncode is None:
            self.process.terminate()
            try:
                await asyncio.wait_for(self.process.wait(), 5)
            except asyncio.TimeoutError:
                self.process.kill()
                await self.process.wait()
        if self.stderr_task:
            await self.stderr_task
        self.process = None


def base_interval_seconds():
    raw = os.getenv('FUTMONDO_WORKER_BASE_INTERVAL_MINUTES', '').strip() or '30'
    if not raw.isascii() or not raw.isdecimal() or int(raw) < 1 or int(raw) > 35791394:
        raise ValueError('FUTMONDO_WORKER_BASE_INTERVAL_MINUTES must be a positive whole number of minutes (maximum 35791394)')
    return int(raw) * 60


class Worker:
    def __init__(self, store, client, key, root):
        self.store, self.client, self.key = store, client, key
        self.club_xi = Striker(client, os.getenv('STRIKER_API_KEY', ''), store)
        self.identity = str(uuid.uuid4())
        self.base_interval = base_interval_seconds()
        self.helpers = [Helper(root) for _ in range(max(1, min(2, int(os.getenv('FUTMONDO_WORKER_LANES', '2')))))]
        self.stop = asyncio.Event()
        self.connections = asyncio.Semaphore(max(1, min(8, int(os.getenv('FUTMONDO_WORKER_CONNECTIONS', '2')))))
        self.request_interval = 1 / max(.1, min(10, float(os.getenv('FUTMONDO_WORKER_ACCOUNT_RPS', '2'))))
        self.leader = False
        self.account_locks = {}
        self.last_request = {}
        self.request_count = self.job_count = 0
        self.source_stamps = {}
        self.source_errors = {}
        self.source_diagnostics = {}
        self.progress_times = {}
        self.progress_ready = set()
        # Only the two reusable factual lanes retain activity. Existing guards
        # sample it; activity changes never create another request or timer.
        self.activities = {}
        self.activity_sequences = {}

    def set_activity(self, owner, phase, route=None, method=None):
        if phase not in ('starting', 'processing', 'source_wait', 'source_request', 'database', 'publishing'):
            phase = 'processing'
        if not isinstance(route, str) or (route not in READ_PATHS and route not in DB_DIAGNOSTIC_PATHS):
            route = None
        if method not in ('GET', 'POST', 'PATCH', 'DELETE') or route is None:
            method = None
        sequence = self.activity_sequences.get(owner, 0) + 1
        self.activity_sequences[owner] = sequence
        self.activities[owner] = dict(phase=phase, route=route, method=method,
                                     started_at=stamp(), sequence=sequence)

    @contextlib.contextmanager
    def activity_scope(self, owner, phase, route=None, method=None):
        previous = self.activities.get(owner)
        self.set_activity(owner, phase, route, method)
        try:
            yield
        finally:
            if previous is None:
                self.activities.pop(owner, None)
            else:
                self.set_activity(owner, previous['phase'], previous['route'], previous['method'])

    def source_reference(self, kind, *values):
        # Stable across restarts with the same server key; resistant to ID guessing.
        return hmac.new(bytes.fromhex(self.key), canonical([kind, *values]).encode(),
                        hashlib.sha256).hexdigest()[:16]

    def log_source_rejection(self, job, owner, route, body, parsed, status):
        query = body.get('query') if isinstance(body.get('query'), dict) else {}
        account = job['account_id']
        league = query.get('championshipId')
        team = query.get('userteamId')
        team_ref = self.source_reference('team', account, league, team) if team else 'missing'
        # Correlate the same request across standalone and finance-parent jobs.
        request_ref = self.source_reference('request', account, route, query)
        now = time.monotonic()
        previous = self.source_diagnostics.pop(request_ref, None)
        count, gap = (previous[0] + 1, round(now - previous[1], 1)) if previous else (1, -1)
        if len(self.source_diagnostics) >= 512:
            self.source_diagnostics.pop(next(iter(self.source_diagnostics)))
        self.source_diagnostics[request_ref] = (count, now)
        handler = job['descriptor'].get('handler', '')
        if not isinstance(handler, str) or not re.fullmatch(r'(?:get_|read_|fm_worker_)[a-z_]{1,64}', handler):
            handler = 'unknown'
        context = job['descriptor'].get('context', {})
        args = job['descriptor'].get('args', {})
        args = args if isinstance(args, dict) else {}
        def matches(value):
            return 'missing' if not value or not team else ('yes' if value == team else 'no')
        answer = parsed.get('answer')
        error_flag = parsed.get('error') is True or (isinstance(answer, dict) and answer.get('error') is True)
        attempts = job.get('attempts')
        attempts = attempts if type(attempts) is int and 0 <= attempts <= 1000000 else -1
        LOG.warning('worker_source route=%s status=%d detail=%s error_flag=%s handler=%s '
                    'team_ref=%s request_ref=%s job_ref=%s run_ref=%s process_count=%d gap_seconds=%s '
                    'job_attempt=%d team_context=%s team_argument=%s',
                    route, status, source_rejection_detail(parsed), error_flag, handler,
                    team_ref, request_ref, self.source_reference('job', account, job['resource_key']),
                    self.source_reference('run', account, job.get('run_id', owner)), count, gap,
                    attempts, matches(context.get('user_team_id')), matches(args.get('user_team_id')))

    async def guard(self, job, owner, checkpoint=None):
        if owner not in self.activities:
            self.set_activity(owner, 'processing')
        activity = dict(self.activities[owner], run_id=job.get('run_id'))
        valid = await self.store.rpc('guard_activity', p_account=job['account_id'], p_key=job['resource_key'],
            p_owner=owner, p_generation=job['generation'], p_checkpoint=checkpoint, p_activity=activity)
        if not valid:
            raise WorkerFailure('access_revoked')

    async def source(self, job, owner, message):
        with self.activity_scope(owner, 'processing'):
            return await self._source(job, owner, message)

    async def _source(self, job, owner, message):
        url = urlparse(message['url'])
        if url.scheme != 'https' or url.netloc != 'api.futmondo.com' or url.path not in READ_PATHS or url.query or url.fragment:
            raise WorkerFailure('source_route_denied')
        body = message['body']
        if isinstance(body, str):
            body = json.loads(body)
        request_identity = dict(path=url.path, body=body)
        period = (job.get('league_periods') or {}).get(job['descriptor']['context'].get('championship_id'))
        if period:
            request_identity['league_period'] = period['effective_at']
        if job.get('league_refresh_at'):
            request_identity['league_refresh_at'] = job['league_refresh_at']
        request_key = hashlib.sha256(canonical(request_identity).encode()).hexdigest()
        self.set_activity(owner, 'database', 'rpc/worker_prepare_source', 'POST')
        prepared = await self.store.rpc('prepare_source', p_account=job['account_id'], p_key=job['resource_key'],
            p_owner=owner, p_generation=job['generation'], p_request=request_key)
        if not isinstance(prepared, dict) or not isinstance(prepared.get('account'), dict):
            raise WorkerFailure('access_revoked')
        account = prepared['account']
        limit = account.get('rate_limited_until')
        if limit:
            delay = datetime.fromisoformat(limit.replace('Z', '+00:00')).timestamp() - time.time()
            if delay > 0:
                raise WorkerFailure('source_rate_limited', delay)
        auth = decrypt_access(account, self.key)
        if not self.is_admitted(account, auth):
            raise WorkerFailure('access_revoked')
        body['header'] = {'token': auth['token'], 'userid': auth['userid']}
        query_league = str((body.get('query') or {}).get('championshipId', ''))
        expected = job['descriptor']['context'].get('championship_id', '')
        if query_league and expected and query_league != expected:
            raise WorkerFailure('source_context')
        if query_league in account['excluded_leagues']:
            raise WorkerFailure('access_revoked')
        if expected and expected not in account.get('verified_leagues', {}):
            raise WorkerFailure('league_membership_unverified')
        membership = account.get('verified_leagues', {}).get(expected, {})
        if isinstance(membership, dict):
            for dimension in ('competition_id', 'season', 'scoring_version'):
                selected = job['descriptor']['context'].get(dimension, 'unknown')
                current = membership.get(dimension, 'unknown')
                if selected != 'unknown' and current != 'unknown' and selected != current:
                    raise WorkerFailure('context_superseded')
        cached = prepared.get('checkpoint')
        if cached:
            response = unpack_snapshot(cached['manifest'], cached['chunks'])
            if url.path == '/2/user/activechampionships':
                response['body'] = filter_football_leagues(response['body'])
            if not source_response_rejected(response['body']):
                self.source_stamps.setdefault(owner, []).append(response['observed_at'])
                return response
            # Older workers checkpointed HTTP-200 application errors. Retain
            # that diagnostic record, but acquire a new source response rather
            # than replaying the same rejection forever after a parser failure.
        self.set_activity(owner, 'source_wait', url.path, 'POST')
        lock = self.account_locks.setdefault(job['account_id'], asyncio.Lock())
        async with lock, self.connections:
            for attempt in range(3):
                self.set_activity(owner, 'source_wait', url.path, 'POST')
                delay = self.request_interval - (time.monotonic() - self.last_request.get(job['account_id'], 0))
                if delay > 0:
                    await asyncio.sleep(delay)
                self.set_activity(owner, 'source_request', url.path, 'POST')
                # Same authorization request as before, now immediately before
                # dispatch and carrying its bounded activity sample.
                await self.guard(job, owner)
                self.last_request[job['account_id']] = time.monotonic()
                self.request_count += 1
                try:
                    async def bounded_request():
                        async with self.client.stream('POST', SOURCE + url.path, json=body, follow_redirects=False) as stream:
                            headers = {'Retry-After': stream.headers.get('Retry-After', '')}
                            content = bytearray()
                            if stream.status_code in range(200, 300):
                                async for piece in stream.aiter_bytes():
                                    content.extend(piece)
                                    if len(content) > MAX_JSON:
                                        raise WorkerFailure('source_size')
                            return httpx.Response(stream.status_code, content=bytes(content), headers=headers)
                    response = await asyncio.wait_for(bounded_request(), 15)
                except (httpx.HTTPError, asyncio.TimeoutError):
                    response = None
                self.set_activity(owner, 'processing')
                if response is not None and response.status_code == 429:
                    retry = response.headers.get('Retry-After', '')
                    try:
                        delay = float(retry)
                    except ValueError:
                        try:
                            delay = parsedate_to_datetime(retry).timestamp() - time.time()
                        except (ValueError, TypeError, OverflowError):
                            delay = 60
                    delay = max(1, delay)
                    self.set_activity(owner, 'database', 'worker_accounts', 'PATCH')
                    await self.store.request('PATCH', 'worker_accounts', params={'account_id': 'eq.' + job['account_id'],
                        'generation': 'eq.' + str(job['generation'])}, json={'rate_limited_until': stamp(time.time() + delay)})
                    raise WorkerFailure('source_rate_limited', delay)
                if response is not None and response.status_code == 401:
                    failure = WorkerFailure('source_authentication')
                    failure.credential_id = account.get('credential_id')
                    raise failure
                if response is not None and response.status_code in range(200, 300):
                    if len(response.content) > MAX_JSON:
                        raise WorkerFailure('source_size')
                    # Never persist or forward echoed authentication envelopes.
                    try:
                        parsed = response.json()
                    except ValueError:
                        raise WorkerFailure('source_parse') from None
                    if not isinstance(parsed, dict):
                        raise WorkerFailure('source_schema')
                    parsed.pop('header', None)
                    parsed.pop('query', None)
                    if url.path == '/2/user/activechampionships':
                        parsed = filter_football_leagues(parsed)
                    assert_factual(parsed)
                    if source_response_rejected(parsed):
                        self.log_source_rejection(job, owner, url.path, body, parsed, response.status_code)
                        failure = WorkerFailure('source_rejected')
                        failure.source_route = url.path
                        raise failure
                    answer = {'status': response.status_code, 'body': parsed, 'observed_at': stamp()}
                    parts, size, digest = pack_snapshot(answer)
                    self.set_activity(owner, 'database', 'rpc/worker_checkpoint_ack', 'POST')
                    await self.store.rpc('checkpoint_ack', p_account=job['account_id'], p_key=job['resource_key'],
                        p_owner=owner, p_generation=job['generation'], p_request=request_key,
                        p_response={'manifest': dict(parts=len(parts), json_bytes=size, sha256=digest), 'chunks': parts})
                    self.source_stamps.setdefault(owner, []).append(answer['observed_at'])
                    return answer
                if response is not None and response.status_code not in (408, 429, 500, 502, 503, 504):
                    raise WorkerFailure('source_' + str(response.status_code))
                if attempt == 2:
                    raise WorkerFailure('source_transient')
                retry = response.headers.get('Retry-After', '') if response is not None else ''
                self.set_activity(owner, 'source_wait', url.path, 'POST')
                await asyncio.sleep(min(30, max(1, int(retry))) if retry.isdigit() else .5 * 2 ** attempt)
        raise WorkerFailure('source_transient')

    def is_admitted(self, account, auth):
        admin = os.getenv('admin', '').strip().lower()
        return not getattr(self, 'admission_blocked', True) or bool(admin and auth.get('user_name', '').strip().lower() == admin)

    async def exchange(self, job, owner, message):
        kind = message.get('type')
        route = 'rpc/worker_read' if kind in ('resource', 'history_ack', 'discovery_resource') else message.get('table')
        phase = 'database' if kind in ('database', 'persist', 'resource', 'history_ack', 'discovery_resource') else 'processing'
        method = 'GET' if kind == 'database' else 'POST'
        if kind == 'persist':
            route = 'rpc/worker_write_fact'
        with self.activity_scope(owner, phase, route, method):
            return await self._exchange(job, owner, message)

    async def _exchange(self, job, owner, message):
        # These operations authorize atomically in their own RPC. Read-only
        # bridges retain their guard; heartbeat renewal remains independent.
        if message['type'] not in ('http', 'persist', 'progress', 'clause_observation'):
            await self.guard(job, owner)
        if message['type'] == 'progress':
            if job['descriptor']['handler'] != 'fm_worker_finances':
                raise WorkerFailure('helper_protocol')
            now = time.monotonic()
            ready = message['result'].get('ready') is True
            final_preview = ready and owner not in self.progress_ready
            if not final_preview and now - self.progress_times.get(owner, float('-inf')) < 15:
                return {'ok': True, 'published': False}
            result = dict(message['result'], status='partial', completeness='partial')
            # The same scoped descriptor publishes a preview without settling
            # its parent lease; final publication still certifies completion.
            await self.publish(job, owner, result, child=job['descriptor'])
            self.progress_times[owner] = now
            if ready:
                self.progress_ready.add(owner)
            return {'ok': True, 'published': True}
        if message['type'] == 'stat_round':
            scope = job['descriptor']['context']
            if job['descriptor']['handler'] != 'get_lineup_match_details' or message['action'] not in ('work', 'open', 'record'):
                raise WorkerFailure('helper_protocol')
            if any(scope.get(k) in (None, '', 'unknown') for k in ('competition_id', 'scoring_version', 'season')):
                return {}
            return await self.store.request('POST', 'rpc/stat_sync', json=dict(p_league=scope['championship_id'],
                p_season=scope['season'], p_competition=scope['competition_id'], p_scoring=scope['scoring_version'],
                p_action=message['action'], p_data=message['data']))
        if message['type'] in ('club_xi_request', 'club_xi'):
            descriptor = job['descriptor']
            if descriptor['handler'] != 'get_club_lineups' or descriptor['args'].get('manual_only') is not True:
                raise WorkerFailure('source_route_denied')
            if message['type'] == 'club_xi_request':
                request = await self.store.rpc('take_club_lineup', p_account=job['account_id'],
                    p_key=job['resource_key'], p_owner=owner, p_generation=job['generation'])
                job['_club_xi_request'] = request
                return {'request': request}
            request = job.pop('_club_xi_request', None)
            fixture = message['fixture']
            if (not request or request.get('competition_id') != descriptor['context']['competition_id'] or
                    any(request.get(k) != fixture.get(k) for k in ('match_id','round_id','kickoff'))):
                raise WorkerFailure('source_route_denied')
            async with self.connections:
                if time.time() >= fixture['unix']:
                    return {'status': 'outside_window'}
                return await self.club_xi.check(descriptor['context']['competition_id'], fixture,
                                                message['players'], message.get('clubs') or {})
        if message['type'] == 'clause_observation':
            if os.getenv('FUTMONDO_CLAUSE_SCHEDULING_ENABLED', 'false').lower() != 'true':
                return {'ok': True}
            assert_factual(message.get('player'))
            ok = await self.store.request('POST', 'rpc/clause_observe', json=dict(p_account=job['account_id'],
                p_key=job['resource_key'], p_owner=owner, p_generation=job['generation'], p_context=message['context'],
                p_player=message['player'], p_observed=message['observed_at']))
            return {'ok': bool(ok)}
        if message['type'] == 'http':
            try:
                return await self.source(job, owner, message)
            except WorkerFailure as error:
                route = getattr(error, 'source_route', '')
                suffix = '_' + route.strip('/').replace('/', '_') if route in READ_PATHS else ''
                self.source_errors.setdefault(owner, set()).add(error.code + suffix)
                raise
        if message['type'] in ('resource', 'history_ack', 'discovery_resource'):
            descriptor = message['descriptor']
            if message['type'] == 'history_ack' and descriptor.get('handler') != 'get_championship_pressroom':
                raise WorkerFailure('resource_context')
            discovery = message['type'] == 'discovery_resource'
            match_snapshot = (discovery and job['descriptor']['handler'] == 'get_lineup_match_details'
                              and descriptor.get('handler') in ('get_finished_rounds', 'get_lineup_match_details', 'get_championship_players', 'get_real_clubs'))
            xi_snapshot = (discovery and job['descriptor']['handler'] == 'get_club_lineups' and
                           descriptor.get('handler') in ('get_finished_rounds', 'get_club_lineups', 'get_championship_players'))
            # Player-only saved profiles can disambiguate a named footballer from the club roster.
            profile = (discovery and job['descriptor']['handler'] == 'get_club_lineups'
                       and descriptor.get('handler') == 'get_player_full_profile'
                       and descriptor['context'].get('player_id') == descriptor['args'].get('player_id')
                       and not descriptor['context'].get('championship_id'))
            if discovery and not match_snapshot and not xi_snapshot and not profile and descriptor.get('handler') not in (
                    'get_active_championships', 'get_classification_round_catalog',
                    'get_players_from_team', 'get_championship_pressroom', 'get_championship_players'):
                raise WorkerFailure('resource_context')
            scope = descriptor['context']
            job_scope = job['descriptor']['context']
            if (scope['account_id'] != job['account_id'] or
                    (scope.get('championship_id') and scope['championship_id'] != job_scope.get('championship_id')) or
                    ((match_snapshot or xi_snapshot) and canonical(scope) != canonical(job_scope))):
                raise WorkerFailure('resource_context')
            result = await self.store.rpc('read', p_account=job['account_id'],
                p_versions={descriptor['resource_key']: ''})
            if isinstance(result, dict):
                for item in result.get('resources', []):
                    manifest = item['manifest']
                    if canonical(manifest['context']) != canonical(scope):
                        continue
                    if message['type'] == 'history_ack':
                        # Only acknowledged immutable fact fingerprints may be
                        # reused from expired data; no stale source rows escape.
                        value = unpack_snapshot(manifest, item['chunks'])
                        metadata = value.get('meta', {})
                        return {k: metadata[k] for k in ('history_write_ack', 'locker_write_ack') if k in metadata}
                    match_replay = (match_snapshot and descriptor['handler'] == 'get_lineup_match_details'
                                    and descriptor['resource_key'] == job['resource_key'])
                    if manifest['status'] not in ('ok', 'empty') and not (match_replay and manifest['status'] == 'partial'):
                        continue
                    if discovery:
                        # A past successful roster/calendar still identifies
                        # work to schedule. It is never a fresh acquisition or
                        # authority for an action, and must not backdate a new
                        # source response in the parent query.
                        if (manifest.get('handler') != descriptor['handler'] or
                                manifest.get('resource_key') != descriptor['resource_key'] or
                                datetime.fromisoformat(manifest['observed_at'].replace('Z', '+00:00')).timestamp() > time.time()):
                            continue
                        return {'value': unpack_snapshot(manifest, item['chunks']),
                                'observed_at': manifest['observed_at'], 'valid_until': manifest.get('valid_until'), 'discovery_only': True}
                    if datetime.fromisoformat(manifest['valid_until'].replace('Z', '+00:00')).timestamp() <= time.time():
                        continue
                    refresh_at = job.get('league_refresh_at')
                    if refresh_at and (job['descriptor']['handler'] in {
                            'get_classification_round_catalog', 'get_finished_rounds', 'get_mvp_saved_catalog'
                    } or descriptor['handler'] in {
                            'get_user_team_info', 'get_market_players', 'get_players_from_team',
                            'get_championship_pressroom', 'get_championship_players', 'get_roster_bids',
                            'get_my_market_players', 'get_player_summary', 'get_team_acquisition_capacity',
                            'get_acquisition_capacity', 'get_financial_snapshot'}):
                        if datetime.fromisoformat(manifest['observed_at']) < datetime.fromisoformat(refresh_at):
                            continue
                    value = unpack_snapshot(manifest, item['chunks'])
                    self.source_stamps.setdefault(owner, []).append(manifest['checked_at'])
                    return {'value': value, 'observed_at': manifest['observed_at']}
            return {'value': None}
        table = message.get('table', '')
        if not re.fullmatch('[a-z_]+', table) or table.startswith('worker_') or table in ('remembered_logins',):
            raise WorkerFailure('database_route_denied')
        if message['type'] == 'database':
            return {'rows': await self.store.request('GET', table, params=message.get('query', {}))}
        if table not in FACT_TABLES:
            raise WorkerFailure('fact_table_denied')
        payload = message['payload']
        assert_factual(payload)
        conflict = message.get('conflict')
        if conflict is not None and not re.fullmatch('[a-z_,]+', conflict):
            raise WorkerFailure('fact_conflict')
        for row in payload if isinstance(payload, list) else [payload]:
            if 'account_id' in row and row['account_id'] != job['account_id']:
                raise WorkerFailure('fact_account')
            cid = row.get('championship_id')
            if cid and cid != job['descriptor']['context'].get('championship_id') and job['descriptor']['handler'] != 'get_active_championships':
                raise WorkerFailure('fact_league')
        observed = min(self.source_stamps.get(owner, [stamp()]))
        acknowledged = await self.store.rpc('write_fact', p_account=job['account_id'], p_key=job['resource_key'],
            p_owner=owner, p_generation=job['generation'], p_table=table, p_payload=payload,
            p_conflict=conflict, p_ignore=bool(message.get('ignore')), p_observed=observed)
        if not acknowledged:
            raise WorkerFailure('access_revoked')
        return {'ok': True}

    async def sync_published_stats(self, descriptor, helper):
        scope = descriptor['context']
        if any(scope.get(k) in (None, '', 'unknown') for k in ('championship_id', 'season', 'competition_id', 'scoring_version')):
            return
        def sync(action, data):
            return self.store.request('POST', 'rpc/stat_sync', json=dict(p_league=scope['championship_id'],
                p_season=scope['season'], p_competition=scope['competition_id'], p_scoring=scope['scoring_version'],
                p_action=action, p_data=data))

        handler = descriptor['handler']
        work = await sync('work', dict(feed=handler))
        if not work.get('open') and not (handler == 'get_finished_rounds' and work.get('rounds')):
            return
        required = STAT_FEEDS if work.get('open') else ('get_finished_rounds',)
        async def read_feeds(message):
            keys = message.get('data')
            if (message.get('type') != 'stat_round' or message.get('action') != 'read_feeds' or
                    not isinstance(keys, dict) or set(keys) != set(required) or
                    keys.get(handler) != descriptor['resource_key']):
                raise WorkerFailure('source_context')
            # Re-read committed metadata together. A concurrent refresh can expire even the
            # triggering write, and another lane may just have published the last sibling.
            saved = await self.store.rpc('read', p_account=scope['account_id'], p_versions=dict.fromkeys(keys.values(), ''))
            now = time.time()
            feeds = {}
            for item in saved['resources']:
                m = item['manifest']
                name = m['handler']
                if (keys.get(name) == m['resource_key'] and m['context'] == scope and m['status'] == 'ok' and
                        m.get('valid_until') and datetime.fromisoformat(m['observed_at'].replace('Z', '+00:00')).timestamp() <= now <
                        datetime.fromisoformat(m['valid_until'].replace('Z', '+00:00')).timestamp()):
                    feeds[name] = dict(value=unpack_snapshot(m, item['chunks']), observed_at=m['observed_at'], valid_until=m['valid_until'])
            return feeds

        projected = await helper.run(dict(handler='stat_published_feeds', context=scope,
            work={k: work.get(k) for k in ('open', 'rounds', 'preferred')}), read_feeds)
        if projected.get('calendar'):
            await sync('record', dict(calendar=projected['calendar'], calendar_at=projected['calendar_at'], matches=[]))
        if projected.get('opening'):
            await sync('open', projected['opening'])

    async def publish(self, job, owner, result, child=None, helper=None):
        with self.activity_scope(owner, 'publishing'):
            return await self._publish(job, owner, result, child, helper)

    async def _publish(self, job, owner, result, child=None, helper=None):
        await self.guard(job, owner)
        if self.source_errors.get(owner) and not self.source_stamps.get(owner):
            raise WorkerFailure('source_unavailable')
        descriptor = child or job['descriptor']
        resource_key = descriptor['resource_key']
        parts, size, digest = pack_snapshot(result['value'])
        version = str(uuid.uuid4())
        for offset in range(0, len(parts), 4):
            if offset:
                await self.guard(job, owner)
            batch = [dict(account_id=job['account_id'], resource_key=resource_key,
                version=version, part=i, data=parts[i]) for i in range(offset, min(offset + 4, len(parts)))]
            self.set_activity(owner, 'publishing', 'worker_chunks', 'POST')
            await self.store.request('POST', 'worker_chunks', json=batch, headers={'Prefer': 'resolution=ignore-duplicates'})
        if os.getenv('FUTMONDO_CLAUSE_SCHEDULING_ENABLED', 'false').lower() == 'true' and descriptor['handler'] == 'get_resolved_league_context':
            context = plain(result['value'])
            if isinstance(context, dict) and context.get('account_id') == job['account_id']:
                await self.store.request('POST', 'rpc/clause_retire_context', json=dict(
                    p_context=context, p_observed=result.get('observed_at', stamp())))
        checked = result.get('checked_at', stamp())
        observed = result.get('observed_at')
        if observed is None:
            observed = min(self.source_stamps.get(owner, [checked]),
                key=lambda x: datetime.fromisoformat(x.replace('Z', '+00:00')))
        # The R result carries this resource's source time. Unrelated older
        # children in the same composite must not backdate a fresh sibling.
        checked = min((observed, checked), key=lambda x: datetime.fromisoformat(x.replace('Z', '+00:00')))
        # Child display projections carry the R resource policy and any stricter
        # original deadline. Publication never renews the source observation.
        transfer_projection = (child is not None and
                               job['descriptor']['handler'] == 'get_championship_pressroom' and
                               descriptor['handler'] == 'get_championship_transfer_amounts')
        interval = (job['interval_seconds'] if not child or transfer_projection
                    else result.get('interval_seconds', 60))
        if type(interval) not in (int, float) or not 0 < interval <= 2147483647:
            raise WorkerFailure('snapshot_deadline')
        deadline = datetime.fromisoformat(checked.replace('Z', '+00:00')).timestamp() + interval
        if result.get('valid_until') is not None:
            try:
                declared = datetime.fromisoformat(result['valid_until'].replace('Z', '+00:00')).timestamp()
            except (AttributeError, TypeError, ValueError):
                raise WorkerFailure('snapshot_deadline')
            deadline = min(deadline, declared)
        # Refresh cadence and manual-action validity are separate; a snapshot never authorizes a trade.
        manifest = dict(context=descriptor['context'], version=version, parts=len(parts), json_bytes=size, sha256=digest,
            checked_at=checked, observed_at=observed, valid_until=stamp(deadline),
            completeness=result.get('completeness', 'unknown'), status=result.get('status', 'ok'))
        if self.source_errors.get(owner) and (not child or transfer_projection or resource_key == job['resource_key']):
            manifest.update(status='partial', completeness='partial', error=','.join(sorted(self.source_errors[owner])))
        if not child and job['descriptor']['handler'] == 'get_active_championships':
            value = plain(result['value'])
            manifest['memberships'] = {}
            for league in value.get('championships', []):
                cid = str(league.get('id') or league.get('_id') or '')
                if cid:
                    context = next((d['context'] for d in result.get('discoveries', []) if d['context']['championship_id'] == cid), {})
                    manifest['memberships'][cid] = {k: context.get(k, 'unknown') for k in ('competition_id', 'season', 'scoring_version')}
        if not child:
            manifest['full_audit'] = bool(job.get('_full_audit'))
        if child:
            self.set_activity(owner, 'publishing', 'rpc/worker_publish_child', 'POST')
            if not await self.store.rpc('publish_child', p_account=job['account_id'], p_parent=job['resource_key'],
                    p_owner=owner, p_generation=job['generation'], p_descriptor=descriptor, p_manifest=manifest):
                raise WorkerFailure('access_revoked')
            return
        for resource in result.get('resources', []):
            if resource['descriptor']['resource_key'] != job['resource_key']:
                await self.publish(job, owner, resource, child=resource['descriptor'])
        self.set_activity(owner, 'publishing', 'rpc/worker_publish', 'POST')
        if not await self.store.rpc('publish', p_account=job['account_id'], p_key=job['resource_key'], p_owner=owner,
                                    p_generation=job['generation'], p_manifest=manifest):
            raise WorkerFailure('access_revoked')
        if helper is not None and descriptor['handler'] in STAT_FEEDS and manifest['status'] == 'ok':
            try:
                await self.sync_published_stats(descriptor, helper)
            except Exception:
                # The factual write succeeded. Retry the projection on the next feed,
                # and reset its private helper in case a response was interrupted.
                LOG.warning('worker_stats_round code=projection_pending')
                await helper.close()
        score_check = result.get('score_check_at')
        if (descriptor['handler'] == 'get_finished_rounds' and type(score_check) in (float, int)
                and 0 < score_check < time.time() + job['interval_seconds']):
            # Only advance this successfully published run. Preserve an earlier
            # manual refresh, a renewed generation or a subsequently claimed job.
            due = stamp(max(time.time() + 60, score_check))
            await self.store.request('PATCH', 'worker_jobs', params={
                'account_id': 'eq.' + job['account_id'], 'resource_key': 'eq.' + resource_key,
                'generation': 'eq.' + str(job['generation']), 'started_at': 'eq.' + job['started_at'],
                'owner': 'is.null', 'due_at': 'gt.' + due}, json={'due_at': due})
        await self.enqueue_discoveries(job, owner, result.get('discoveries', []))
        self.job_count += 1

    async def enqueue_discoveries(self, job, owner, discoveries):
        # Thousands of sequential RPCs can occupy both acquisition lanes for
        # minutes after their parent lease has ended. Keep each durable write
        # bounded and acknowledged, without mutating helper descriptors.
        batch, size = [], 0
        candidates = {}
        live_lineups = []
        async def flush():
            self.set_activity(owner, 'publishing', 'rpc/worker_enqueue_batch', 'POST')
            acknowledged = await self.store.rpc('enqueue_batch', p_account=job['account_id'],
                p_owner=owner, p_generation=job['generation'], p_descriptors=batch)
            if type(acknowledged) is not int or not 0 <= acknowledged <= len(batch):
                raise WorkerFailure('discovery_unacknowledged')
        for descriptor in discoveries:
            descriptor = dict(descriptor)
            if descriptor.pop('live_owned_lineup', False):
                assert_factual(descriptor)
                if (job['descriptor']['handler'] == 'get_finished_rounds'
                        and descriptor['handler'] == 'get_round_lineup_snapshot'
                        and descriptor['context']['championship_id'] == job['descriptor']['context']['championship_id']):
                    live_lineups.append(descriptor['resource_key'])
                continue
            if descriptor.pop('transfer_candidate', False) and job.get('league_refresh_at'):
                context = descriptor['context']
                candidates.setdefault(context['user_team_id'], set()).add(context['player_id'])
            assert_factual(descriptor)
            encoded_size = len(canonical(descriptor).encode())
            if encoded_size > 262144:
                raise WorkerFailure('discovery_size')
            if batch and (len(batch) >= 128 or size + encoded_size > 512 * 1024):
                await flush()
                batch, size = [], 0
            batch.append(descriptor)
            size += encoded_size
        if batch:
            await flush()
        # Reuse the existing lane and its coalesced refresh marker. A fresh,
        # leased, failed, or already queued lineup requires no scheduling write.
        for key in live_lineups:
            requested = stamp()
            await self.store.request('PATCH', 'worker_jobs', params={
                'account_id': 'eq.' + job['account_id'], 'resource_key': 'eq.' + key,
                'generation': 'eq.' + str(job['generation']), 'owner': 'is.null',
                'last_error': 'is.null', 'league_refresh_at': 'is.null',
                'checked_at': 'lt.' + stamp(time.time() - 300)},
                json={'league_refresh_at': requested, 'requested_at': requested, 'due_at': requested})
        for team, players in candidates.items():
            ids = sorted(players)
            for start in range(0, len(ids), 64):
                self.set_activity(owner, 'publishing', 'rpc/worker_league_refresh', 'POST')
                await self.store.rpc('league_refresh', p_account=job['account_id'],
                    p_league=job['descriptor']['context']['championship_id'], p_team=team,
                    p_players=ids[start:start + 64], p_core=False, p_observed_request=job['league_refresh_at'])

    async def lane(self, index):
        owner = self.identity + ':' + str(index)
        while not self.stop.is_set():
            job = None
            try:
                if not self.leader:
                    await asyncio.sleep(1)
                    continue
                job = await self.store.rpc('claim', p_owner=owner, p_foreground=index == 1)
                if not job:
                    await asyncio.sleep(30)
                    continue
                self.set_activity(owner, 'starting')
                await self.guard(job, owner)
                self.source_stamps[owner] = []
                self.source_errors[owner] = set()
                self.progress_times.pop(owner, None)
                self.progress_ready.discard(owner)
                async def renew():
                    while True:
                        await asyncio.sleep(15)
                        await self.guard(job, owner)
                renewal = asyncio.create_task(renew())
                run_descriptor = json.loads(canonical(job['descriptor']))
                job['league_periods'] = await self.store.league_periods(run_descriptor['context'])
                run_descriptor['league_periods'] = job['league_periods']
                if job.get('league_refresh_at'):
                    run_descriptor['league_refresh'] = True
                    run_descriptor['refresh_after'] = job['league_refresh_at']
                audit = job.get('last_audit_at')
                job['_full_audit'] = job['descriptor']['handler'] == 'get_championship_pressroom' and (not audit or
                    time.time() - datetime.fromisoformat(audit.replace('Z', '+00:00')).timestamp() >= 86400)
                if job['_full_audit']:
                    run_descriptor['args']['full_audit'] = True
                self.set_activity(owner, 'processing')
                run = asyncio.create_task(self.helpers[index].run(run_descriptor, lambda m: self.exchange(job, owner, m)))
                try:
                    done, _ = await asyncio.wait([run, renewal], return_when=asyncio.FIRST_COMPLETED)
                    if renewal in done:
                        await renewal
                    result = await run
                    renewal.cancel()
                    with contextlib.suppress(asyncio.CancelledError):
                        await renewal
                    await self.publish(job, owner, result, helper=self.helpers[index])
                finally:
                    renewal.cancel()
                    with contextlib.suppress(asyncio.CancelledError):
                        await renewal
                    if not run.done():
                        run.cancel()
                        with contextlib.suppress(asyncio.CancelledError):
                            await run
                        await self.helpers[index].close()
            except asyncio.CancelledError:
                raise
            except Exception as error:
                code = error.code if isinstance(error, WorkerFailure) else 'worker_internal'
                handler = job.get('descriptor', {}).get('handler') if job else None
                if not isinstance(handler, str) or not re.fullmatch(r'(?:get_|read_)[a-z][a-z0-9_]{0,79}|fm_worker_finances', handler, flags=re.ASCII):
                    handler = 'unknown'
                route = getattr(error, 'source_route', '')
                route = route if route in READ_PATHS else 'unknown'
                LOG.warning('worker_job code=%s handler=%s lane=%d route=%s', code, handler, index, route)
                await self.helpers[index].close()
                if job:
                    with contextlib.suppress(Exception):
                        if code == 'source_authentication':
                            await self.store.request('PATCH', 'worker_accounts', params={'account_id': 'eq.' + job['account_id'],
                                'generation': 'eq.' + str(job['generation']),
                                'credential_id': 'eq.' + str(getattr(error, 'credential_id', ''))}, json={'auth_status': 'reauthorize'})
                        if code in ('context_superseded', 'league_membership_unverified'):
                            await self.store.request('DELETE', 'worker_jobs', params={'account_id': 'eq.' + job['account_id'],
                                'resource_key': 'eq.' + job['resource_key'], 'owner': 'eq.' + owner})
                        await self.store.request('PATCH', 'worker_jobs', params={'account_id': 'eq.' + job['account_id'],
                            'resource_key': 'eq.' + job['resource_key'], 'owner': 'eq.' + owner},
                            json={'owner': None, 'lease_until': None, 'last_error': code,
                                  'due_at': stamp(time.time() + max(getattr(error, 'retry_after', 0), min(3600, 15 * 2 ** min(job['attempts'], 8))))})
                await asyncio.sleep(2)
            finally:
                self.activities.pop(owner, None)

    async def maintenance(self):
        previous_state = None
        while not self.stop.is_set():
            try:
                health = await self.store.rpc('maintenance', p_owner=self.identity,
                    p_base_interval=self.base_interval, p_requests=self.request_count, p_jobs=self.job_count)
                self.leader = health['leader']
                self.admission_blocked = not health['admitted']
                state = (self.leader, not self.admission_blocked)
                if state != previous_state:
                    LOG.info('worker_schedule leader=%s admitted=%s base_interval_minutes=%d',
                             state[0], state[1], self.base_interval // 60)
                    previous_state = state
                # Enrollment durably seeds account discovery. Restart reads jobs directly;
                # avoid a per-account database scan every heartbeat.
                self.account_locks = {k: v for k, v in self.account_locks.items()
                    if v.locked() or time.monotonic() - self.last_request.get(k, 0) < 3600}
                self.last_request = {k: v for k, v in self.last_request.items() if k in self.account_locks}
            except Exception:
                self.admission_blocked = True
                self.leader = False
                previous_state = None
                LOG.warning('worker_service code=database_unavailable')
            if isinstance(self.store, Store):
                self.store.report_traffic()
            try:
                await asyncio.wait_for(self.stop.wait(), 60)
            except asyncio.TimeoutError:
                pass

    async def cleanup_once(self):
        if not self.leader:
            return
        try:
            result = await asyncio.wait_for(self.store.rpc('cleanup_batch', p_limit=500), 20)
            LOG.info('worker_cleanup chunks=%s checkpoints=%s', result['chunks'], result['checkpoints'])
            if os.getenv('FUTMONDO_CLAUSE_SCHEDULING_ENABLED', 'false').lower() == 'true':
                await asyncio.wait_for(self.store.request('POST', 'rpc/clause_cleanup', json={}), 20)
        except Exception:
            # Never revoke healthy leadership because housekeeping failed.
            # No acknowledgement means retry next minute, including after restart.
            LOG.warning('worker_cleanup code=cleanup_failed')

    async def cleanup_loop(self):
        while not self.stop.is_set():
            await self.cleanup_once()
            try:
                await asyncio.wait_for(self.stop.wait(), 60)
            except asyncio.TimeoutError:
                pass

    async def run(self):
        LOG.info('worker_config base_interval_minutes=%d interval_source=%s lanes=%d',
                 self.base_interval // 60,
                 'environment' if os.getenv('FUTMONDO_WORKER_BASE_INTERVAL_MINUTES', '').strip() else 'default',
                 len(self.helpers))
        from worker.duels import SquadDuels
        tasks = [asyncio.create_task(SquadDuels(self, unpack_snapshot, plain).run()), asyncio.create_task(self.maintenance()), asyncio.create_task(self.cleanup_loop())] + [asyncio.create_task(self.lane(i)) for i in range(len(self.helpers))]
        if os.getenv('FUTMONDO_CLAUSE_SCHEDULING_ENABLED', 'false').lower() == 'true':
            from worker.clauses import ClauseScheduler
            scheduler = ClauseScheduler(self, Path(__file__).resolve().parent.parent)
            tasks.append(asyncio.create_task(scheduler.run()))
        if os.getenv('FUTMONDO_LINEUP_SCHEDULING_ENABLED', 'false').lower() == 'true':
            from worker.lineups import LineupScheduler
            lineup_scheduler = LineupScheduler(self, Path(__file__).resolve().parent.parent)
            tasks.append(asyncio.create_task(lineup_scheduler.run()))
        try:
            await self.stop.wait()
        finally:
            for task in tasks:
                task.cancel()
            await asyncio.gather(*tasks, return_exceptions=True)
            await asyncio.gather(*(h.close() for h in self.helpers))
            with contextlib.suppress(Exception):
                await self.store.rpc('release', p_owner=self.identity)


async def main():
    logging.basicConfig(level=logging.INFO, format='%(levelname)s %(message)s')
    logging.getLogger('httpx').setLevel(logging.WARNING)
    logging.getLogger('httpcore').setLevel(logging.WARNING)
    url, db_key, key = (os.getenv(x, '') for x in ('supabase_project_url', 'supabase_secret_key', 'FUTMONDO_WORKER_KEY'))
    enabled = os.getenv('FUTMONDO_WORKER_ENABLED', 'true').lower() == 'true'
    if not enabled or not url or not db_key or not re.fullmatch('[a-fA-F0-9]{64}', key):
        LOG.warning('worker_service code=%s', 'disabled' if not enabled else 'configuration_missing')
        # Remain supervised without a restart storm; deployment configuration changes require restart.
        await asyncio.Event().wait()
    ssl_context = ssl.create_default_context(cafile=os.getenv('SSL_CERT_FILE') or None)
    async with httpx.AsyncClient(timeout=httpx.Timeout(15, connect=5), verify=ssl_context,
                                  limits=httpx.Limits(max_connections=8, max_keepalive_connections=4)) as client:
        worker = Worker(Store(client, url, db_key), client, key, Path(__file__).resolve().parent.parent)
        loop = asyncio.get_running_loop()
        for sig in (signal.SIGTERM, signal.SIGINT):
            loop.add_signal_handler(sig, worker.stop.set)
        await worker.run()


if __name__ == '__main__':
    # The supervised -m entry point and purchase module share exception/helper types.
    sys.modules.setdefault('worker.main', sys.modules[__name__])
    asyncio.run(main())
