BEGIN;
ALTER TABLE public.player_round_history_checks ADD COLUMN reported_rounds jsonb;
CREATE TABLE public.duel_leagues (
 league text PRIMARY KEY REFERENCES public.pick_leagues, enabled boolean NOT NULL,
 changed_at timestamptz NOT NULL DEFAULT clock_timestamp()
);
CREATE TABLE public.duel_rounds (
 league text REFERENCES public.duel_leagues, season text, round_id text, number integer NOT NULL,
 competition text NOT NULL, scoring text NOT NULL, kickoff timestamptz NOT NULL,
 published_at timestamptz NOT NULL DEFAULT clock_timestamp(), finished boolean NOT NULL DEFAULT false,
 calendar_at timestamptz NOT NULL, closed_at timestamptz, recovery_at timestamptz, audit_requested_at timestamptz, teams jsonb NOT NULL, pairs jsonb NOT NULL, double_team text,
 PRIMARY KEY (league,season,round_id)
);
CREATE TABLE public.duel_squads (
 league text, season text, round_id text, team text, anchor_at timestamptz NOT NULL,
 anchor jsonb NOT NULL, squad jsonb, history_at timestamptz,
 PRIMARY KEY (league,season,round_id,team),
 FOREIGN KEY (league,season,round_id) REFERENCES public.duel_rounds
);
ALTER TABLE public.duel_leagues ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.duel_rounds ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.duel_squads ENABLE ROW LEVEL SECURITY;
REVOKE ALL ON public.duel_leagues,public.duel_rounds,public.duel_squads FROM PUBLIC,anon,authenticated;
GRANT SELECT,INSERT,UPDATE ON public.duel_leagues,public.duel_rounds,public.duel_squads TO service_role;
ALTER TABLE public.user_page_preferences DROP CONSTRAINT user_page_preferences_page_check;
ALTER TABLE public.user_page_preferences ADD CHECK (page IN ('notifications','today','yourteam','lineup','players_in_championship','rivals','plots','classification','round_mvps','picks','duels','league_transfers','admin'));

CREATE FUNCTION public.duel_enable(p_actor text,p_league text,p_enabled boolean,p_verified jsonb DEFAULT NULL) RETURNS jsonb
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE candidate jsonb; membership jsonb;
BEGIN
 SELECT a.verified_leagues->p_league INTO membership FROM pick_members m JOIN worker_accounts a ON a.account_id=m.account
 WHERE m.league=p_league AND m.account=p_actor AND m.admin AND a.verified_leagues ? p_league FOR SHARE OF m,a;
 IF NOT FOUND THEN RETURN '{"error":"permission"}'; END IF;
 INSERT INTO duel_leagues(league,enabled) VALUES(p_league,p_enabled) ON CONFLICT(league)
 DO UPDATE SET enabled=excluded.enabled,changed_at=clock_timestamp() WHERE duel_leagues.enabled<>excluded.enabled;
 IF p_enabled AND (p_verified->>'valid_until')::timestamptz>=clock_timestamp()
   AND NOT EXISTS(SELECT FROM unnest(ARRAY['competition_id','season','scoring_version']) k
   WHERE coalesce(p_verified->>k,'unknown') IN ('','unknown') OR
   coalesce(membership->>k,'unknown') NOT IN ('','unknown',p_verified->>k)) THEN
   FOR candidate IN SELECT value FROM jsonb_array_elements(p_verified->'rounds') LOOP
     PERFORM duel_publish(p_league,p_verified->>'season',p_verified->>'competition_id',p_verified->>'scoring_version',
       candidate->>'id',(candidate->>'number')::integer,(candidate->>'kickoff')::timestamptz,
       (p_verified->>'observed_at')::timestamptz,p_verified->'teams');
   END LOOP;
 END IF;
 RETURN '{"ok":true}';
END $$;

-- Serialize each draw with enable/disable and the season's double-duty history.
CREATE FUNCTION public.duel_publish(p_league text,p_season text,p_competition text,p_scoring text,
 p_round text,p_number integer,p_kickoff timestamptz,p_calendar_at timestamptz,p_teams jsonb)
RETURNS void LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE ids text[]; twice text; pairs jsonb:='[]'; n integer; i integer; instant timestamptz;
BEGIN
 PERFORM 1 FROM duel_leagues WHERE league=p_league AND enabled FOR UPDATE;
 instant:=clock_timestamp();
 IF NOT FOUND OR p_kickoff<=instant OR p_kickoff>instant+interval '24 hours'
   OR EXISTS(SELECT FROM duel_rounds WHERE (league,season,round_id)=(p_league,p_season,p_round)) THEN RETURN; END IF;
 SELECT array_agg(team ORDER BY random()) INTO ids FROM jsonb_object_keys(p_teams) team;
 n:=coalesce(cardinality(ids),0);
 IF n>=3 AND n%2=1 THEN
   SELECT t INTO twice FROM unnest(ids) t LEFT JOIN duel_rounds r
     ON r.league=p_league AND r.season=p_season AND r.double_team=t GROUP BY t ORDER BY count(r.round_id),random() LIMIT 1;
   ids:=array_remove(ids,twice);
   pairs:=jsonb_build_array(jsonb_build_array(twice,ids[1]),jsonb_build_array(twice,ids[2]));
   ids:=ids[3:cardinality(ids)];
 END IF;
 IF n>=2 THEN
   FOR i IN 1..cardinality(ids) BY 2 LOOP pairs:=pairs||jsonb_build_array(jsonb_build_array(ids[i],ids[i+1])); END LOOP;
 END IF;
 -- An empty schedule records the verified fewer-than-two decision for this round.
 INSERT INTO duel_rounds(league,season,round_id,number,competition,scoring,kickoff,calendar_at,teams,pairs,double_team)
 VALUES(p_league,p_season,p_round,p_number,p_competition,p_scoring,p_kickoff,p_calendar_at,p_teams,pairs,twice);
END $$;

CREATE INDEX duel_complete_history ON public.player_round_history_checks
 (championship_id,season,competition_id,scoring_version,player_id,checked_at DESC) WHERE reported_rounds IS NOT NULL;
CREATE INDEX duel_worker_inputs ON public.worker_snapshots
 ((context->>'championship_id'),(context->>'season'),handler,(context->>'user_team_id'),observed_at DESC)
 WHERE handler IN ('get_finished_rounds','get_teams','get_players_from_team','get_championship_pressroom')
 AND (status IN ('ok','empty') OR (handler='get_players_from_team' AND status='partial'));

-- One metadata query per worker heartbeat. No player history, chunks or secrets here.
CREATE FUNCTION public.duel_work() RETURNS SETOF jsonb LANGUAGE sql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
 WITH eligible AS MATERIALIZED (
 SELECT DISTINCT ON (d.league,s.context->>'season',s.context->>'competition_id',s.context->>'scoring_version',s.handler,s.context->>'user_team_id')
 d.league,s.context->>'season' season,s.context->>'competition_id' competition,s.context->>'scoring_version' scoring,
 s.handler,s.context->>'user_team_id' team,s.account_id,s.resource_key,s.version,s.observed_at,s.valid_until,s.parts,s.json_bytes,s.sha256,s.completeness,s.status
 FROM duel_leagues d JOIN worker_snapshots s ON s.context->>'championship_id'=d.league
 JOIN worker_accounts a ON a.account_id=s.account_id AND a.enabled AND a.auth_status='active'
 AND a.verified_leagues ? d.league AND NOT a.excluded_leagues ? d.league
 WHERE (d.enabled OR EXISTS (SELECT FROM duel_rounds r WHERE r.league=d.league AND r.pairs<>'[]' AND (NOT r.finished OR
 EXISTS(SELECT FROM jsonb_object_keys(r.teams) t WHERE NOT EXISTS(SELECT FROM duel_squads q WHERE
 (q.league,q.season,q.round_id,q.team)=(r.league,r.season,r.round_id,t) AND q.squad IS NOT NULL)))))
 AND s.handler IN ('get_finished_rounds','get_teams','get_players_from_team','get_championship_pressroom')
 AND coalesce(s.descriptor->'args'->>'facts_only','false')='false'
 AND (s.handler<>'get_players_from_team' OR EXISTS(SELECT FROM duel_rounds r WHERE
   (r.league,r.season)=(d.league,s.context->>'season') AND r.pairs<>'[]' AND r.teams ? (s.context->>'user_team_id')
   AND NOT EXISTS(SELECT FROM duel_squads q WHERE (q.league,q.season,q.round_id,q.team)=
   (r.league,r.season,r.round_id,s.context->>'user_team_id') AND (q.squad IS NOT NULL OR r.kickoff>now()))))
 AND ((s.status IN ('ok','empty') AND s.completeness<>'partial') OR (s.handler='get_players_from_team' AND s.status='partial'))
 AND NOT EXISTS (SELECT FROM blocked_leagues b WHERE b.championship_id=d.league)
 AND NOT EXISTS (SELECT FROM unnest(ARRAY['competition_id','season','scoring_version']) k WHERE
 coalesce(s.context->>k,'unknown') IN ('','unknown') OR coalesce(a.verified_leagues->d.league->>k,'unknown') NOT IN ('','unknown',s.context->>k))
 ORDER BY d.league,s.context->>'season',s.context->>'competition_id',s.context->>'scoring_version',s.handler,s.context->>'user_team_id',s.observed_at DESC
 ), scopes AS (SELECT league,season,competition,scoring,jsonb_agg(to_jsonb(e)-ARRAY['league','season','competition','scoring']) sources
 FROM eligible e GROUP BY league,season,competition,scoring)
 SELECT to_jsonb(s)||jsonb_build_object('enabled',d.enabled,'rounds',coalesce((
 SELECT jsonb_object_agg(r.round_id,jsonb_build_object('kickoff',r.kickoff,'finished',r.finished,'calendar_at',r.calendar_at,
 'recovery_at',r.recovery_at,'pending',(SELECT jsonb_object_agg(t,jsonb_build_object('at',q.anchor_at,'players',q.anchor)) FROM jsonb_object_keys(r.teams) t
 LEFT JOIN duel_squads q ON (q.league,q.season,q.round_id,q.team)=(r.league,r.season,r.round_id,t)
 WHERE q.squad IS NULL AND (q.anchor_at IS NULL OR now()>=r.kickoff) AND r.pairs<>'[]'))) FROM duel_rounds r WHERE
 (r.league,r.season,r.competition,r.scoring)=(s.league,s.season,s.competition,s.scoring)), '{}'))
 FROM scopes s JOIN duel_leagues d USING(league)
$$;

CREATE FUNCTION public.duel_record(p_league text,p_season text,p_round text,p_kickoff timestamptz,
 p_calendar_at timestamptz,p_finished boolean,p_squads jsonb) RETURNS void
LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE r duel_rounds; item record;
BEGIN
 SELECT * INTO STRICT r FROM duel_rounds WHERE (league,season,round_id)=(p_league,p_season,p_round) FOR UPDATE;
 IF p_calendar_at>=r.calendar_at THEN
   IF p_kickoff<>r.kickoff THEN
     UPDATE duel_squads SET squad=NULL,history_at=NULL WHERE (league,season,round_id)=(p_league,p_season,p_round);
   END IF;
   UPDATE duel_rounds SET kickoff=p_kickoff,finished=p_finished,calendar_at=p_calendar_at,
    closed_at=CASE WHEN p_finished THEN coalesce(r.closed_at,p_calendar_at) END
    WHERE (league,season,round_id)=(p_league,p_season,p_round)
    AND (kickoff,finished,calendar_at) IS DISTINCT FROM (p_kickoff,p_finished,p_calendar_at);
 ELSIF p_kickoff<>r.kickoff THEN RETURN;
 END IF;
 FOR item IN SELECT * FROM jsonb_each(p_squads) LOOP
   IF NOT r.teams ? item.key THEN RAISE EXCEPTION 'Invalid squad participant'; END IF;
   INSERT INTO duel_squads(league,season,round_id,team,anchor_at,anchor,squad,history_at)
   VALUES(p_league,p_season,p_round,item.key,(item.value->>'at')::timestamptz,item.value->'players',
    nullif(item.value->'squad','null'),(item.value->>'history_at')::timestamptz)
   ON CONFLICT(league,season,round_id,team) DO UPDATE SET anchor_at=excluded.anchor_at,anchor=excluded.anchor,
   squad=excluded.squad,history_at=excluded.history_at WHERE duel_squads.squad IS NULL AND
   (excluded.squad IS NOT NULL OR abs(extract(epoch FROM excluded.anchor_at-p_kickoff))<abs(extract(epoch FROM duel_squads.anchor_at-p_kickoff)));
 END LOOP;
END $$;

-- Bring forward existing factual jobs only for unresolved kickoff evidence.
CREATE FUNCTION public.duel_recover(p_league text,p_season text,p_round text,p_teams text[],p_audit boolean)
RETURNS void LANGUAGE plpgsql SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE r duel_rounds; observer text; audit boolean;
BEGIN
 SELECT * INTO r FROM duel_rounds WHERE (league,season,round_id)=(p_league,p_season,p_round)
 AND (recovery_at IS NULL OR recovery_at<now()-interval '5 minutes') FOR UPDATE;
 IF NOT FOUND OR NOT EXISTS(SELECT FROM unnest(p_teams) t WHERE r.teams ? t AND NOT EXISTS
  (SELECT FROM duel_squads q WHERE (q.league,q.season,q.round_id,q.team)=(p_league,p_season,p_round,t) AND q.squad IS NOT NULL))
 THEN RETURN; END IF;
 SELECT account_id INTO observer FROM worker_accounts a WHERE enabled AND auth_status='active'
 AND verified_leagues ? p_league AND NOT excluded_leagues ? p_league AND (rate_limited_until IS NULL OR rate_limited_until<=now())
 AND NOT EXISTS(SELECT FROM blocked_leagues WHERE championship_id=p_league)
 AND EXISTS(SELECT FROM worker_jobs j WHERE j.account_id=a.account_id AND j.generation=a.generation
  AND j.descriptor->'context' @> jsonb_build_object('championship_id',p_league,'season',p_season,'competition_id',r.competition,'scoring_version',r.scoring)
  AND j.descriptor->>'handler'='get_championship_pressroom') ORDER BY account_id LIMIT 1;
 IF observer IS NULL THEN RETURN; END IF;
 audit:=p_audit AND (r.audit_requested_at IS NULL OR r.audit_requested_at<now()-interval '1 hour');
 UPDATE worker_jobs j SET due_at=least(due_at,now()),
 last_audit_at=CASE WHEN audit AND descriptor->>'handler'='get_championship_pressroom' THEN NULL ELSE last_audit_at END
 FROM worker_accounts a WHERE j.account_id=observer AND a.account_id=j.account_id AND a.generation=j.generation AND j.owner IS NULL
 AND j.descriptor->'context' @> jsonb_build_object('championship_id',p_league,'season',p_season,'competition_id',r.competition,'scoring_version',r.scoring)
 AND ((j.descriptor->>'handler'='get_championship_pressroom' AND now()>=r.kickoff) OR
 (j.descriptor->>'handler'='get_players_from_team' AND j.descriptor->'context'->>'user_team_id'=ANY(p_teams)));
 UPDATE duel_rounds SET recovery_at=now(),audit_requested_at=CASE WHEN audit THEN now() ELSE audit_requested_at END
 WHERE (league,season,round_id)=(p_league,p_season,p_round);
END $$;

CREATE FUNCTION public.duel_read(p_actor text,p_league text,p_season text,p_round text DEFAULT NULL,p_standings boolean DEFAULT false)
RETURNS jsonb LANGUAGE plpgsql STABLE SECURITY INVOKER SET search_path=public,pg_temp AS $$
DECLARE result jsonb;
BEGIN
 IF NOT EXISTS (SELECT FROM worker_accounts WHERE account_id=p_actor AND verified_leagues ? p_league) THEN
   RETURN '{"error":"permission"}'; END IF;
 WITH rounds AS MATERIALIZED (SELECT * FROM duel_rounds WHERE league=p_league AND season=p_season AND pairs<>'[]'),
 selected AS MATERIALIZED (SELECT r.* FROM rounds r WHERE p_standings OR r.round_id=coalesce(p_round,
   (SELECT round_id FROM rounds ORDER BY kickoff DESC LIMIT 1))),
 squads AS MATERIALIZED (SELECT s.round_id,s.team,s.squad FROM duel_squads s JOIN selected USING(league,season,round_id)
   WHERE s.squad IS NOT NULL),
 wanted AS MATERIALIZED (SELECT DISTINCT s.round_id,r.number,r.competition,r.scoring,r.closed_at,k.id FROM squads s
   JOIN selected r USING(round_id) CROSS JOIN LATERAL jsonb_object_keys(s.squad) k(id) WHERE r.finished),
 scores AS (SELECT w.round_id,w.id,
   CASE WHEN absent.confirmed THEN NULL ELSE v.points END points,
   CASE WHEN absent.confirmed THEN 'unscored'
     WHEN v.score_status IS DISTINCT FROM 'final' AND v.observed_at<w.closed_at THEN 'provisional'
     ELSE v.score_status END score_status FROM wanted w LEFT JOIN LATERAL (
   SELECT x.points,x.score_status,x.observed_at FROM player_round_points_latest x
   WHERE (x.championship_id,x.season,x.competition_id,x.scoring_version,x.round,x.player_id)=
    (p_league,p_season,w.competition,w.scoring,w.number,w.id)
   AND (x.round_id=w.round_id OR (nullif(x.round_id,'') IS NULL AND NOT EXISTS
    (SELECT FROM match_history_entities other WHERE (other.championship_id,other.season,other.competition_id,other.scoring_version,other.round,other.player_id)=
      (p_league,p_season,w.competition,w.scoring,w.number,w.id) AND other.source_round_key LIKE 'id:%' AND other.source_round_key<>'id:'||w.round_id)))
   ORDER BY x.observed_at DESC,(x.round_id=w.round_id) DESC NULLS LAST,x.source_round_key LIMIT 1) v ON true
   LEFT JOIN LATERAL (SELECT NOT (c.reported_rounds ?| ARRAY['id:'||w.round_id,'number:'||w.number]) confirmed
     FROM player_round_history_checks c WHERE (c.championship_id,c.season,c.competition_id,c.scoring_version,c.player_id)=
     (p_league,p_season,w.competition,w.scoring,w.id) AND c.reported_rounds IS NOT NULL
     AND c.checked_at>=w.closed_at AND (v.observed_at IS NULL OR c.checked_at>=v.observed_at)
     ORDER BY c.checked_at DESC LIMIT 1) absent ON true),
 ranked AS MATERIALIZED (
   SELECT s.round_id,s.team,v.points,v.score_status,
    row_number() OVER(PARTITION BY s.round_id,s.team ORDER BY v.points DESC NULLS LAST,k.id) slot
   FROM squads s CROSS JOIN LATERAL jsonb_object_keys(s.squad) k(id)
   LEFT JOIN scores v ON (v.round_id,v.id)=(s.round_id,k.id) WHERE p_standings),
 ready AS (SELECT s.round_id,s.team FROM squads s JOIN selected r USING(round_id) WHERE p_standings AND r.finished
   AND NOT EXISTS (SELECT FROM ranked x WHERE (x.round_id,x.team)=(s.round_id,s.team) AND
   (x.score_status='provisional' OR (x.points IS NULL AND x.score_status IS DISTINCT FROM 'unscored')))),
 opponents AS (SELECT r.round_id,p.v->>i team,p.v->>(1-i) rival,r.teams->>(p.v->>i) label,r.number
   FROM selected r CROSS JOIN LATERAL jsonb_array_elements(r.pairs) p(v) CROSS JOIN generate_series(0,1) i WHERE p_standings),
 paired_scores AS (SELECT p.round_id,p.team,p.rival,
   sum(CASE WHEN l.points>r.points THEN 1 WHEN l.points=r.points THEN 0.5 ELSE 0 END) total
   FROM opponents p JOIN ranked l ON (l.round_id,l.team)=(p.round_id,p.team)
   JOIN ranked r ON (r.round_id,r.team,r.slot)=(p.round_id,p.rival,l.slot)
   WHERE l.points IS NOT NULL AND r.points IS NOT NULL GROUP BY p.round_id,p.team,p.rival),
 subtotals AS (SELECT p.*,CASE WHEN a.team IS NOT NULL AND b.team IS NOT NULL THEN coalesce(d.total,0) END total
   FROM opponents p LEFT JOIN ready a ON (a.round_id,a.team)=(p.round_id,p.team)
   LEFT JOIN ready b ON (b.round_id,b.team)=(p.round_id,p.rival)
   LEFT JOIN paired_scores d ON (d.round_id,d.team,d.rival)=(p.round_id,p.team,p.rival)),
 daily AS (SELECT round_id,number,team,label,CASE WHEN count(total)=count(*) THEN avg(total) END points
   FROM subtotals GROUP BY round_id,number,team,label),
 season_totals AS (SELECT team,(array_agg(label ORDER BY number DESC))[1] name,count(points) played,sum(points) points
   FROM daily GROUP BY team),
 standings AS (SELECT *,CASE WHEN points IS NOT NULL THEN rank() OVER(ORDER BY points DESC NULLS LAST) END rank FROM season_totals)
 SELECT jsonb_build_object('admin',EXISTS(SELECT FROM pick_members WHERE league=p_league AND account=p_actor AND admin),
 'enabled',coalesce((SELECT enabled FROM duel_leagues WHERE league=p_league),false),
 'rounds',(SELECT jsonb_agg(jsonb_build_object('id',round_id,'number',number) ORDER BY kickoff DESC) FROM rounds WHERE p_round IS DISTINCT FROM ''),
 'standings',(SELECT jsonb_agg(to_jsonb(t) ORDER BY t.rank,t.name) FROM standings t),
 'details',(SELECT jsonb_agg(jsonb_build_object('id',r.round_id,'number',r.number,'kickoff',r.kickoff,
 'teams',r.teams,'pairs',r.pairs,'finished',r.finished,'double',r.double_team,
 'squads',(SELECT jsonb_object_agg(s.team,s.squad) FROM squads s WHERE s.round_id=r.round_id),
 'scores',(SELECT jsonb_object_agg(x.id,jsonb_build_object('points',x.points,'status',x.score_status))
 FROM scores x WHERE x.round_id=r.round_id)) ORDER BY r.kickoff DESC) FROM selected r WHERE NOT p_standings)) INTO result;
 RETURN result;
END $$;
REVOKE ALL ON FUNCTION public.duel_enable(text,text,boolean,jsonb),public.duel_recover(text,text,text,text[],boolean),public.duel_work(),
 public.duel_publish(text,text,text,text,text,integer,timestamptz,timestamptz,jsonb),
 public.duel_record(text,text,text,timestamptz,timestamptz,boolean,jsonb),
 public.duel_read(text,text,text,text,boolean) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.duel_enable(text,text,boolean,jsonb),public.duel_recover(text,text,text,text[],boolean),public.duel_work(),
 public.duel_publish(text,text,text,text,text,integer,timestamptz,timestamptz,jsonb),
 public.duel_record(text,text,text,timestamptz,timestamptz,boolean,jsonb),
 public.duel_read(text,text,text,text,boolean) TO service_role;
NOTIFY pgrst,'reload schema';
COMMIT;
