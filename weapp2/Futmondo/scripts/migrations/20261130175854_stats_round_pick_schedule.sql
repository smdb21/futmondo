BEGIN;
-- Use the league's first published Pick round while Stats Round is preparing its own player pool.
CREATE FUNCTION public.stat_preferred_pick(p_league text,p_season text,p_competition text,p_scoring text)
RETURNS jsonb LANGUAGE sql STABLE STRICT SET search_path=public,pg_temp AS $$
 SELECT jsonb_build_object('id',p.round_id,'number',p.number,'kickoff',p.deadline)
 FROM pick_rounds p
 WHERE (p.league,p.season,p.competition,p.scoring)=(p_league,p_season,p_competition,p_scoring)
   AND p.required IS NOT NULL AND p.deadline>now()
   AND NOT EXISTS (SELECT FROM stat_rounds s WHERE
     (s.league,s.season,s.round_id)=(p.league,p.season,p.round_id))
 ORDER BY p.deadline,p.number,p.round_id LIMIT 1
$$;
REVOKE ALL ON FUNCTION public.stat_preferred_pick(text,text,text,text) FROM PUBLIC,anon,authenticated;
GRANT EXECUTE ON FUNCTION public.stat_preferred_pick(text,text,text,text) TO service_role;

CREATE OR REPLACE FUNCTION public.stat_sync(p_league text,p_season text,p_competition text,p_scoring text,p_action text,p_data jsonb)
RETURNS jsonb LANGUAGE plpgsql SET search_path=public,pg_temp AS $$
DECLARE cfg stat_leagues; r stat_rounds; item jsonb; fixture_ids text[]; cycle integer; next_id text; preferred jsonb;
BEGIN
 SELECT * INTO cfg FROM stat_leagues WHERE league=p_league;
 IF NOT FOUND THEN RETURN '{}'; END IF;
 IF p_action='open' THEN
   SELECT * INTO cfg FROM stat_leagues WHERE league=p_league FOR UPDATE;
   preferred := stat_preferred_pick(p_league,p_season,p_competition,p_scoring);
   IF cfg.enabled AND (preferred IS NULL OR preferred->>'id'=p_data->>'round') AND (p_data->>'kickoff')::timestamptz>clock_timestamp()
     AND (p_data->>'valid_until')::timestamptz>clock_timestamp()
     AND NOT EXISTS(SELECT FROM stat_rounds WHERE league=p_league AND season=p_season AND kickoff>clock_timestamp())
     AND (SELECT count(*) FROM jsonb_object_keys(p_data->'pool'))>=cfg.required THEN
     SELECT count(*)%4 INTO cycle FROM stat_rounds WHERE league=p_league AND season=p_season;
     INSERT INTO stat_rounds SELECT p_league,p_season,p_data->>'round',p_competition,p_scoring,
       (p_data->>'number')::integer,cycle,cfg.required,(p_data->>'kickoff')::timestamptz,p_data->'pool',
       ARRAY(SELECT jsonb_array_elements_text(p_data->'fixtures')),(p_data->>'catalog_at')::timestamptz,(p_data->>'calendar_at')::timestamptz
       ON CONFLICT DO NOTHING;
   END IF;
 ELSIF p_action='record' THEN
 -- Reconcile source fixture changes even after initial publication. Never reopen a closed entry.
 FOR item IN SELECT value FROM jsonb_array_elements(p_data->'calendar') LOOP
   fixture_ids:=ARRAY(SELECT jsonb_array_elements_text(item->'fixtures'));
   UPDATE stat_rounds s SET fixtures=fixture_ids,calendar_at=(p_data->>'calendar_at')::timestamptz,
     kickoff=CASE WHEN s.kickoff>clock_timestamp() THEN (item->>'kickoff')::timestamptz ELSE least(s.kickoff,(item->>'kickoff')::timestamptz) END
   WHERE (s.league,s.season,s.round_id,s.competition,s.scoring)=(p_league,p_season,item->>'round',p_competition,p_scoring)
   AND s.calendar_at<=(p_data->>'calendar_at')::timestamptz AND cardinality(fixture_ids)>0
   AND (s.fixtures<>fixture_ids OR (s.kickoff<>(item->>'kickoff')::timestamptz AND (s.kickoff>clock_timestamp() OR s.kickoff>(item->>'kickoff')::timestamptz)));
 END LOOP;
   FOR item IN SELECT value FROM jsonb_array_elements(p_data->'matches') LOOP
     SELECT * INTO r FROM stat_rounds WHERE (league,season,round_id,competition,scoring)=
       (p_league,p_season,item->>'round',p_competition,p_scoring);
     IF FOUND AND item->>'id'=ANY(r.fixtures) THEN
       INSERT INTO stat_matches VALUES(p_league,p_season,r.round_id,item->>'id',(item->>'observed_at')::timestamptz,
         (item->>'source_at')::timestamptz,(item->>'kickoff')::timestamptz,(item->>'complete')::boolean,(item->>'final')::boolean,item->'players')
       ON CONFLICT(league,season,round_id,match_id) DO UPDATE SET observed_at=excluded.observed_at,
         source_at=excluded.source_at,kickoff=excluded.kickoff,complete=excluded.complete,final=excluded.final,players=excluded.players
       WHERE excluded.observed_at>stat_matches.observed_at AND (excluded.complete OR NOT stat_matches.complete) AND (excluded.final OR NOT stat_matches.final);
     END IF;
   END LOOP;
 ELSIF p_action<>'work' THEN RETURN '{"error":"invalid"}'; END IF;
 IF p_action<>'work' THEN RETURN '{"ok":true}'; END IF;
 SELECT round_id INTO next_id FROM stat_rounds WHERE league=p_league AND season=p_season AND kickoff>clock_timestamp() LIMIT 1;
 RETURN jsonb_build_object('open',cfg.enabled AND next_id IS NULL,
 'preferred',CASE WHEN cfg.enabled AND next_id IS NULL THEN stat_preferred_pick(p_league,p_season,p_competition,p_scoring) END,
 'rounds',CASE WHEN next_id IS NOT NULL AND p_data->>'feed' IN ('get_real_clubs','get_championship_players')
   THEN NULL ELSE (
 SELECT jsonb_object_agg(round_id,jsonb_build_object('kickoff',kickoff,'fixtures',fixtures))
 FROM stat_rounds WHERE (league,season,competition,scoring)=(p_league,p_season,p_competition,p_scoring)) END,
 'matches',CASE WHEN p_data ? 'feed' THEN NULL ELSE (
 SELECT jsonb_object_agg(f.id,jsonb_build_object('at',m.observed_at,'category',s.category,'recover',m.match_id IS NULL OR NOT m.complete OR (m.observed_at<m.kickoff+interval '48 hours' AND m.observed_at<=now()-interval '6 hours')))
 FROM stat_rounds s CROSS JOIN LATERAL unnest(s.fixtures) f(id)
 LEFT JOIN stat_matches m ON (m.league,m.season,m.round_id,m.match_id)=(s.league,s.season,s.round_id,f.id)
 WHERE (s.league,s.season,s.competition,s.scoring)=(p_league,p_season,p_competition,p_scoring) AND s.kickoff<=clock_timestamp()
 AND (m.match_id IS NULL OR NOT m.complete OR (m.observed_at<m.kickoff+interval '48 hours' AND m.observed_at<=now()-interval '6 hours') OR p_data->'visible' ? f.id)
 AND EXISTS(SELECT FROM stat_picks p WHERE (p.league,p.season,p.round_id)=(s.league,s.season,s.round_id))) END);
END $$;

CREATE OR REPLACE FUNCTION public.stat_read(p_actor text,p_league text,p_season text,p_round text DEFAULT NULL,p_view text DEFAULT 'menu')
RETURNS jsonb LANGUAGE plpgsql STABLE SET search_path=public,pg_temp AS $$
DECLARE cfg stat_leagues; r stat_rounds; upcoming jsonb; mine text[]; reveal boolean; entries jsonb; standings jsonb; rounds jsonb;
BEGIN
 IF NOT stat_member(p_actor,p_league,p_season) THEN RETURN '{"error":"permission"}'; END IF;
 SELECT * INTO cfg FROM stat_leagues WHERE league=p_league;
 SELECT jsonb_build_object('id',s.round_id,'number',s.number,'category',s.category,'kickoff',s.kickoff,'required',s.required,
 'saved',(SELECT count(*) FROM stat_picks p WHERE (p.league,p.season,p.round_id,p.account)=(p_league,p_season,s.round_id,p_actor)))
 INTO upcoming FROM stat_rounds s WHERE league=p_league AND season=p_season AND kickoff>now() ORDER BY kickoff LIMIT 1;
 IF p_view IN ('entry','results') THEN
   SELECT * INTO r FROM stat_rounds WHERE league=p_league AND season=p_season AND
    (p_round IS NULL OR round_id=p_round) ORDER BY (kickoff>now()) DESC,abs(extract(epoch FROM kickoff-now())) LIMIT 1;
   SELECT array_agg(player ORDER BY saved_at,player) INTO mine FROM stat_picks WHERE
    (league,season,round_id,account)=(p_league,p_season,r.round_id,p_actor);
   reveal:=r.kickoff<=now() OR coalesce(cardinality(mine),0)=r.required;
   SELECT jsonb_agg(jsonb_build_object('id',round_id,'number',number) ORDER BY kickoff DESC) INTO rounds
    FROM stat_rounds WHERE league=p_league AND season=p_season;
 END IF;
 IF (p_view='results' AND reveal) OR p_view='standings' THEN
   WITH selected AS MATERIALIZED (SELECT s.league,s.season,s.round_id,s.fixtures,s.category FROM stat_rounds s WHERE s.league=p_league AND s.season=p_season
    AND CASE WHEN p_view='results' THEN s.round_id=r.round_id ELSE s.kickoff<=now() END),
   picked AS MATERIALIZED (SELECT p.* FROM selected s JOIN stat_picks p USING(league,season,round_id)),
   scores AS MATERIALIZED (SELECT s.round_id,k.player,
    CASE WHEN count(v.n)=cardinality(s.fixtures) THEN sum(v.n) END AS points
    FROM selected s JOIN (SELECT DISTINCT round_id,player FROM picked) k USING(round_id)
    CROSS JOIN LATERAL unnest(s.fixtures) f(id)
    LEFT JOIN stat_matches m ON (m.league,m.season,m.round_id,m.match_id)=(s.league,s.season,s.round_id,f.id)
    CROSS JOIN LATERAL (SELECT CASE WHEN m.final THEN CASE WHEN NOT m.players ? k.player THEN 0
     ELSE (m.players->k.player->>s.category)::integer END END AS n) v GROUP BY s.round_id,k.player,s.fixtures),
   totals AS MATERIALIZED (SELECT p.account,p.round_id,CASE WHEN count(points)=count(*) THEN sum(points) END points,
     CASE WHEN p_view='results' THEN jsonb_object_agg(p.player,sc.points) END players
     FROM picked p JOIN scores sc USING(round_id,player) GROUP BY p.account,p.round_id),
   ranks AS (SELECT m.label,CASE WHEN count(t.round_id)=0 THEN 0 ELSE sum(t.points) END points,
     count(t.round_id)>count(t.points) pending FROM pick_members m LEFT JOIN totals t ON m.account=t.account
     WHERE m.league=p_league GROUP BY m.account,m.label),
   ranked AS (SELECT *,CASE WHEN points IS NOT NULL THEN rank() OVER(ORDER BY points DESC NULLS LAST) END rank FROM ranks)
   SELECT CASE WHEN p_view='results' THEN (SELECT jsonb_agg(jsonb_build_object('label',m.label,'players',t.players,'points',t.points)
     ORDER BY t.points DESC NULLS LAST,m.label) FROM totals t JOIN pick_members m ON (m.league,m.account)=(p_league,t.account)) END,
    CASE WHEN p_view='standings' THEN (SELECT jsonb_agg(to_jsonb(x) ORDER BY rank,label) FROM ranked x) END INTO entries,standings;
 END IF;
 RETURN jsonb_build_object('enabled',coalesce(cfg.enabled,false),'required',coalesce(cfg.required,4),
 'preferred',CASE WHEN upcoming IS NULL THEN (
   SELECT stat_preferred_pick(p_league,p_season,a.verified_leagues->p_league->>'competition_id',
     a.verified_leagues->p_league->>'scoring_version') FROM worker_accounts a WHERE a.account_id=p_actor) END,
 'next_category',(SELECT count(*)%4 FROM stat_rounds WHERE league=p_league AND season=p_season),
 'admin',(SELECT admin FROM pick_members WHERE (league,account)=(p_league,p_actor)),'upcoming',upcoming,
 'rounds',rounds,'round',CASE WHEN r.round_id IS NOT NULL THEN jsonb_build_object('id',r.round_id,'number',r.number,
 'category',r.category,'required',r.required,'kickoff',r.kickoff,'closed',r.kickoff<=now(),'mine',mine,'reveal',reveal,
 'pool',CASE WHEN p_view='entry' THEN r.pool END,'names',CASE WHEN p_view='results' AND reveal THEN
 (SELECT jsonb_object_agg(player,r.pool->player->>'name') FROM (SELECT DISTINCT player FROM stat_picks WHERE
 (league,season,round_id)=(p_league,p_season,r.round_id)) ids) END) END,'entries',entries,'standings',standings);
END $$;
COMMIT;
