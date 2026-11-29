#!/usr/bin/env Rscript
options(futmondo.offline=TRUE)
suppressPackageStartupMessages(source('global.R'))
rows<-data.frame(created=c('2026-11-01','2026-10-31','2026-10-30'),player_id=c('p1','p2','p3'),
 player_name=c('<script>bad</script>','Player 2','Player 3'),price=c(1234567.8,0,NA),
 buyer_team_id=c('r1','','System'),seller_team_id=c('', 'r2','r3'),
 buyer_team_name=c('Old name','Futmondo / Mercado','System'),seller_team_name=c('Futmondo / Mercado','Captured rival','Other rival'))
teams<-data.frame(id='r1',teamname='Rival <one>')
players<-data.frame(id='p1',team='Barcelona',logo='barcelona.png')
x<-today_transfer_rows(rows,teams,players)
stopifnot(identical(x$Buyer,c('Rival &lt;one&gt;','LigaRadar','LigaRadar')),
 identical(x$Seller,c('LigaRadar','Captured rival','Other rival')),
 identical(x$Price,c('1.234.568 €','0 €','')),
 grepl('&lt;script&gt;',x$Name[1],fixed=TRUE),!grepl('<script>',x$Name[1],fixed=TRUE),
 grepl('barcelona.png',x$Name[1],fixed=TRUE),!grepl('<img',x$Name[2],fixed=TRUE),
 nrow(today_transfer_rows(rows[rep(1,30),],teams,players))==30,
 nrow(today_transfer_rows(data.frame()))==1)
cat('PASS transfer party names/system sides, integer prices, escaped text, optional crests and full history\n')

rows$buyer_team_id<-c('r1','r1','r1');rows$seller_team_id<-c('r2','r2','r2')
rows$is_clause<-c(TRUE,FALSE,NA)
rows$player_team_slug<-c('real-sociedad','','');rows$player_team_name<-c('Real Sociedad','','')
x<-today_transfer_rows(rows,teams,players)
stopifnot(identical(x$Type,c('Clause buyout','Buy/sell between rivals','Transfer between teams')),
 grepl('real-sociedad.png',x$Name[1],fixed=TRUE),!grepl('barcelona.png',x$Name[1],fixed=TRUE))
cat('PASS evidence-based clause labels and historical club crest preference\n')

rows$created<-c('2026-11-01T13:25:59.123Z','2026-11-01T14:20:03+01:00','2026-10-30T05:01:00Z')
x<-today_transfer_rows(rows,teams,players)
stopifnot(identical(names(x),c('Date','Name','Price','Buyer','Seller','Type')),
 identical(x$Date,c('01/11/2026 14:25 CET','01/11/2026 14:20 CET','30/10/2026 06:01 CET')))
cat('PASS Date/Name headers and timezone-aware minute precision\n')
# Opening the independent page reads history once. Ledger updates reuse those rows.
reads<-0L
rows$id<-c("e1","e2","e3");rows$is_clause<-NA
get_championship_pressroom<-function(...){reads<<-reads+1L;rows}
bind_factual_reads<-function(...)invisible(NULL)
active <- shiny::reactiveVal(FALSE)
market_reads <- 0L
shiny::testServer(league_transfers_Server,args=list(is_module_active=active,login_token=shiny::reactive(c(userid='u',token='fixture')),championship_id=shiny::reactive('c'),user_team_id=shiny::reactive('a'),user_teams_RV=shiny::reactive(teams),market_state=shiny::reactive({market_reads<<-market_reads+1L;list(data=players)})),{
 session$flushReact()
 stopifnot(reads == 0L)
 active(TRUE)
 shared<-new.env();shared$identity<-'u|c|a';shared$transfers<-shiny::reactiveVal(data.frame())
 root<-session$rootScope();root$userData$rival_finance_shared<-shared
 session$flushReact();stopifnot(all(is.na(transfer_rows()$is_clause)))
 shared$transfers(data.frame(id='e1',is_clause=TRUE));session$flushReact()
 stopifnot(isTRUE(transfer_rows()$is_clause[1]),is.na(transfer_rows()$is_clause[2]),reads == 1L)
 stopifnot(nrow(transfer_display()) == 3L, market_reads == 1L)
})
cat('PASS standalone history reads only when open and reuses rows for newly published transfer classification without starting finance acquisition\n')
