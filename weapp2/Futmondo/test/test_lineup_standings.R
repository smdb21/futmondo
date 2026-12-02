source('test/fixtures/lineup_standings.R')
settle <- function(session)for(i in 1:20){later::run_now(0);session$flushReact()}
refs <- lineup_browse_rounds(fixture_rounds,list(r5=list(id='r5',number=5)))
stopifnot(identical(names(refs),paste0('r',5:1)),!'r6'%in%names(refs))
overlap <- fixture_rounds
overlap$round_number[c(4,5)] <- c(23,14)
stopifnot(lineup_browse_rounds(overlap,list(r5=list(id='r5',number=14)))[[1]]$number==14)
stopifnot(length(lineup_browse_rounds(transform(fixture_rounds,is_finished=FALSE,status='future')))==0)
pages <- fm_navigation_pages()
stopifnot(!'lineup'%in%pages$tab,sum(pages$tab=='classification')==1L,pages$label[pages$tab=='classification']=='Lineup & standings')
html <- htmltools::renderTags(lineup_standings_UI())$html
for(id in c('lineup-pitch','classification-classification_table','classification-round_range_slider'))
  stopifnot(length(gregexpr(paste0('id="',id,'"'),html,fixed=TRUE)[[1]])==1L)
cat('PASS chronology, future exclusion, pre-season, single navigation entry and single mounted outputs\n')
shiny::testServer(fixture_server,{
  session$setInputs(lineup_standings_view='my_team');settle(session)
  stopifnot(lineup$view()=='current',fixture_counts$editor==0,fixture_counts$standings==0)
  session$setInputs(`lineup-browse_round`='r2');settle(session)
  stopifnot(lineup$view()=='history',grepl('Own Player',output[['lineup-history_pitch']]$html),fixture_counts$editor==0)
  session$setInputs(`lineup-browse_round`='upcoming');settle(session)
  stopifnot(lineup$view()=='upcoming',fixture_counts$editor==1)
  session$setInputs(`lineup-clear`=1);settle(session)
  cleared <- lineup$draft()
  stopifnot(all(cleared$starters==''))
  session$setInputs(lineup_standings_view='rounds');settle(session)
  stopifnot(lineup$view()=='inactive')
  session$setInputs(lineup_standings_view='general',`classification-round_range_slider`=c(2,4));settle(session)
  stopifnot(isTRUE(classification$refresh_selection()$history))
  session$setInputs(lineup_standings_view='my_team');settle(session)
  stopifnot(lineup$view()=='upcoming',identical(cleared,lineup$draft()))
  session$setInputs(`lineup-browse_round`='r1');settle(session)
  stopifnot(lineup$view()=='history')
  session$setInputs(`lineup-save`=1);settle(session)
  stopifnot(fixture_counts$submits==0)
  session$setInputs(fixture_league='other-league');settle(session)
  stopifnot(lineup$view()!='upcoming')
})
cat('PASS tab activation, default current round, past pitch, draft retention, General range and historical save guard\n')

# A rejected database read with no calendar must not look like endless loading.
fixture_rounds <- fixture_rounds[0,,drop=FALSE]
fixture_history_failure(TRUE)
shiny::testServer(fixture_server,{
 session$setInputs(lineup_standings_view='my_team');settle(session)
 message <- output[['lineup-browse_rounds']]$html
 stopifnot(grepl('Connection unavailable',message),!grepl('Loading',message),fixture_counts$editor==0,fixture_counts$submits==0)
})
cat('PASS rejected history/database reads stay truthful and cannot start an editor or submit a lineup\n')
