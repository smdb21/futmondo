source('test/fixtures/lineup_standings.R')
settle <- function(session)for(i in 1:20){later::run_now(0);session$flushReact()}
refs <- lineup_browse_rounds(fixture_rounds,list(r5=list(id='r5',number=5)))
stopifnot(identical(names(refs),paste0('r',5:1)),!any(c('r6','r2b')%in%names(refs)))
overlap <- fixture_rounds
overlap$round_number[c(4,5)] <- c(23,14)
stopifnot(lineup_browse_rounds(overlap,list(r5=list(id='r5',number=14)))[[1]]$number==14)
resumed <- fixture_rounds
resumed$status[resumed$round_id=='r2b'] <- 'running'
resumed_refs <- lineup_browse_rounds(resumed)
stopifnot(identical(resumed_refs[['r2b']]$number,2.1),identical(resumed_refs[['r2']]$number,2))
stopifnot(length(lineup_browse_rounds(transform(fixture_rounds,is_finished=FALSE,status='future',partially_played=FALSE)))==0)
pages <- fm_navigation_pages()
stopifnot(!'lineup'%in%pages$tab,sum(pages$tab=='classification')==1L,pages$label[pages$tab=='classification']=='Lineup & standings')
html <- htmltools::renderTags(lineup_standings_UI())$html
for(id in c('lineup-pitch','classification-classification_table','classification-round_range_slider'))
  stopifnot(length(gregexpr(paste0('id="',id,'"'),html,fixed=TRUE)[[1]])==1L)
cat('PASS chronology, future exclusion, pre-season, single navigation entry and single mounted outputs\n')
shiny::testServer(fixture_server,{
  session$setInputs(lineup_standings_view='my_team');settle(session)
  stopifnot(lineup$view()=='current',fixture_counts$editor==0,fixture_counts$standings==0)
  live <- output[['lineup-live-pitch']]$html
  stopifnot(grepl('Total round points · 0',live,fixed=TRUE),grepl('Round in progress',live,fixed=TRUE))
  session$setInputs(`lineup-browse_round`='r2');settle(session)
  split <- output[['lineup-history_pitch']]$html
  stopifnot(grepl('Own Player',split), grepl('Total round points · 20',split,fixed=TRUE),
    grepl('Round finished',split,fixed=TRUE), grepl('A later subround is pending',split,fixed=TRUE),
    fixture_counts$editor==0)
  session$setInputs(`lineup-browse_round`='r3');settle(session)
  historical <- output[['lineup-history_pitch']]$html
  stopifnot(lineup$view()=='history',grepl('Round finished',historical,fixed=TRUE))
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
