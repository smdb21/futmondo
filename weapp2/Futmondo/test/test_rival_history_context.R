source('test/test_rival_reference_bonus_gate.R')
x<-build(list(payment('points',20),payment('ranking',20,'8.1')))
b<-x$cash_ledgers$b;a<-x$cash_ledgers$a
view<-rivals_cash_history_rows(b)
stopifnot(grepl('Points (Round 8: 5)',view$concept[view$bonus_type=='points'],fixed=TRUE),
 grepl('Position 2',view$concept[view$bonus_type=='ranking']),
 grepl('Position 1',rivals_cash_history_rows(a)$concept[rivals_cash_history_rows(a)$bonus_type=='ranking']))
# Prize direction does not reverse actual standings; equal scores share rank.
rules$ranking_mode<-'flop'
v<-rivals_cash_history_rows(build(list(payment('ranking',10)))$cash_ledgers$b)
stopifnot(grepl('Position 2',v$concept[v$bonus_type=='ranking']))
rounds[[2]]$payload$rounds[[1]]$points<-10
v<-rivals_cash_history_rows(build(list(payment('ranking',15)))$cash_ledgers$b)
stopifnot(any(grepl('Position 1 (tied)',v$concept,fixed=TRUE)))
# Same instant, different browser zones; local clock follows the event's DST.
b$date[b$bonus_type=='points']<-'2026-11-03T19:00:00Z'
b$timestamp<-fm_time(b$date)
pst<-rivals_cash_history_rows(b,timezone='America/Los_Angeles')
cet<-rivals_cash_history_rows(b,timezone='Europe/Madrid')
stopifnot(pst$date[pst$bonus_type=='points']=='03/11/2026 11:00 PST',cet$date[cet$bonus_type=='points']=='03/11/2026 20:00 CET',
 identical(pst$money,cet$money),identical(pst$running_balance,cet$running_balance),rivals_display_timezone('invalid')=='Europe/Madrid')
b$date[b$bonus_type=='points']<-'2026-07-03T19:00:00Z';b$timestamp<-fm_time(b$date)
stopifnot(any(rivals_cash_history_rows(b,timezone='America/Los_Angeles')$date=='03/07/2026 12:00 PDT'),any(rivals_cash_history_rows(b,timezone='Europe/Madrid')$date=='03/07/2026 21:00 CEST'))
cat('PASS round points, actual position, tied standings and browser-local DST labels without cash changes\n')

# Render the actual typed messages used by saved and newly calculated ledger rows.
spanish <- function(kind, component="", round="13", settlement="", points=NA_real_,
                    place=NA_real_, tied=FALSE, excluded=FALSE) {
  value <- rivals_bonus_message(kind, component, round, settlement, points, place, tied, excluded)
  if (is.character(value)) value else fm_message_text(value$key, value$args, "es-ES")
}
stopifnot(
  spanish("dreamteam") == "Once ideal · Jornada 13",
  spanish("combined") == "Pago por once ideal y MVP · Jornada 13",
  spanish("dreamteam", "Best XI bonus") == "Prima por once ideal · Jornada 13",
  spanish("mvp", "Peña {round} <A>") == "Peña {round} <A> · Jornada 13",
  spanish("mvp") == "Prima por MVP · Jornada 13",
  spanish("points", points=0) == "Puntos (jornada 13: 0)",
  spanish("points", points=-2, settlement="13.1") == "Puntos (jornada 13: -2, pago 13.1)",
  spanish("points") == "No constan los puntos de la jornada 13",
  spanish("ranking", place=2, tied=TRUE) == "Posición · Jornada 13 · Puesto 2 (empatado)",
  spanish("other", "Prima de Peña <A> {round}", round="") == "Prima de Peña <A> {round}",
  spanish("other", excluded=TRUE) == "Prima · Jornada 13 (sin efecto en el saldo)")
cat("PASS Spanish bonus names, missing and negative points, tied positions, split and excluded payments\n")
