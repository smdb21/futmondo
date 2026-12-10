library(reactable)
library(shiny)
library(shinydashboard)
library(shinydashboardPlus)
library(dplyr)

# Safe source-instant parser; never interpret UTC/offset dates in server time.
rivals_parse_datetime <- function(date_vec) fm_time(date_vec)

# ---- Pure helper: per-team buying-power values for the league plot ----
# Transfer-only balance estimates use ALL transfers through the END date
# (not reset at slider start), starting from an explicitly supplied budget.
# Rewards and other account adjustments are not inferred from transfers. Investment and Transaction Volume stay within the [start, end]
# range. Returns a data frame (team_id, team, value, range_label) where
# range_label describes the window used (for labels/tooltips).
rivals_buying_power_values <- function(pressroom_df, teams, metric = "cash",
                                       start_date = NULL, end_date = NULL,
                                       initial_budget = NA_real_) {
  team_ids <- if (!is.null(teams) && "teamid" %in% colnames(teams)) as.character(teams$teamid) else character(0)
  team_names_map <- if (!is.null(teams) && "teamname" %in% colnames(teams)) setNames(as.character(teams$teamname), as.character(teams$teamid)) else character(0)

  plot_df <- data.frame(
    team_id = team_ids,
    team = ifelse(team_ids %in% names(team_names_map), team_names_map[team_ids], team_ids),
    stringsAsFactors = FALSE
  )

  if (!nrow(plot_df)) {
    plot_df$value <- numeric(); plot_df$range_label <- character()
    return(plot_df)
  }
  if (is.null(pressroom_df) || !is.data.frame(pressroom_df) || nrow(pressroom_df) == 0) {
    plot_df$value <- if (metric == "cash") initial_budget else 0
    plot_df$range_label <- if (metric == "cash") "all transfers through end date" else "within selected range"
    return(plot_df)
  }

  parsed <- fm_time(pressroom_df$created)

  # Cash: no start filter (balance from all transfers through end).
  # Investment / Volume: [start, end] range.
  mask <- !is.na(parsed)
  if (metric == "cash") {
    if (!is.null(end_date)) mask <- mask & parsed <= end_date
  } else {
    if (!is.null(start_date)) mask <- mask & parsed >= start_date
    if (!is.null(end_date)) mask <- mask & parsed <= end_date
  }
  sub <- pressroom_df[mask, , drop = FALSE]

  purchases <- rep(0, nrow(plot_df))
  sales <- rep(0, nrow(plot_df))

  if (nrow(sub) > 0) {
    if ("buyer_team_id" %in% colnames(sub) && "price" %in% colnames(sub)) {
      buys_agg <- sub %>%
        dplyr::filter(!is.na(buyer_team_id) & nzchar(as.character(buyer_team_id))) %>%
        dplyr::group_by(buyer_team_id = as.character(buyer_team_id)) %>%
        dplyr::summarise(total = sum(suppressWarnings(as.numeric(price)), na.rm = TRUE), .groups = "drop")
      if (nrow(buys_agg) > 0) {
        m <- match(plot_df$team_id, buys_agg$buyer_team_id)
        purchases <- ifelse(!is.na(m), buys_agg$total[m], 0)
      }
    }
    if ("seller_team_id" %in% colnames(sub) && "price" %in% colnames(sub)) {
      sells_agg <- sub %>%
        dplyr::filter(!is.na(seller_team_id) & nzchar(as.character(seller_team_id))) %>%
        dplyr::group_by(seller_team_id = as.character(seller_team_id)) %>%
        dplyr::summarise(total = sum(suppressWarnings(as.numeric(price)), na.rm = TRUE), .groups = "drop")
      if (nrow(sells_agg) > 0) {
        m <- match(plot_df$team_id, sells_agg$seller_team_id)
        sales <- ifelse(!is.na(m), sells_agg$total[m], 0)
      }
    }
  }

  if (metric == "cash") {
    plot_df$value <- initial_budget - purchases + sales
    plot_df$range_label <- "all transfers through end date"
  } else if (metric == "investment") {
    plot_df$value <- purchases
    plot_df$range_label <- "within selected range"
  } else {
    plot_df$value <- purchases + sales
    plot_df$range_label <- "within selected range"
  }

  plot_df
}

# ---- Pure helper: build the "Pivot by Player" buy/sell ledger ----
# Pairs buys to sells by player_id (falling back to player_name when no id is
# exposed). Uses raw timestamps for matching/sorting (ISO 8601 sorts
# chronologically as a string). Returns a data frame WITHOUT a "Sold" column;
# a buy with no later sell has NA sell fields. Helper columns (PlayerID) are
# present for pairing and should be hidden in the table.
rivals_build_pivot_ledger <- function(pressroom_df, rival_id) {
  empty <- data.frame(
    Player = character(0), PlayerID = character(0),
    Buy_Date = character(0), Buy_Type = character(0), Bought_Price = numeric(0),
    Sell_Date = character(0), Sell_Type = character(0), Sold_Price = numeric(0), Net_PL = numeric(0),
    stringsAsFactors = FALSE
  )
  if (is.null(pressroom_df) || !is.data.frame(pressroom_df) || nrow(pressroom_df) == 0) return(empty)
  if (is.null(rival_id) || rival_id == "") return(empty)

  # NA-safe team filtering (NA == rival_id yields NA, which would select an
  # NA row when used as a row index).
  buys <- pressroom_df[!is.na(pressroom_df$buyer_team_id) & pressroom_df$buyer_team_id == rival_id, , drop = FALSE]
  sells <- pressroom_df[!is.na(pressroom_df$seller_team_id) & pressroom_df$seller_team_id == rival_id, , drop = FALSE]
  if (nrow(buys) == 0) return(empty)

  key_of <- function(df) {
    if ("player_id" %in% colnames(df) && all(nzchar(as.character(df$player_id)))) {
      as.character(df$player_id)
    } else if ("player_name" %in% colnames(df)) {
      as.character(df$player_name)
    } else {
      rep(NA_character_, nrow(df))
    }
  }
  name_of <- function(df) {
    if ("player_name" %in% colnames(df)) as.character(df$player_name) else rep("Unknown", nrow(df))
  }

  buys$key <- key_of(buys)
  buys$display_name <- name_of(buys)
  buys$buy_ts <- rivals_parse_datetime(buys$created)
  # Skip buys with invalid (NA) timestamps rather than ordering on fabricated now.
  buys <- buys[!is.na(buys$buy_ts), , drop = FALSE]
  if (nrow(buys) == 0) return(empty)
  buys <- buys[order(buys$buy_ts), , drop = FALSE]

  sells$key <- key_of(sells)
  sells$sell_ts <- rivals_parse_datetime(sells$created)
  # Skip sells with invalid (NA) timestamps rather than matching on fabricated now.
  sells <- sells[!is.na(sells$sell_ts), , drop = FALSE]
  sells <- sells[order(sells$sell_ts), , drop = FALSE]

  all_keys <- unique(buys$key)
  all_keys <- all_keys[!is.na(all_keys) & nzchar(all_keys)]
  if (length(all_keys) == 0) return(empty)

  ledger_rows <- lapply(all_keys, function(pk) {
    p_buys <- buys[buys$key == pk, , drop = FALSE]
    p_sells <- sells[sells$key == pk, , drop = FALSE]
    if (nrow(p_buys) == 0) return(NULL)

    used_sells <- integer(0)
    rows <- lapply(seq_len(nrow(p_buys)), function(bi) {
      b <- p_buys[bi, ]
      buy_price <- suppressWarnings(as.numeric(b$price))
      buy_date_raw <- as.character(b$created)
      buy_type <- if ("type" %in% colnames(b)) as.character(b$type) else "transfer"

      # First unused sell (by raw timestamp) strictly after this buy.
      sell_match_idx <- NA_integer_
      if (nrow(p_sells) > 0) {
        for (si in seq_len(nrow(p_sells))) {
          if (si %in% used_sells) next
          if (p_sells$sell_ts[si] > b$buy_ts) {
            sell_match_idx <- si
            break
          }
        }
      }

      if (!is.na(sell_match_idx)) {
        used_sells <<- c(used_sells, sell_match_idx)
        s <- p_sells[sell_match_idx, ]
        sell_price <- suppressWarnings(as.numeric(s$price))
        sell_date_raw <- as.character(s$created)
        sell_type <- if ("type" %in% colnames(s)) as.character(s$type) else "transfer"
        data.frame(
          Player = b$display_name,
          PlayerID = pk,
          Buy_Date = buy_date_raw,
          Buy_Type = buy_type,
          Bought_Price = buy_price,
          Sell_Date = sell_date_raw,
          Sell_Type = sell_type,
          Sold_Price = sell_price,
          Net_PL = sell_price - buy_price,
          stringsAsFactors = FALSE
        )
      } else {
        data.frame(
          Player = b$display_name,
          PlayerID = pk,
          Buy_Date = buy_date_raw,
          Buy_Type = buy_type,
          Bought_Price = buy_price,
          Sell_Date = NA_character_,
          Sell_Type = NA_character_,
          Sold_Price = NA_real_,
          Net_PL = NA_real_,
          stringsAsFactors = FALSE
        )
      }
    })

    valid <- Filter(Negate(is.null), rows)
    if (length(valid) == 0) return(NULL)
    bind_rows(valid)
  })

  ledger <- Filter(Negate(is.null), ledger_rows)
  if (length(ledger) == 0) return(empty)
  ledger <- bind_rows(ledger)

  # Sort by raw buy timestamp, newest first (ISO 8601 sorts chronologically).
  # All ledger buys carry valid timestamps (invalid ones were skipped above),
  # but keep NA handling explicit for safety.
  ledger$buy_ts <- rivals_parse_datetime(ledger$Buy_Date)
  ledger <- ledger[order(ledger$buy_ts, decreasing = TRUE, na.last = TRUE), , drop = FALSE]
  ledger$buy_ts <- NULL
  ledger
}

# Project already matched shared-ledger trades; never recalculate profit from a
# second transfer feed. Unmatched purchases/sales retain unknown opposite costs.
rivals_realized_trade_rows <- function(ledger) {
  empty<-data.frame(Player=character(),PlayerID=character(),PlayerCell=character(),Buy_Date=character(),Buy_Type=character(),
    Bought_Price=numeric(),Sell_Date=character(),Sell_Type=character(),Sold_Price=numeric(),Fees=numeric(),Net_PL=numeric())
  if(!is.data.frame(ledger)||!nrow(ledger)||!all(c("id","type","included","amount","date","player_id")%in%names(ledger)))return(empty)
  trades<-attr(ledger,"realized_trades")
  if(!is.list(trades)||!is.data.frame(trades$pairs))return(empty)
  included<-ledger$included%in%TRUE
  buys<-which(included & ledger$type%in%c("buy","clause"))
  sells<-which(included & ledger$type%in%c("sell","clause_sell"))
  club<-ledger$transfer_club %||% rep("",nrow(ledger))
  logo<-ledger$transfer_logo %||% rep("",nrow(ledger))
  has_crest<-(!is.na(club) & nzchar(club)) | (!is.na(logo) & nzchar(logo))
  pairs<-trades$pairs
  purchase<-match(pairs$buy_id,ledger$id);sale<-match(pairs$sell_id,ledger$id)
  crest_buy<-purchase;crest_sell<-sale
  bought<-purchase;sold<-sale
  buy_dates<-ledger$date[purchase];sell_dates<-ledger$date[sale]
  buy_types<-ledger$type[purchase];sell_types<-ledger$type[sale]
  # Equal-time closed batches can establish an exact total without an exact
  # individual pairing. Show their sums once and label the grouped source dates.
  grouped<-which(grepl(",",pairs$buy_id,fixed=TRUE)|grepl(",",pairs$sell_id,fixed=TRUE))
  for(i in grouped){
    bi<-match(strsplit(pairs$buy_id[i],",",fixed=TRUE)[[1]],ledger$id)
    si<-match(strsplit(pairs$sell_id[i],",",fixed=TRUE)[[1]],ledger$id)
    bought<-c(bought,bi);sold<-c(sold,si)
    purchase[i]<-bi[1];sale[i]<-si[1]
    crest_buy[i]<-bi[match(TRUE,has_crest[bi],nomatch=1L)]
    crest_sell[i]<-si[match(TRUE,has_crest[si],nomatch=1L)]
    buy_dates[i]<-ledger$date[bi[which.min(fm_time(ledger$date[bi]))]]
    sell_dates[i]<-ledger$date[si[which.max(fm_time(ledger$date[si]))]]
    buy_types[i]<-"Grouped purchases; individual order unknown"
    sell_types[i]<-"Grouped sales; individual order unknown"
  }
  unbought<-setdiff(sells,sold);unsold<-setdiff(buys,bought)
  b<-c(purchase,unsold,rep(NA_integer_,length(unbought)))
  a<-c(sale,rep(NA_integer_,length(unsold)),unbought)
  if(!length(b))return(empty)
  chosen<-ifelse(!is.na(b),b,a)
  player<-if("transfer_player_name"%in%names(ledger))as.character(ledger$transfer_player_name[chosen])else rep("",length(chosen))
  ids<-as.character(ledger$player_id[chosen])
  fallback<-is.na(player)|!nzchar(player);player[fallback]<-ids[fallback]
  player[is.na(player)|!nzchar(player)]<-"Unknown player"
  # Use the club at purchase, then the sale when purchase metadata is missing.
  paired_crest<-ifelse(has_crest[crest_buy],crest_buy,crest_sell)
  crest<-c(paired_crest,unsold,unbought)
  rows<-data.frame(Player=player,PlayerID=ids,
    PlayerCell=rivals_transfer_player_html(player,club[crest],logo[crest],ids),
    Buy_Date=c(buy_dates,ledger$date[unsold],rep(NA_character_,length(unbought))),
    Buy_Type=c(buy_types,ledger$type[unsold],rep(NA_character_,length(unbought))),
    Bought_Price=c(pairs$buy_price,-ledger$amount[unsold],rep(NA_real_,length(unbought))),
    Sell_Date=c(sell_dates,rep(NA_character_,length(unsold)),ledger$date[unbought]),
    Sell_Type=c(sell_types,rep(NA_character_,length(unsold)),ledger$type[unbought]),
    Sold_Price=c(pairs$sell_price,rep(NA_real_,length(unsold)),ledger$amount[unbought]),
    Fees=c(pairs$fees,rep(NA_real_,length(unsold)+length(unbought))),
    Net_PL=c(pairs$profit,rep(NA_real_,length(unsold)+length(unbought))),stringsAsFactors=FALSE)
  dates<-ifelse(!is.na(rows$Buy_Date),rows$Buy_Date,rows$Sell_Date)
  rows[order(fm_time(dates),decreasing=TRUE,na.last=TRUE),,drop=FALSE]
}

# ---- Pure helper: reorder the transaction log into display column order ----
# Visible columns first (date, type, concept, money, running_balance), then the
# hidden helper columns (id, category, timestamp, batch_*). All fields are
# preserved and row order/values are unchanged; only the column order changes
# so the reactable renders "Date" first.
rivals_tx_display_df <- function(filtered) {
  if (is.null(filtered) || !is.data.frame(filtered) || nrow(filtered) == 0) return(filtered)
  visible_cols <- c("date", "type", "concept", "money", "running_balance")
  helper_cols <- c("id", "category", "timestamp", "batch_key", "is_batch_header", "batch_final_balance")
  present <- colnames(filtered)
  ordered_cols <- c(
    intersect(visible_cols, present),
    intersect(helper_cols, present),
    setdiff(present, c(visible_cols, helper_cols))
  )
  filtered[, ordered_cols, drop = FALSE]
}

# Shared player cell used by both league and selected-team transaction tables.
rivals_transfer_player_html <- function(name,club,logo,id,players=NULL) {
  clean<-function(x){x<-as.character(x);x[is.na(x)]<-"";x}
  name<-clean(name);club<-clean(club);logo<-clean(logo);id<-clean(id)
  if(is.data.frame(players)&&all(c("id","team")%in%names(players))){
    index<-match(id,as.character(players$id))
    for(i in which(!is.na(index)&!nzchar(club)&!nzchar(logo))){
      club[i]<-clean(players$team[index[i]])
      if("logo"%in%names(players))logo[i]<-clean(players$logo[index[i]])
    }
  }
  label<-as.character(htmltools::htmlEscape(name))
  keys<-paste(club,logo,sep="|");unique_rows<-which(!duplicated(keys))
  images<-vapply(unique_rows,function(i){
    image_name<-get_team_image_name(club[i],logo=logo[i])
    if(!nzchar(image_name))return("")
    as.character(shiny::tags$img(src=paste0(TEAM_LOGO_URL,image_name,".png"),alt="",width=22,height=22,
      loading="lazy",decoding="async",style="object-fit:contain; margin-right:7px; vertical-align:middle;",
      onerror="this.style.display='none';"))
  },character(1))
  label<-paste0(images[match(keys,keys[unique_rows])],label)
  label
}
rivals_display_text <- function(text) {
  text<-gsub("reconstructed","estimated",text,ignore.case=TRUE)
  gsub("reconstruction","calculation",text,ignore.case=TRUE)
}
# View-only projection of the complete shared ledger. Balances were calculated
# before selection, filtering, pagination or sorting; undated rows retain their labels.
rivals_display_timezone <- function(timezone) {
  if(is.character(timezone)&&length(timezone)==1L&&!is.na(timezone)&&timezone%in%fm_timezones())timezone else "Europe/Madrid"
}
# Keep settlement identifiers verbatim, including split payments such as 8.1.
rivals_bonus_message <- function(kind, component, round, settlement, points, place, tied, excluded) {
  msg <- function(key, ...) list(type = "message", key = key, args = list(...))
  split_payment <- !is.na(settlement) && nzchar(settlement) && settlement != round
  if (kind == "points") {
    number <- if (nzchar(round)) round else "?"
    args <- list(round=number)
    key <- if (split_payment) "bonus.split_points" else "bonus.round_points"
    if (split_payment) args$settlement <- settlement
    if (length(points) && is.finite(points)) args$points <- fm_number_arg(points) else key <- paste0(key, "_unknown")
    reward <- list(type="message", key=key, args=args)
  } else {
    reward <- switch(kind, ranking=msg("filter.position"), combined=msg("bonus.combined"),
      dreamteam=msg("ui.best_xi"), mvp=msg("bonus.mvp_reward"),
      if (component %in% c("", "bonus", "Bonus")) msg("bonus.generic") else component)
    # A recorded bonus may carry a free-text source concept instead of a settlement ID.
    if (kind %in% c("dreamteam", "mvp") && !is.na(component) && nzchar(component) &&
        !component %in% c("Best XI reward", "Best XI", "MVP reward", "MVP", "dreamTeam", "dreamteam", "mvp", "bonus") &&
        !grepl("^[0-9]+([.][0-9]+)?$", component)) {
      reward <- switch(component, "Best XI bonus"=msg("bonus.xi"), "MVP bonus"=msg("admin.mvp_bonus"), component)
    }
    if (nzchar(round)) reward <- msg("bonus.for_round", reward=reward, round=round)
    if (split_payment) reward <- msg("bonus.settlement", reward=reward, settlement=settlement)
    if (kind == "ranking" && length(place)) {
      reward <- if (!is.finite(place)) msg("bonus.place_unknown", reward=reward)
        else msg(if (isTRUE(tied)) "bonus.place_tied" else "bonus.place", reward=reward, place=place)
    }
  }
  if (isTRUE(excluded)) msg("bonus.excluded", reward=reward) else reward
}
rivals_cash_history_rows <- function(ledger,undated=NULL,timezone=fm_display_timezone()) {
  timezone<-rivals_display_timezone(timezone)
  if(!is.data.frame(ledger)||!nrow(ledger))return(data.frame())
  rows<-if(is.null(undated))ledger else ledger[if(undated)ledger$section%in%"undated"else!ledger$section%in%"undated",,drop=FALSE]
  # Unpaid estimates remain in the calculation ledger, not payment history.
  rows<-rows[!(rows$estimated%in%TRUE & !rows$included%in%TRUE),,drop=FALSE]
  if(!nrow(rows))return(data.frame())
  label<-ifelse(is.finite(rows$round_number),as.character(rows$round_number),"")
  settlement<-if("settlement_label"%in%names(rows))rows$settlement_label else rep("",nrow(rows))
  round<-ifelse(nzchar(label),paste0(" · Round ",label),"")
  round<-paste0(round,ifelse(nzchar(settlement)&settlement!=label,paste0(" · Settlement ",settlement),""))
  excluded <- !rows$included & !rows$type %in% "cash observation"
  concept <- paste0(rows$component, round, ifelse(excluded, " (excluded)", ""))
  date_source<-if("payment_date_source"%in%names(rows))rows$payment_date_source else rep("",nrow(rows))
  output<-data.frame(date=ifelse(rows$section%in%"opening" & is.na(rows$timestamp),"Opening balance",ifelse(date_source%in%c("reference_payment_pending","round_settlement_pending"),"Payment not confirmed",ifelse(is.na(rows$timestamp),"Payment date unknown",fm_format_datetime(rows$timestamp,timezone)))),
    type=ifelse(rows$component%in%"Best XI/MVP payment","Recorded Best XI/MVP payment",ifelse(rows$estimated,"Bonus",rows$type)),concept=concept,money=rows$amount,
    payment_date_estimated=if("payment_date_estimated"%in%names(rows))rows$payment_date_estimated%in%TRUE else rep(FALSE,nrow(rows)),
    payment_date_source=if("payment_date_source"%in%names(rows))as.character(rows$payment_date_source)else rep("",nrow(rows)),
    running_balance=rows$running_balance,source=rivals_display_text(rows$source),included=rows$included,unknown_amounts=rows$unknown_amounts,
    category=rows$category,bonus_type=rows$bonus_type,calculation=if("calculation"%in%names(rows))rows$calculation else "",
    ledger_order=rows$ledger_order,stringsAsFactors=FALSE)
  output$date_instant <- fm_table_instants(rows$timestamp)
  output$date_instant[date_source %in% c("reference_payment_pending","round_settlement_pending")] <- NA_real_
  field<-function(key)if(key%in%names(rows))as.character(rows[[key]])else rep("",nrow(rows))
  name <- field("transfer_player_name")
  unnamed <- is.na(name) | !nzchar(name)
  name[unnamed] <- output$concept[unnamed]
  bonus_icons<-c(points="coins",ranking="trophy",dreamteam="users",mvp="star",combined="award",other="gift")
  bonus_labels <- c(points="bonus.points", ranking="bonus.ranking", dreamteam="bonus.xi",
    mvp="admin.mvp_bonus", combined="bonus.combined", other="bonus.generic")
  bonus_kind<-as.character(rows$bonus_type)
  bonus_kind[rows$component%in%"Best XI/MVP payment"]<-"combined"
  bonus_kind[rows$type%in%c("bonus","ranking") & !bonus_kind%in%names(bonus_icons)]<-"other"
  bonus_indices <- which(bonus_kind %in% names(bonus_icons))
  name[intersect(which(unnamed), bonus_indices)] <- ""
  output$player <- rivals_transfer_player_html(name, field("transfer_club"), field("transfer_logo"), field("player_id"))
  for (kind in intersect(names(bonus_icons), unique(bonus_kind))) {
    key <- bonus_labels[[kind]]
    symbol <- as.character(tags$span(class="fm-bonus-icon", title=fm_message_text(key), `data-fm-title`=key,
      style="display:inline-flex;width:22px;height:22px;align-items:center;justify-content:center;margin-right:7px;vertical-align:middle;",
      icon(bonus_icons[[kind]],style="font-size:18px;margin:0;")))
    indices <- which(bonus_kind %in% kind)
    for (i in indices) {
      reward <- rivals_bonus_message(kind, rows$component[i], label[i], settlement[i],
        rows$round_points[i], rows$round_position[i], rows$round_position_tied[i], excluded[i])
      tag <- if (is.list(reward)) do.call(fm_msg, c(list(reward$key), reward$args)) else tags$span(reward)
      output$concept[i] <- as.character(tag$children[[1]])
      if (unnamed[i]) output$player[i] <- paste0(output$player[i], as.character(tag))
    }
    output$player[indices] <- paste0(symbol, output$player[indices])
  }
  output$player_name <- ifelse(unnamed, output$concept, name)
  output$buyer<-field("transfer_buyer");output$seller<-field("transfer_seller")
  # Saved ledgers retain their canonical source labels; rebrand only the view.
  for (side in c("buyer", "seller")) {
    system <- output[[side]] %in% c("Futmondo", "Futmondo / Mercado", "Futmondo (System)")
    output[[side]][system] <- "LigaRadar"
  }
  output[,c("date","player","money","buyer","seller","type","running_balance",setdiff(names(output),c("date","player","money","buyer","seller","type","running_balance"))),drop=FALSE]
}
rivals_cash_history_widget <- function(ledger,undated=NULL,timezone=fm_display_timezone()) {
  display<-rivals_cash_history_rows(ledger,undated,timezone)
  if(!nrow(display))return(fm_reactable(data.frame(Status="No cash movements available."),compact=TRUE))
  display$date_label <- display$date
  display$date <- display$date_instant
  display$date_instant <- NULL
  display$player_html <- display$player
  display$player <- display$player_name
  display$player_name <- NULL
  fm_reactable(display,compact=TRUE,striped=TRUE,highlight=TRUE,bordered=FALSE,defaultPageSize=15,showPageSizeOptions=TRUE,pageSizeOptions=c(15,30,50),
    details=function(index){text<-display$calculation[index];if(!is.na(text)&&nzchar(text))tags$p(style="white-space:normal;overflow-wrap:anywhere",text)else NULL},
    defaultSorted=list(ledger_order=if(isTRUE(undated))"asc"else"desc"),columns=list(
      date_label=colDef(show=FALSE),player_html=colDef(show=FALSE),
      date=colDef(name="Date",show=!isTRUE(undated),align="left",width=112,sortNALast=TRUE,
        style=list(whiteSpace="normal",overflowWrap="anywhere"),cell=fm_table_date_cell),
      type=colDef(name="Type",align="left",cell=function(value,index){
        kind <- display$bonus_type[index]
        if (display$payment_date_source[index] %in% c("reference_payment_pending","round_settlement_pending")) {
          key <- c(ranking="bonus.pending_ranking", mvp="bonus.pending_mvp", dreamteam="bonus.pending_xi")[kind]
          if (length(key) && !is.na(key)) return(fm_msg(unname(key)))
        }
        if (display$payment_date_source[index] %in% "league_point_payment") return(fm_msg("bonus.point"))
        if (value == "Recorded Best XI/MVP payment") return(fm_msg("bonus.recorded"))
        if (value == "opening") return(fm_msg("admin.starting_cash"))
        if (value == "cash observation") return(fm_msg("bonus.cash_balance"))
        if (value %in% c("buy","sell")) {
          method <- if (display$category[index] %in% "clause") "Clause" else if (display$category[index] %in% "market") "Ordinary" else "Player"
          return(fm_known_message(paste(method, if (value == "buy") "purchase" else "sale")))
        }
        key <- c(ranking="bonus.ranking", mvp="admin.mvp_bonus", dreamteam="bonus.xi", points="bonus.point")[kind]
        if (length(key) && !is.na(key)) return(fm_msg(unname(key)))
        fm_known_message(value)
      }),
      player=colDef(name="Name",html=TRUE,cell=fm_table_player_cell,align="left",minWidth=210,
        style=list(whiteSpace="normal",overflowWrap="anywhere")),buyer=colDef(name="Buyer",align="left"),seller=colDef(name="Seller",align="left"),
      concept=colDef(show=FALSE,name="Concept / Description",align="left",cell=function(value,index){
        note<-paste(display$source[index],if(!display$included[index] && display$type[index]!="cash observation")"Not applied to balance."else"",
          if(display$unknown_amounts[index]>0)"Balance excludes unknown amounts."else"")
        tags$span(title=note,value)
      }),money=colDef(name="Price",align="right",cell=function(value,index){
        if(display$type[index]=="cash observation")return("")
        if(!is.finite(value))return("Unavailable")
        tags$span(style=if(value<0)"color:var(--fm-danger)"else"color:var(--fm-text)",
          paste0(if(value>0)"+"else"",format_table_currency(value)))
      }),running_balance=colDef(name=if(isTRUE(undated))"Calculation subtotal"else"Balance",align="right",cell=ui_financial_amount),
      payment_date_estimated=colDef(show=FALSE),payment_date_source=colDef(show=FALSE),category=colDef(show=FALSE),bonus_type=colDef(show=FALSE),calculation=colDef(show=FALSE),source=colDef(show=FALSE),included=colDef(show=FALSE),unknown_amounts=colDef(show=FALSE),ledger_order=colDef(show=FALSE)))
}

# One nonzero scale over the whole league; zero scores keep the surface color.
# Sorting/pagination do not change the domain.
rivals_points_pills <- function(points) {
  points<-vapply(points,fm_number,numeric(1));known<-is.finite(points)
  colors<-ink<-rep(NA_character_,length(points))
  if(any(known)){
    values<-points[known];nonzero<-values!=0;weights<-rep(0,length(values))
    if(any(nonzero)){
      bounds<-range(values[nonzero])
      if(diff(bounds)>0)weights[nonzero]<-(values[nonzero]-bounds[1])/diff(bounds)
    }
    tokens<-fm_theme_tokens()
    rgb<-round(grDevices::colorRamp(c(tokens$surface,tokens$danger))(weights))
    colors[known]<-grDevices::rgb(rgb[,1],rgb[,2],rgb[,3],maxColorValue=255)
    linear<-rgb/255;linear<-ifelse(linear<=0.04045,linear/12.92,((linear+0.055)/1.055)^2.4)
    luminance<-as.vector(linear %*% c(0.2126,0.7152,0.0722))
    ink[known]<-ifelse(luminance>0.179,"#000000","#FFFFFF")
  }
  lapply(seq_along(points),function(i){
    if(!known[i])return("Unavailable")
    tags$span(class="fm-metric-badge",style=paste0("--fm-metric-bg:",colors[i],";--fm-metric-fg:",ink[i],";"),
      format(points[i],trim=TRUE,scientific=FALSE))
  })
}
rivals_last_access_cell <- function(value,timezone=fm_display_timezone()) {
  timezone<-rivals_display_timezone(timezone)
  stamp<-fm_time(value)
  if(length(stamp)!=1L||is.na(stamp))return("Unavailable")
  fm_format_datetime(stamp,timezone)
}

# Project the same numeric metrics into cards and sortable league columns.
# Missing acquisition flags/inputs remain unknown, including in loading directories.
rivals_financial_metrics <- function(rows) {
  n<-nrow(rows)
  number<-function(field)if(field%in%names(rows))suppressWarnings(as.numeric(rows[[field]]))else rep(NA_real_,n)
  flag<-function(field)if(field%in%names(rows))rows[[field]]%in%TRUE else rep(FALSE,n)
  cash<-number("estimated_cash");value<-number("team_value");opening<-number("initial_budget")
  wealth<-cash+value-opening
  wealth[!flag("cash_activity_complete")|!is.finite(wealth)]<-NA_real_
  profit<-number("trading_profit")
  profit[!flag("trading_profit_complete")|!is.finite(profit)]<-NA_real_
  data.frame(wealth_gained=wealth,trading_profit=profit)
}

# Group evidence limitations for people; full source diagnostics stay in the
# shared dataset. Never turn missing ownership, payment or source evidence into zero.
rivals_calculation_coverage <- function(note) {
  note<-paste(note,collapse=" ")
  if(!nzchar(note))return(character())
  groups<-c(
    "historical ownership|historical lineup|changed round|historical eligibility"="Some historical Best XI/MVP recipients or their eligibility are unverified. Missing evidence can leave rewards out of the wealth estimate.",
    "Movement history completeness|full-season history completeness|page limit"="The retrieved transaction history is not verified as complete for the season.",
    "private/manual adjustments"="Private or manual cash adjustments are not visible in the public transfer history.",
    "starting cash eligibility|assume eligible starting cash"="Some historical reward eligibility assumes the team had sufficient starting cash; this is unverified.",
    "per-round point history|Points missing for round"="Some historical round scores are missing, so their point rewards cannot be fully reconstructed.",
    "Historical per-round standings|Ranking reward configuration"="Historical standings or supported position reward rules are missing.",
    "income lacks round identity|income has no round identity"="Some recorded reward payments cannot yet be linked to a round; overlapping estimates are excluded.",
    "Multiple budget allocations|Unresolved budget allocation"="Starting or reset cash allocations need reconciliation; unresolved allocations are excluded from cash.",
    "Public transfer history is unavailable|Transfer history source is unavailable"="The transfer history source is unavailable; complete cash activity and trading profit cannot be established.",
    "award coverage|Official round awards"="Some official round awards are still missing.",
    "Ranking history incomplete|position.*requires|Reference payment not confirmed"="Some position rewards lack historical standings or a confirmed payment.",
    "Point reward|Reference point reconciliation"="Some point rewards await score, eligibility or payment reconciliation.",
    "points-publication notification is missing"="Some reward dates cannot be established from the saved round publication history.",
    "historical league membership"="Historical position rewards assume the known league membership also applied to those rounds.",
    "Point reward rule unavailable"="The point reward rule is unavailable.",
    "combined Best XI/MVP payment"="Recorded Best XI/MVP cash is retained, but its split between the two rewards is unverified.",
    "Unclassified recorded income"="Some recorded income has an unknown reward type; overlapping estimates are excluded.",
    "Recorded cash differs"="Reconstructed cash differs from the recorded balance; no balancing adjustment is invented.",
    "current.*rule|unchanged.*rule|current.*configuration"="Historical rewards use the available league rules; past rule changes are unverified.")
  present<-vapply(names(groups),function(pattern)grepl(pattern,note,ignore.case=TRUE),logical(1))
  unname(groups[present])
}

rivals_calculation_details <- function(summary,ledger,metric=c("wealth","trading")) {
  metric<-match.arg(metric)
  if(metric=="wealth"){
    labels<-c("Cash balance","Current squad value","Starting cash (subtract)","Overall wealth gained")
    values<-c(summary$cash,summary$squad_value,summary$opening_cash,summary$wealth_gained)
    notes<-rivals_calculation_coverage(summary$wealth_gain_notes)
    notes<-c(notes,summary$wealth_missing)
    if(!length(notes)&&isTRUE(summary$wealth_gain_estimated))notes<-summary$status
  }else{
    trades<-attr(ledger,"realized_trades")
    pairs<-trades$pairs
    known<-isTRUE(summary$trading_profit_complete)&&is.data.frame(pairs)&&
      all(c("sell_price","buy_price","fees")%in%names(pairs))
    labels<-c("Completed sales","Matched purchase costs (subtract)","Related fees (subtract)","Trading profit")
    values<-c(if(known)sum(pairs$sell_price)else NA_real_,if(known)sum(pairs$buy_price)else NA_real_,
      if(known)sum(pairs$fees)else NA_real_,summary$trading_profit)
    notes<-rivals_calculation_coverage(summary$trading_profit_notes)
    # Trade-specific diagnostics already describe the missing cost/date/fee.
    # Remove internal player keys and repeated sentences before presentation.
    detail<-gsub("id:[^ ;.]+","the affected player",summary$trading_profit_notes)
    detail<-gsub("[[:xdigit:]]{24}","the affected record",detail)
    detail<-unique(strsplit(detail,"(?<=[.])\\s+",perl=TRUE)[[1]])
    if(!isTRUE(summary$trading_profit_complete))notes<-c(notes,detail)
  }
  notes<-unique(notes[!is.na(notes)&nzchar(notes)])
  fm_info(class="rivals-calculation-details", error=length(notes)>0L,
    tags$p(fm_msg(if(metric=="wealth") "finance.wealth_formula" else "finance.trading_formula")),
    if(metric=="wealth" && isTRUE(summary$wealth_gain_estimated))tags$p(fm_msg("ui.estimate_based_on_reconstructed_cash")),
    tags$dl(class="rivals-calculation-breakdown",lapply(seq_along(labels),function(i)
      tagList(tags$dt(fm_known_message(labels[i])),tags$dd(fm_msg("number.value", value = fm_money_arg(values[i])))))),
    if(length(notes))tags$ul(class="rivals-calculation-notes",lapply(notes,function(note) tags$li(fm_known_message(note)))))
}

# Keep observed team fields selectable even if financial audit details fail.
rivals_finance_table_widget <- function(finances_data,on_error=function(error)NULL,timezone=fm_display_timezone(),selected_id=NULL,selection_input=NULL,selection_context=NULL,table_id=NULL) {
  timezone<-rivals_display_timezone(timezone)
  df<-finances_data$team_finances
  if(!is.data.frame(df)||!nrow(df))return(NULL)
  transaction_counts<-if("player_transactions"%in%names(df))as.numeric(df$player_transactions)else rep(NA_real_,nrow(df))
  selected_row<-function(ids){
    index<-match(selected_id,ids)
    index[!is.na(index)]
  }
  click<-"select"
  if(!is.null(selection_input)&&!is.null(table_id)){
    click<-htmlwidgets::JS(paste0("function(row) {
      if (!row || row.selected) return;
      Reactable.getInstance(", jsonlite::toJSON(table_id,auto_unbox=TRUE), ").setRowsSelected([row.id]);
      Shiny.setInputValue(", jsonlite::toJSON(selection_input,auto_unbox=TRUE), ", {
        id: row.values.team_id_hidden, context: ", jsonlite::toJSON(selection_context,auto_unbox=TRUE), "
      }, {priority: 'event'});
    }"))
  }
  currency<-function(value){value<-fm_number(value);if(is.finite(value))format_table_currency(value)else""}
  public_columns<-function(rows){
    pills<-rivals_points_pills(rows$Points)
    list(.selection=colDef(show=FALSE),team_id_hidden=colDef(show=FALSE),Team=colDef(name="User Team",align="left",minWidth=130,
        cell=htmlwidgets::JS("function(cell) {
          return React.createElement('button', {
            type: 'button', className: 'rivals-team-button', 'aria-pressed': cell.selected
          }, cell.value);
        }")),
      `Overall wealth gained`=colDef(align="right",minWidth=155,cell=function(value,index){
        note<-if(!"net_gain_estimated"%in%names(df)||!identical(df$net_gain_estimated[index],FALSE))"Estimate: cash plus squad value minus starting cash"else "Cash plus squad value minus starting cash"
        tags$span(title=note,style=if(is.finite(value)&&value<0)"color:var(--fm-danger)"else NULL,
          if(is.finite(value))currency(value)else "Unavailable")
      }),
      `Trading profit`=colDef(align="right",minWidth=140,cell=function(value){
        tags$span(title="Retrieved completed sales minus matched purchase costs and related fees",
          style=if(is.finite(value)&&value<0)"color:var(--fm-danger)"else NULL,
          if(is.finite(value))currency(value)else "Unavailable")
      }),
      `Squad Value`=colDef(cell=currency,align="right",minWidth=125),
      `Player transactions`=colDef(align="right",minWidth=145,na="Unavailable",format=colFormat(separators=TRUE,digits=0),
        header=tags$span(fm_msg("ui.player_transactions"),title="Recorded player purchases and sales, including clauses. Bonuses and fees excluded; covers retrieved history.")),
      `Last Access`=colDef(header=tags$span(fm_msg("ui.last_access")),
        minWidth=165,cell=function(value)rivals_last_access_cell(value,timezone),headerClass="fm-metric-header"),
      Points=colDef(align="center",minWidth=90,cell=function(value,index)pills[[index]]))
  }
  fallback<-function(){
    directory<-rival_finance_directory(df)
    rows<-data.frame(Team=directory$teamname,`Squad Value`=directory$team_value,
      `Last Access`=as.numeric(fm_time(directory$last_access)),Points=directory$points,check.names=FALSE)
    rows$`Overall wealth gained`<-rep(NA_real_,nrow(rows))
    rows$`Trading profit`<-rep(NA_real_,nrow(rows))
    rows$`Player transactions`<-transaction_counts[match(directory$teamid,as.character(df$teamid))]
    rows$team_id_hidden<-directory$teamid
    fm_reactable(rows,class="rivals-standings",compact=TRUE,striped=TRUE,highlight=TRUE,selection="single",
      onClick=click,defaultSelected=selected_row(rows$team_id_hidden),defaultPageSize=10,
      defaultColDef=colDef(sortNALast=TRUE),columns=public_columns(rows))
  }
  widget<-tryCatch({
    metrics<-rivals_financial_metrics(df)
    df_display<-data.frame(Team=df$teamname,Balance=df$estimated_cash,
      `Overall wealth gained`=metrics$wealth_gained,`Trading profit`=metrics$trading_profit,
      `Player transactions`=transaction_counts,
      `Squad Value`=df$team_value,`Last Access`=df$last_access,Points=df$points,
      `Last updated`=df$as_of,check.names=FALSE)
    if(!all(c("teamname","estimated_cash","as_of","team_value","last_access","points")%in%names(df)))stop("Financial directory is incomplete")
    df_display$team_id_hidden<-as.character(df$teamid)
    df_display$`Last Access`<-as.numeric(fm_time(df_display$`Last Access`))
    fm_reactable(df_display,class="rivals-standings",compact=TRUE,striped=TRUE,highlight=TRUE,bordered=FALSE,
      selection="single",onClick=click,defaultSelected=selected_row(df_display$team_id_hidden),defaultPageSize=10,defaultSorted=list(`Balance`="desc"),
      defaultColDef=colDef(sortNALast=TRUE),
      columns=c(public_columns(df_display),list(
        `Balance`=colDef(name="Estimated balance",align="right",cell=function(value){
          value<-fm_number(value);if(!is.finite(value))return("")
          tags$span(style=if(value<0)"color: var(--fm-danger); font-weight:700;"else"font-weight:700;",currency(value))
        }),`Last updated`=colDef(show=FALSE))))
  },error=function(error){on_error(error);fallback()})
  if(!is.null(selection_input))widget<-htmlwidgets::onRender(widget,
    "function(el,x,data){
      var table=Reactable.getInstance(el.id);
      var index=table.data.findIndex(function(row){return row.team_id_hidden===data.selected;});
      table.setRowsSelected(index<0?[]:[String(index)]);
    }",data=list(selected=selected_id))
  widget
}

# Summary cards reuse the league ledger; no additional financial reads.
rivals_inflow_totals <- function(ledger) {
  names<-c("opening","sales","market","clauses","unknown","bonuses","points","ranking","mvp","dreamteam","other","total")
  empty<-as.list(setNames(rep(NA_real_,length(names)),names));empty$incomplete<-TRUE
  if(!is.data.frame(ledger)||!nrow(ledger)||!all(c("amount","type","included")%in%colnames(ledger)))return(empty)
  rows<-ledger[ledger$included%in%TRUE,,drop=FALSE]
  category<-if("category"%in%colnames(rows))as.character(rows$category)else rep("",nrow(rows))
  bonus<-if("bonus_type"%in%colnames(rows))as.character(rows$bonus_type)else rep("",nrow(rows))
  positive<-is.finite(rows$amount)&rows$amount>0
  amount<-function(mask)sum(rows$amount[positive & mask])
  sales<-rows$type%in%c("sell","clause_sell");clauses<-sales & (category%in%"clause"|rows$type%in%"clause_sell")
  market<-sales & category%in%"market" & !clauses
  rewards<-rows$type%in%c("bonus","ranking")
  allocations<-attr(ledger,"award_payment_allocations")
  unresolved_awards<-is.data.frame(allocations)&&nrow(allocations)>0L&&any(allocations$status!="validated")
  attributed_mvp<-if(is.data.frame(allocations)&&nrow(allocations)&&all(allocations$status=="validated"))sum(allocations$mvp)else 0
  list(opening=amount(rows$type%in%"opening"),sales=amount(sales),market=amount(market),clauses=amount(clauses),unknown=amount(sales & !market & !clauses),
    bonuses=amount(rewards),points=amount(rewards & bonus%in%"points"),ranking=amount(rewards & (bonus%in%"ranking"|rows$type%in%"ranking")),
    mvp=if(unresolved_awards)NA_real_ else amount(rewards & bonus%in%"mvp")+attributed_mvp,dreamteam=if(unresolved_awards)NA_real_ else amount(rewards & bonus%in%"dreamteam")-attributed_mvp,
    other=amount(!rows$type%in%c("opening","sell","clause_sell","bonus","ranking")),total=amount(rep(TRUE,nrow(rows))),incomplete=any(!is.finite(rows$amount))||length(attr(ledger,"pending_bonus_types"))>0L||isTRUE(attr(ledger,"point_rewards_incomplete")))
}

rivals_outflow_totals <- function(ledger) {
  empty<-list(market=NA_real_,clauses=NA_real_,purchases=NA_real_,unknown=NA_real_,other=NA_real_,total=NA_real_,incomplete=TRUE)
  if(!is.data.frame(ledger)||!nrow(ledger)||!all(c("amount","type","included")%in%names(ledger)))return(empty)
  rows<-ledger[ledger$included%in%TRUE,,drop=FALSE]
  category<-if("category"%in%names(rows))as.character(rows$category)else rep("",nrow(rows))
  negative<-is.finite(rows$amount)&rows$amount<0
  buy<-rows$type%in%c("buy","clause")
  clauses<-buy & (category%in%"clause"|rows$type%in%"clause")
  market<-buy & category%in%"market" & !clauses
  amount<-function(mask)-sum(rows$amount[negative & mask])
  list(market=amount(market),clauses=amount(clauses),purchases=amount(buy),unknown=amount(buy & !market & !clauses),
    other=amount(!buy),total=amount(rep(TRUE,nrow(rows))),incomplete=any(!is.finite(rows$amount)))
}

rivals_summary_values <- function(info, teams, finances, team_id) {
  number <- function(x) { x <- suppressWarnings(as.numeric(x)); if(length(x)==1L && is.finite(x)) x else NA_real_ }
  row <- if(is.data.frame(finances) && "teamid" %in% names(finances)) finances[finances$teamid %in% team_id,,drop=FALSE] else data.frame()
  cash <- if(nrow(row)==1L)number(row$estimated_cash)else NA_real_
  label <- if(nrow(row)==1L&&identical(row$confidence,"Reconciled"))"Balance matches recorded cash"else "Estimated balance"
  notes <- rivals_display_text(if(nrow(row)==1L)row$estimate_notes else "")
  status <- rivals_display_text(if(nrow(row)==1L)mvp_text(row$estimate_summary)else "")
  observed<-if(nrow(row)==1L)number(row$observed_cash)else number(info$budget)
  observed_fresh<-nrow(row)==1L&&isTRUE(row$observed_cash_fresh)
  difference<-if(nrow(row)==1L)number(row$reconciliation_difference)else NA_real_
  purchases<-if(nrow(row)==1L)number(row$total_spent)else NA_real_
  sales<-if(nrow(row)==1L)number(row$total_sales)else NA_real_
  net_gain<-if(nrow(row)==1L)number(row$net_profit_loss)else NA_real_
  net_gain_estimated<-nrow(row)!=1L||!identical(row$net_gain_estimated,FALSE)
  public_team<-if(is.data.frame(teams)&&"teamid"%in%names(teams))teams[teams$teamid%in%team_id,,drop=FALSE]else data.frame()
  squad_value<-fm_number(public_team$teamValue,fm_number(row$team_value,fm_number(info$teamValue)))
  trading_profit<-if(nrow(row)==1L)number(row$trading_profit)else NA_real_
  trading_profit_complete<-nrow(row)==1L&&isTRUE(row$trading_profit_complete)
  trading_profit_notes<-rivals_display_text(if(nrow(row)==1L)row$trading_profit_notes else "Trading history is still loading.")
  if(!trading_profit_complete)trading_profit<-NA_real_
  opening<-if(nrow(row)==1L)number(row$initial_budget)else NA_real_
  cash_activity_complete<-nrow(row)==1L&&isTRUE(row$cash_activity_complete)
  wealth_missing<-c(if(!is.finite(cash))"Cash balance is unavailable.",
    if(!cash_activity_complete)"Included cash activity contains missing amounts or has not loaded.",
    if(!is.finite(squad_value))"Current squad valuation is unavailable.",
    if(!is.finite(opening))"Starting cash allocation is unavailable.")
  metric_row<-row
  metric_row$team_value<-rep(squad_value,nrow(metric_row))
  metrics<-rivals_financial_metrics(metric_row)
  wealth_gained<-if(nrow(metrics)==1L)metrics$wealth_gained else NA_real_
  wealth_gain_estimated<-net_gain_estimated||length(wealth_missing)>0L
  wealth_gain_notes<-paste(c(wealth_missing,notes),collapse=" ")
  position <- number(info$position)
  rank_label <- "Rank position"
  if(!is.finite(position) && is.data.frame(teams) && all(c("teamid","points") %in% names(teams))){
    points <- suppressWarnings(as.numeric(teams$points)); selected <- which(teams$teamid %in% team_id)
    if(length(selected)==1L && all(is.finite(points))){
      position <- rank(-points,ties.method="min")[selected]
      rank_label <- "By total points (ties share rank)"
    }
  }
  list(cash=cash,label=label,notes=notes,status=status,position=position,rank_label=rank_label,observed_cash=observed,observed_cash_fresh=observed_fresh,difference=difference,purchases=purchases,sales=sales,squad_value=squad_value,net_gain=net_gain,net_gain_estimated=net_gain_estimated,
    trading_profit=trading_profit,trading_profit_complete=trading_profit_complete,trading_profit_notes=trading_profit_notes,
    opening_cash=opening,wealth_missing=wealth_missing,wealth_gained=wealth_gained,wealth_gain_estimated=wealth_gain_estimated,wealth_gain_notes=wealth_gain_notes)
}

rivals_status_message <- function(message, loading=FALSE, error=FALSE, details=NULL) {
  if(!nzchar(message) && is.null(details))return(NULL)
  if(loading)return(tagList(
    fm_info(message,inline=TRUE,class="rivals-loading-status"),
    fm_info(details,error=error)))
  fm_info(message,details,error=error)
}

rivals_update_details <- function(rows, timezone=fm_display_timezone(), checked_at=NULL) {
  if(!is.data.frame(rows)||!nrow(rows)||!all(c("teamname","as_of")%in%names(rows)))return(NULL)
  checked <- fm_time(checked_at)
  tags$div(if(length(checked)==1L&&!is.na(checked))tags$p(fm_msg("finance.last_check", date = fm_date_arg(checked, timezone))),
    tags$strong(fm_msg("ui.latest_balance_evidence")), tags$ul(lapply(seq_len(nrow(rows)),function(i){
    stamp<-fm_time(mvp_text(rows$as_of[i]))
    tags$li(rows$teamname[i], ": ", if(length(stamp)==1L&&!is.na(stamp))
      fm_format_datetime(stamp,timezone)else"Update time unavailable")
  })))
}

rivals_UI <- function(id) {
  ns <- NS(id)
tagList(
    # League Financial Standings Overview & Scouting Target Selection
    fluidRow(
      column(width = 12,
             box(
               title = fm_msg("ui.league_financial_standings_scouting_target_selection"),
               width = 12,
               status = "primary",
               solidHeader = TRUE,
               collapsible = TRUE,
               collapsed = FALSE,
               p(style = "color: var(--fm-muted); font-size: 13px; font-weight: 500; margin-bottom: 12px;",
                 icon("hand-pointer"), fm_msg("ui.select_a_user_team_from_the_table_below")),
               tags$div(id=ns("league_finances_status"),class="shiny-html-output",
                 rivals_status_message("Loading rivals…",loading=TRUE)),
               reactable::reactableOutput(ns("league_finances_table"))
             )
      )
    ),


    # Scouted Rival Details (Summary cards + Player Roster Table)
    uiOutput(ns("scouted_rival_details_ui"))

  )
}

rivals_Server <- function(id, is_module_active, login_token, championship_id, user_team_id, user_teams_RV, refresh_trigger = NULL) {
  moduleServer(id, function(input, output, session) {
    bind_factual_reads(c("get_user_team_info","get_financial_snapshot","get_championship_pressroom","get_league_standings_history","get_user_team_moneymovements"),session,login_token,championship_id,user_team_id,is_active=is_module_active,refresh_trigger=refresh_trigger)

    ns <- session$ns
    display_timezone<-reactive(fm_display_timezone())
    mvp_snapshot <- shared_mvp_source(session,login_token,championship_id,is_module_active,refresh_trigger)
    
    # Observers ----

    # Reactives ----

    parse_safe_datetime <- rivals_parse_datetime

    # Season start date helper -- programmatically detects the reset date
    get_season_start_date <- function(raw_movements = NULL) {
      # --- Case 1: raw_movements is empty or NULL ---
      if (is.null(raw_movements) || nrow(raw_movements) == 0) {
        return(Sys.Date() - 180)
      }

      parsed_dates <- parse_safe_datetime(raw_movements$date)

      # --- Case 2: look for explicit budget-reset rows ---
      # A budget reset is signalled by type == "budget", or by category == "bonus"
      # with money >= 100,000,000 (initial budget allocation).
      budget_mask <- FALSE
      if ("type" %in% colnames(raw_movements)) {
        budget_mask <- as.character(raw_movements$type) == "budget"
      }
      bonus_large_mask <- FALSE
      if ("category" %in% colnames(raw_movements) && "money" %in% colnames(raw_movements)) {
        bonus_large_mask <- as.character(raw_movements$category) == "bonus" &
                            suppressWarnings(as.numeric(raw_movements$money)) >= 100000000
      }
      reset_mask <- budget_mask | bonus_large_mask

      if (any(reset_mask, na.rm = TRUE)) {
        # Use the MOST RECENT budget-reset timestamp as the exact season start.
        reset_dates <- parsed_dates[reset_mask]
        reset_dates <- reset_dates[!is.na(reset_dates)]
        if (length(reset_dates) > 0) {
          return(as.Date(max(reset_dates)))
        }
      }

      # --- Case 3: no explicit budget row -- use earliest transaction in the split ---
      valid_dates <- parsed_dates[!is.na(parsed_dates)]
      if (length(valid_dates) > 0) {
        return(as.Date(min(valid_dates)))
      }

      # --- Final fallback ---
      return(Sys.Date() - 180)
    }

    rival_context_RV <- reactive(list(user=fm_scalar(login_token()[["userid"]]),
      championship=fm_scalar(championship_id()),team=fm_scalar(user_team_id())))
    selected_rival_id_RV <- reactiveVal(NULL)
    selection_team_ids_RV<-reactiveVal(character())
    league_table_rows_RV<-reactiveVal(data.frame())
    table_failure_RV<-reactiveVal(NULL)
    selected_rival_context_RV <- reactiveVal(NULL)
    observeEvent(rival_context_RV(), {
      selected_rival_id_RV(NULL);selected_rival_context_RV(NULL);table_failure_RV(NULL)
      tryCatch(updateReactable("league_finances_table",selected=NA_integer_,session=session),error=function(e)NULL)
    },ignoreNULL=FALSE,priority=100)
    observeEvent(input$rival_team_selection, {
      choice<-input$rival_team_selection;df<-league_finances_RV()$team_finances
      req(identical(choice$context,rival_context_RV()),is.data.frame(df),
        length(choice$id)==1L,choice$id%in%as.character(df$teamid))
      selected_rival_context_RV(rival_context_RV());selected_rival_id_RV(as.character(choice$id))
    },ignoreNULL=TRUE)
    selected_rival_team_id <- reactive({
      if(!identical(selected_rival_context_RV(),rival_context_RV())) return(NULL)
      id<-selected_rival_id_RV()
      if(is.null(id) || !id %in% selection_team_ids_RV()) return(NULL)
      id
    })

    # Detailed financial statistics of selected rival
    rival_financial_summary_box_RV <- reactive({
      req(is_module_active() == TRUE)
      if (!is.null(refresh_trigger)) refresh_trigger()
      req(login_token())
      req(championship_id())
      req(selected_rival_team_id())
      
      info <- get_user_team_info(
        login = login_token(),
        championship_id = championship_id(),
        user_team_id = selected_rival_team_id()
      )
      return(info)
    })
    
    # Selecting another team remounts the tabs on History. Its roster should
    # only load after the browser opens Current team for that selection.
    opened_roster_team <- eventReactive(input$rival_tabs, {
      if (identical(input$rival_tabs, "roster")) selected_rival_team_id()
    }, ignoreNULL = FALSE)
    rival_roster_active <- reactive(isTRUE(is_module_active()) &&
      !is.null(opened_roster_team()) && identical(opened_roster_team(), selected_rival_team_id()))
    read_rival_roster <- factual_read_adapter(session, "get_players_from_team",
      login_token, championship_id, selected_rival_team_id, is_active = rival_roster_active,
      refresh_trigger = refresh_trigger, state_only = TRUE)
    rival_roster_state <- reactive({
      req(rival_roster_active())
      read_rival_roster(login = login_token(), championship_id = championship_id(),
        user_team_id = selected_rival_team_id())
    })
    rival_team_value_display <- resource_display_source(session, function() {
      roster <- rival_roster_state()
      team_id <- selected_rival_team_id()
      directory <- tryCatch(user_teams_RV(), error = function(e) NULL)
      team <- if (is.data.frame(directory)) directory[directory$teamid %in% team_id, , drop = FALSE]
      if (!is.finite(fm_number(team$teamValue))) {
        rows <- league_table_rows_RV()
        team <- rows[rows$teamid %in% team_id, , drop = FALSE]
      }
      team_value_summary(resource_state(team), roster)
    })
    output$rival_team_value_box <- renderUI(team_value_summary_panel(rival_team_value_display(), ns))

    # The same stored observation supplies raw daily trends and displayed players.
    rival_players_table_RV <- reactive({
      state <- rival_roster_state()
      loading <- identical(state$status, "loading")
      shiny::validate(shiny::need(!is.null(state$data), if (loading) "Loading squad…" else resource_failure_message(state$error)),
        errorClass = if (loading) "fm-loading" else character())
      players_table <- state$data
      
      # Return empty data frame gracefully if roster is empty
      if (nrow(players_table) == 0) {
        empty_df <- data.frame(
          id = character(0), name = character(0), role = character(0), role2 = character(0),
          value = numeric(0), change = numeric(0), points = numeric(0), buyPrice = numeric(0),
          clause_price = numeric(0), isClause = logical(0), clause_ratio = numeric(0),
          stringsAsFactors = FALSE
        )
        return(empty_df)
      }
      
      players_table <- players_table %>%
        translate_player_positions() %>%
        calculate_player_changes() %>%
        unify_columns()
      
      # Compute clause-to-valuation ratio defensively (Scout indicator)
      if (nrow(players_table) > 0 && "clause_price" %in% colnames(players_table) && "value" %in% colnames(players_table)) {
        players_table <- players_table %>%
          dplyr::mutate(clause_ratio = clause_price / value)
      } else {
        players_table$clause_ratio <- NA_real_
      }
      
      return(players_table)
    })
    
    # One shared, asynchronous league ledger. Saved evidence renders first.
    league_finances_RV <- shared_rival_finance_source(session,login_token,championship_id,
      user_team_id,user_teams_RV,is_module_active,mvp_snapshot,refresh_trigger)
    observeEvent(league_finances_RV(),{
      rows<-league_finances_RV()$team_finances
      league_table_rows_RV(rows)
      selection_team_ids_RV(if(is.data.frame(rows))sort(as.character(rows$teamid))else character())
    },ignoreNULL=FALSE)


    output$league_finances_status <- renderUI({
      req(isTRUE(is_module_active()),cancelOutput=TRUE)
      state<-league_finances_RV();df<-state$team_finances
      count<-if(is.data.frame(df))nrow(df)else 0L
      loading<-isTRUE(state$loading)||isTRUE(state$finance_loading)||
        identical(state$teams_status,"loading")||(is.null(state$teams_status)&&count==0L)
      message<-if(loading){
        if(count)"Loading financial details…"else "Loading rivals…"
      }else if(count)paste(count,"league teams loaded.")else state$teams_reason %||% ""
      issues<-Filter(nzchar,c(state$finance_error %||% "",state$reason %||% ""))
      failure<-table_failure_RV()
      if(!is.null(failure))issues<-c(issues,paste("Rival table could not be displayed.",resource_failure_message(failure)))
      details<-tagList(if(length(issues))tags$p(paste(unique(issues),collapse=" ")),
        rivals_update_details(df,display_timezone(),state$balances_checked_at))
      has_error<-!is.null(failure)||nzchar(state$finance_error %||% "")||
        (!loading && (length(issues)>0L || (count==0L && nzchar(state$teams_reason %||% ""))))
      rivals_status_message(message,loading=loading,error=has_error,details=details)
    })

    # The table is the single selection control for rival scouting.
    output$league_finances_table <- reactable::renderReactable({
      req(is_module_active() == TRUE)
      finances_data<-list(team_finances=league_table_rows_RV())
      failure<-NULL
      widget<-rivals_finance_table_widget(finances_data,function(error){
        failure<<-isolate(table_failure_RV())
        if(is.null(failure))failure<<-resource_log_failure(resource_failure(error,resource="league_finances_calc",category="schema"))
      },timezone=display_timezone(),selected_id=isolate(selected_rival_id_RV()),
        selection_input=session$ns("rival_team_selection"),selection_context=rival_context_RV(),table_id=session$ns("league_finances_table"))
      table_failure_RV(failure)
      widget
    })

# Render Financial Details Summary card rows for selected rival
 output$rival_financial_summary_box <- renderUI({
      req(is_module_active() == TRUE)
      if (!is.null(refresh_trigger)) refresh_trigger()
      info <- rival_financial_summary_box_RV()
      rival_id <- selected_rival_team_id()

      # Transfer cards reuse the same source precedence/deduplication as cash.
      # Opening allocations, rewards and signed fees are not squad purchases.
      summary <- rivals_summary_values(info,user_teams_RV(),league_finances_RV()$team_finances,rival_id)
      money_out <- summary$purchases
      money_in <- summary$sales
      squad_val <- summary$squad_value
      trading_profit <- summary$trading_profit
      metric_color <- function(value) if(!is.finite(value)||value==0)"var(--fm-muted)"else if(value>0)"var(--fm-text)"else"var(--fm-danger)"
      ledger<-league_finances_RV()$cash_ledgers[[rival_id]]
      metric_details<-function(metric)rivals_calculation_details(summary,ledger,metric)
      cash <- fm_msg("number.value", value = fm_money_arg(summary$cash))
      money_out_fmt <- fm_msg("number.value", value = fm_money_arg(money_out))
      val_sum <- fm_msg("number.value", value = fm_money_arg(squad_val))
      profit_fmt <- fm_msg("number.value", value = fm_money_arg(trading_profit))
      wealth_fmt <- fm_msg("number.value", value = fm_money_arg(summary$wealth_gained))

      total_teams <- if (!is.null(user_teams_RV())) nrow(user_teams_RV()) else 0
      rank_text <- fm_msg("finance.rank_of", position = fm_number_arg(summary$position), count = fm_number_arg(total_teams))

      tagList(
        div(class="rivals-summary-grid",
          column(width = 2,
                 box(
                   title = fm_msg("ui.standings_position"),
                   width = 12,
                   status = "primary",
                   solidHeader = TRUE,
                   div(style = "text-align: center; padding: 10px;",
                       h3(style = "font-weight: 700; color: var(--fm-text); margin: 0; font-size: 20px;", rank_text),
                       p(style = "color: var(--fm-muted); font-size: 11px; text-transform: uppercase; margin-top: 5px;", fm_known_message(summary$rank_label)))
                 )
          ),
          column(width = 2,
                 box(
                   title = fm_msg("ui.money_left_budget"),
                   width = 12,
                   status = "success",
                   solidHeader = TRUE,
                   div(style = "text-align: center; padding: 10px;",
                       h3(style = "font-weight: 700; color: var(--fm-text); margin: 0; font-size: 20px;", cash),
                       fm_info(fm_known_message(summary$label), error=!is.finite(summary$cash)))
                 )
          ),
          column(width = 2,
                 box(
                   title = fm_msg("ui.trading_profit"),
                   width = 12,
                   status = if (is.finite(trading_profit) && trading_profit >= 0) "success" else "warning",
                   solidHeader = TRUE,
                   div(style = "text-align: center; padding: 10px;",
                       h3(style = paste0("font-weight: 700; color: ", metric_color(trading_profit), "; margin: 0; font-size: 20px;"), profit_fmt),
                       metric_details("trading"))
                 )
          ),
          column(width = 2,
                 box(
                   title = fm_msg("ui.squad_investment"),
                   width = 12,
                   status = "warning",
                   solidHeader = TRUE,
                   div(style = "text-align: center; padding: 10px;",
                       h3(style = "font-weight: 700; color: var(--fm-warning); margin: 0; font-size: 20px;", money_out_fmt),
                       p(style = "color: var(--fm-muted); font-size: 11px; text-transform: uppercase; margin-top: 5px;",
                         tags$span(style = "color: var(--fm-danger); font-weight: 600;",
                           fm_msg("rivals.investment_spent", amount = fm_money_arg(money_out))),
                         tags$span(style = "color: var(--fm-muted);", " · "),
                         tags$span(style = "color: var(--fm-text); font-weight: 600;",
                           fm_msg("rivals.investment_sales", amount = fm_money_arg(money_in))))
                       )
                 )
          ),
          column(width = 2,
                 box(
                   title = fm_msg("ui.squad_valuation"),
                   width = 12,
                   status = "primary",
                   solidHeader = TRUE,
                   div(style = "text-align: center; padding: 10px;",
                       h3(style = "font-weight: 700; color: var(--fm-text); margin: 0; font-size: 20px;", val_sum),
                       p(style = "color: var(--fm-muted); font-size: 11px; margin-top: 5px;", fm_msg("ui.current_value_of_players_still_owned")))
                 )
          ),
          column(width = 2,
                 box(
                   title = fm_msg("ui.overall_wealth_gained"),
                   width = 12,
                   status = if(is.finite(summary$wealth_gained)&&summary$wealth_gained>=0)"success"else"warning",
                   solidHeader = TRUE,
                   div(style = "text-align: center; padding: 10px;",
                       h3(style = paste0("font-weight: 700; color:",metric_color(summary$wealth_gained),"; margin: 0; font-size: 20px;"),wealth_fmt),
                       metric_details("wealth"))
                 )
          )
        )
      )
    })
    
    # Plot D: League Squad Value Evolution (Historical valuations of all teams)
    output$team_valuation_history_plot <- plotly::renderPlotly({
      req(is_module_active() == TRUE)
      if (!is.null(refresh_trigger)) refresh_trigger()

      champ_id <- if (!is.null(championship_id)) championship_id() else NULL
      history_df <- NULL
      if (!is.null(champ_id)) {
        tryCatch({
          history_df <- get_league_standings_history(champ_id)
        }, error = function(e) {
          print(paste0("[Plot D] Valuation history fetch warning: ", e$message))
        })
      }

      # A current valuation is one observation, never an invented price history.
      if (is.null(history_df) || nrow(history_df) == 0 || !"team_value" %in% names(history_df)) {
        teams <- user_teams_RV()
        if (is.null(teams) || !nrow(teams) || !"teamValue" %in% names(teams)) {
          return(plotly::plot_ly() %>% fm_plot_layout(annotations = list(list(
            text = "Valuation history unavailable", showarrow = FALSE))))
        }
        history_df <- data.frame(teamname = teams$teamname,
          team_value = suppressWarnings(as.numeric(teams$teamValue)),
          recorded_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S", tz = "UTC"), stringsAsFactors = FALSE)
      }

      # Format dates
      history_df$display_date <- fm_format_datetime(history_df$recorded_at)
      history_df$date <- fm_plot_datetime(history_df$recorded_at)
      history_df$timestamp <- as.numeric(fm_time(history_df$recorded_at)) * 1000

      history_df <- history_df %>% dplyr::arrange(date)

      # Render multi-line spline squad valuations progression
      plotly::plot_ly(data = history_df, x = ~date, y = ~team_value, color = ~teamname, colors = "Set3", type = "scatter", mode = "lines+markers",
                      line = list(width = 2, shape = "spline"),
                      marker = list(size = 5),
                      hoverinfo = "text", customdata = ~timestamp,
                      meta = list(fm_hover = "rival_value", zone = display_timezone()),
                      text = ~paste0("Team: ", teamname, "<br>Date: ", display_date, "<br>Valuation: ", format_table_currency(team_value))) %>%
        fm_plot_layout(
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)",
          xaxis = list(title = "", gridcolor = "#f1f5f9", zeroline = FALSE, tickformat = "%d/%m/%Y"),
          yaxis = list(title = "Squad Valuation (EUR)", gridcolor = "#f1f5f9", zeroline = FALSE, tickformat = "s"),
          legend = list(orientation = "h", x = 0.5, y = -0.25, xanchor = "center"),
          margin = list(l = 60, r = 20, t = 10, b = 40)
        )
    })

    # Plot E: League Buying Power horizontal bar chart
    output$league_finances_plot <- plotly::renderPlotly({
      req(is_module_active() == TRUE)
      if (!is.null(refresh_trigger)) refresh_trigger()
      req(login_token(), championship_id(), user_teams_RV())

      champ_id <- championship_id()
      login <- login_token()
      teams <- user_teams_RV()
      snapshot <- tryCatch(get_financial_snapshot(login, champ_id, user_team_id()), error = function(e) NULL)
      initial <- normalize_league_rules(list(configuration = snapshot$configuration))$initial_budget

      pressroom_df <- tryCatch({
        get_championship_pressroom(login = login, championship_id = champ_id)
      }, error = function(e) NULL)

      date_range <- input$buying_power_date_slider
      metric <- input$buying_power_metric
      if (is.null(metric)) metric <- "cash"

      if (is.null(pressroom_df) || nrow(pressroom_df) == 0 || is.null(date_range) || length(date_range) != 2) {
        # Fallback: show liquid cash from finances
        finances_res <- tryCatch({
          calculate_league_finances(
            login = login,
            championship_id = champ_id,
            user_teams_df = teams,
            initial_budget = initial
          )
        }, error = function(e) NULL)

        teams_df <- if (!is.null(finances_res) && "team_finances" %in% names(finances_res)) finances_res$team_finances else teams
        if (is.null(teams_df) || nrow(teams_df) == 0) return(NULL)

        team_names <- if ("teamname" %in% colnames(teams_df)) teams_df$teamname else if ("name" %in% colnames(teams_df)) teams_df$name else "Unknown"
        team_budgets <- if ("budget" %in% colnames(teams_df)) as.numeric(teams_df$budget) else rep(NA_real_, nrow(teams_df))

        plot_df <- data.frame(
          team = as.character(team_names),
          value = as.numeric(team_budgets),
          stringsAsFactors = FALSE
        ) %>% dplyr::arrange(value)

        colors <- ifelse(plot_df$value >= 0, "#10b981", "#ef4444")
        line_colors <- ifelse(plot_df$value >= 0, "#059669", "#b91c1c")

        return(plotly::plot_ly(
          data = plot_df,
          x = ~value,
          y = ~reorder(team, value),
          type = "bar",
          orientation = "h",
          marker = list(color = colors, line = list(color = line_colors, width = 1)),
          hoverinfo = "text", meta = list(fm_hover = "rival_liquid"),
          text = ~paste0("<b>", team, "</b><br>Liquid Cash: ", format_table_currency(value))
        ) %>%
          fm_plot_layout(
            paper_bgcolor = "rgba(0,0,0,0)",
            plot_bgcolor = "rgba(0,0,0,0)",
            xaxis = list(title = "Liquid Cash (EUR)", gridcolor = "#f1f5f9", zeroline = TRUE, zerolinecolor = "#cbd5e1"),
            yaxis = list(title = "", gridcolor = "#f1f5f9", zeroline = FALSE),
            margin = list(l = 120, r = 20, t = 10, b = 40)
          )
        )
      }

      start_date <- fm_local_midnight(date_range[1],display_timezone())
      end_date <- fm_local_midnight(date_range[2]+1,display_timezone())-0.000001

      # Per-team values via the pure helper. Liquid Cash uses ALL transfers
      # through the end date (balance not reset at slider start); investment
      # and volume use the [start, end] range. range_label drives the tooltip.
      plot_df <- rivals_buying_power_values(
        pressroom_df = pressroom_df,
        teams = teams,
        metric = metric,
        start_date = start_date,
        end_date = end_date,
        initial_budget = initial
      )

      if (metric == "cash") {
        x_title <- "Transfer-only balance estimate (EUR)"
        tooltip_label <- "Transfer-only estimate; excludes rewards and adjustments"
      } else if (metric == "investment") {
        x_title <- "Squad Purchases (EUR)"
        tooltip_label <- "Squad Purchases"
      } else {
        x_title <- "Transaction Volume (EUR)"
        tooltip_label <- "Transaction Volume"
      }

      plot_df <- plot_df %>% dplyr::arrange(value)

      colors <- ifelse(plot_df$value >= 0, "#10b981", "#ef4444")
      line_colors <- ifelse(plot_df$value >= 0, "#059669", "#b91c1c")

      plotly::plot_ly(
        data = plot_df,
        x = ~value,
        y = ~reorder(team, value),
        type = "bar",
        orientation = "h",
        marker = list(color = colors, line = list(color = line_colors, width = 1)),
        hoverinfo = "text", meta = list(fm_hover = paste0("rival_", metric)),
        text = ~paste0("<b>", team, "</b><br>", tooltip_label, ": ", format_table_currency(value), "<br><i>", range_label, "</i>")
      ) %>%
        fm_plot_layout(
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)",
          xaxis = list(title = x_title, gridcolor = "#f1f5f9", zeroline = metric == "cash", zerolinecolor = "#cbd5e1"),
          yaxis = list(title = "", gridcolor = "#f1f5f9", zeroline = FALSE),
          margin = list(l = 120, r = 20, t = 10, b = 40)
        )
    })

    # Render Scouted Rival Details (or empty state prompt if no selection)
    output$scouted_rival_details_ui <- renderUI({
      req(is_module_active() == TRUE)
      rival_id <- selected_rival_team_id()

      if (is.null(rival_id) || rival_id == "") {
        div(
          style = "text-align: center; padding: 40px 20px; background: var(--fm-surface); border: 2px dashed #cbd5e1; border-radius: 12px; margin-top: 20px; margin-bottom: 25px;",
          shiny::tags$i(class = "fa-solid fa-user-ninja", style = "font-size: 36px; color: var(--fm-muted); margin-bottom: 12px;"),
          h4(style = "font-weight: 700; color: var(--fm-text); margin: 0 0 6px 0;", fm_msg("ui.no_user_team_selected")),
          p(style = "color: var(--fm-muted); font-size: 14px; margin: 0;",
            icon("hand-pointer", style = "color: var(--fm-text); margin-right: 4px;"),
            fm_msg("ui.click_on_any_user_row_in_the_table")
          )
        )
      } else {
        tagList(
          h3(class="fm-selected-rival-title",icon("user"),
            textOutput(ns("selected_rival_name"), inline = TRUE)),
          uiOutput(ns("rival_financial_summary_box")),
          tabsetPanel(id = ns("rival_tabs"), type = "pills", selected = "history",
            tabPanel(title = fm_msg("rivals.finance_history"), value = "history", icon = icon("receipt"),
              checkboxInput(ns("tx_pivot_by_player"), fm_msg("ui.pivot_by_player_buy_sell_ledger"),
                value = isTRUE(isolate(input$tx_pivot_by_player))),
              h4(fm_msg("ui.financial_history")),
              reactable::reactableOutput(ns("rival_transactions_table")),
              div(class = "rivals-history-totals",
                uiOutput(ns("rival_transactions_tab_ui")),
                tags$details(
                  tags$summary(fm_msg("ui.income_and_expense_breakdown")),
                  uiOutput(ns("rival_history_breakdown"))
                )
              )
            ),
            tabPanel(title = fm_msg("squad.current"), value = "roster", icon = icon("users"),
              uiOutput(ns("rival_team_value_box")),
              players_table_UI(ns("rival_squad_table"), show_filters = FALSE)
            )
          )
        )
      }
    })

    output$selected_rival_name <- renderText({
      rival_id <- req(selected_rival_team_id())
      teams <- league_table_rows_RV()
      name <- teams$teamname[match(rival_id, as.character(teams$teamid))]
      if (length(name) == 1L && !is.na(name) && nzchar(name)) as.character(name) else "Selected user team"
    })

    # ---- Transaction History Reactives ----

    # One shared accounting ledger supplies both the summary and every cash row.
    # Selection and display never repeat the movements/pressroom HTTP requests.
    rival_moneymovements_raw_RV <- reactive({
      req(is_module_active() == TRUE, selected_rival_team_id())
      league_finances_RV()$cash_ledgers[[selected_rival_team_id()]] %||% data.frame()
    })

    rival_history_totals_RV <- reactive({
      ledger <- rival_moneymovements_raw_RV()
      list(
        balance = if (nrow(ledger)) tail(ledger$running_balance, 1L) else NA_real_,
        missing_amounts = any(ledger$included %in% TRUE & !is.finite(ledger$amount)),
        inflow = rivals_inflow_totals(ledger),
        outflow = rivals_outflow_totals(ledger)
      )
    })

    history_amount_row <- function(label, value) div(tags$dt(fm_known_message(label)), tags$dd(fm_msg("number.value", value = fm_money_arg(value))))

    output$rival_transactions_tab_ui <- renderUI({
      totals <- rival_history_totals_RV()
      tagList(
        tags$dl(class = "rivals-history-headline",
          history_amount_row("Balance", totals$balance),
          history_amount_row("Total income", totals$inflow$total),
          history_amount_row("Total expenses", totals$outflow$total)
        ),
        if (totals$missing_amounts)
          p(fm_msg("ui.some_movement_amounts_are_missing_balances_show_the"))
      )
    })

    output$rival_history_breakdown <- renderUI({
      totals <- rival_history_totals_RV()
      inflow <- totals$inflow
      outflow <- totals$outflow
      other_bonuses <- inflow$bonuses - inflow$points - inflow$ranking - inflow$mvp - inflow$dreamteam
      tagList(
        p(fm_msg("ui.balance_includes_starting_cash_transfers_and_paid_bonuses")),
        fluidRow(
          column(6,
            h5(fm_msg("ui.income")),
            tags$dl(class = "rivals-history-breakdown",
              history_amount_row("Starting cash", inflow$opening),
              history_amount_row("Player sales", inflow$sales),
              history_amount_row("Ordinary sales (identified)", inflow$market),
              history_amount_row("Clause sales (identified)", inflow$clauses),
              history_amount_row("Position bonuses", inflow$ranking),
              history_amount_row("MVP bonuses", inflow$mvp),
              history_amount_row("Best XI bonuses", inflow$dreamteam),
              history_amount_row("Point bonuses", inflow$points),
              if (is.finite(other_bonuses) && other_bonuses != 0) history_amount_row("Other recorded bonuses", other_bonuses),
              if (is.finite(inflow$other) && inflow$other != 0) history_amount_row("Other credits", inflow$other)
            ),
            p(fm_msg("ui.income_includes_starting_cash_player_sales_and_paid"),
              if (isTRUE(inflow$incomplete)) fm_msg("finance.incomplete_income"))
          ),
          column(6,
            h5(fm_msg("ui.expenses")),
            tags$dl(class = "rivals-history-breakdown",
              history_amount_row("Player purchases", outflow$purchases),
              history_amount_row("Ordinary purchases (identified)", outflow$market),
              history_amount_row("Clause purchases (identified)", outflow$clauses),
              if (is.finite(outflow$other) && outflow$other != 0) history_amount_row("Other debits", outflow$other)
            ),
            if (isTRUE(outflow$incomplete)) p(fm_msg("ui.some_amounts_are_missing_only_known_expenses_are"))
          )
        ),
        if (is.finite(inflow$unknown) && is.finite(outflow$unknown) && (inflow$unknown + outflow$unknown) > 0)
          p(fm_msg("finance.unknown_transfers", sales = fm_money_arg(inflow$unknown), buys = fm_money_arg(outflow$unknown))),
        p(strong(fm_msg("finance.net", amount = fm_money_arg(inflow$total - outflow$total))))
      )
    })

# Render Transaction Table
    output$rival_transactions_table <- reactable::renderReactable({
      if (isTRUE(input$tx_pivot_by_player)) {
        # Reuse the same matched trades as the profit card, including fees.
        ledger <- rivals_realized_trade_rows(rival_moneymovements_raw_RV())

        if (!is.null(ledger) && nrow(ledger) > 0) {
          player_cells <- ledger$PlayerCell
          ledger$PlayerCell <- NULL
          return(fm_reactable(
            ledger,
            compact = TRUE,
            striped = TRUE,
            highlight = TRUE,
            bordered = FALSE,
            defaultPageSize = 15,
            columns = list(
              Player = colDef(name = "Player", align = "left", minWidth = 140, html = TRUE,
                cell = function(value, index) player_cells[index], style = list(fontWeight = "600")),
              Bought_Price = colDef(
                name = "Bought Price",
                align = "right",
                cell = function(val, index) {
                  if(!is.finite(val))return("Unavailable")
                  d <- fm_format_datetime(rivals_parse_datetime(ledger$Buy_Date[index]))
                  title_text <- paste0("Date: ", d, "\nType: ", ledger$Buy_Type[index])
                  shiny::tags$span(
                    style = "color: var(--fm-danger); font-weight: 600;",
                    title = title_text,
                    format_table_currency(val)
                  )
                }
              ),
              Sold_Price = colDef(
                name = "Sold Price",
                align = "right",
                cell = function(val, index) {
                  if (!is.finite(val)) {
                    shiny::tags$span(style = "color: var(--fm-muted);", "-")
                  } else {
                    d <- fm_format_datetime(rivals_parse_datetime(ledger$Sell_Date[index]))
                    title_text <- paste0("Date: ", d, "\nType: ", ledger$Sell_Type[index])
                    shiny::tags$span(
                      style = "color: var(--fm-text); font-weight: 600;",
                      title = title_text,
                      format_table_currency(val)
                    )
                  }
                }
              ),
              Fees = colDef(name="Related fees",align="right",cell=function(value)if(is.finite(value))format_table_currency(value)else"—"),
              Net_PL = colDef(
                name = "Trading profit",
                align = "right",
                cell = function(val) {
                  if (is.na(val)) {
                    shiny::tags$span(style = "color: var(--fm-muted);", "-")
                  } else if (val > 0) {
                    shiny::tags$span(style = "color: var(--fm-text); font-weight: 700;", paste0("+", format_table_currency(val)))
                  } else if (val < 0) {
                    shiny::tags$span(style = "color: var(--fm-danger); font-weight: 700;", format_table_currency(val))
                  } else {
                    shiny::tags$span(style = "color: var(--fm-muted);", format_table_currency(val))
                  }
                }
              ),
              # Helper columns (pairing keys + raw dates/types) are hidden.
              PlayerID = colDef(show = FALSE),
              Buy_Date = colDef(show = FALSE),
              Buy_Type = colDef(show = FALSE),
              Sell_Date = colDef(show = FALSE),
              Sell_Type = colDef(show = FALSE)
            )
          ))
        }

        # No paired-ledger projection is available yet.
        return(fm_reactable(
          data.frame(Status = "No player transfer entries are available in the shared ledger."),
          columns = list(Status = colDef(name = "Pivot Status", align = "center")),
          compact = TRUE,
          bordered = FALSE
        ))
      }

      rivals_cash_history_widget(rival_moneymovements_raw_RV(),timezone=display_timezone())
    })

    # Nested table module server call
    selected_player_RV <- players_table_Server(
      id = "rival_squad_table",
      players_table_RV = rival_players_table_RV,
      user_teams_RV = user_teams_RV,
      login_token = login_token,
      championship_id = championship_id,
      user_team_id = user_team_id, # Actions execute on the logged-in team only.
      is_module_active = rival_roster_active,
      show_filters = FALSE,
      refresh_trigger = refresh_trigger
    )
    
    return(selected_player_RV)
  })
}
# Restricted account histories can be supplemented with observed pressroom
# transfers, but never with fabricated budget, reward, date or balance records.
rivals_observed_transfers <- function(pressroom_df, rival_id) {
  empty <- data.frame(id=character(),concept=character(),type=character(),category=character(),
                      money=numeric(),date=character(),running_balance=numeric(),
                      timestamp=as.POSIXct(character()),batch_key=character(),is_batch_header=logical(),batch_final_balance=numeric())
  if (!is.data.frame(pressroom_df) || !nrow(pressroom_df) || length(rival_id)!=1L || is.na(rival_id) || !nzchar(rival_id)) return(empty)
  required <- c("buyer_team_id","seller_team_id","created","price")
  if (!all(required %in% names(pressroom_df))) return(empty)
  buyer <- as.character(pressroom_df$buyer_team_id)
  seller <- as.character(pressroom_df$seller_team_id)
  involved <- (!is.na(buyer) & buyer == rival_id) | (!is.na(seller) & seller == rival_id)
  rows <- pressroom_df[involved,,drop=FALSE]
  if (!nrow(rows)) return(empty)
  if ("id" %in% names(rows)) {
    ids <- as.character(rows$id)
    known <- !is.na(ids) & nzchar(ids)
    rows <- rows[!(known & duplicated(ids)),,drop=FALSE]
  }
  timestamps <- rivals_parse_datetime(rows$created)
  amounts <- suppressWarnings(as.numeric(rows$price))
  usable <- !is.na(timestamps) & is.finite(amounts) & amounts >= 0
  rows <- rows[usable,,drop=FALSE]; timestamps <- timestamps[usable]; amounts <- amounts[usable]
  if (!nrow(rows)) return(empty)
  buying <- !is.na(rows$buyer_team_id) & as.character(rows$buyer_team_id)==rival_id
  names <- if ("player_name"%in%names(rows)) as.character(rows$player_name) else rep("Player",nrow(rows))
  names[is.na(names) | !nzchar(names)] <- "Player"
  ids <- if ("id"%in%names(rows)) as.character(rows$id) else rep(NA_character_,nrow(rows))
  result <- data.frame(id=ids,concept=paste0(names,ifelse(buying," (Purchased)"," (Sold)")),
    type=ifelse(buying,"buy","sell"),category="market",money=ifelse(buying,-amounts,amounts),
    date=as.character(rows$created),running_balance=NA_real_,timestamp=timestamps,
    batch_key=format(timestamps,"%Y-%m-%d %H:%M"),is_batch_header=TRUE,batch_final_balance=NA_real_,stringsAsFactors=FALSE)
  result[order(result$timestamp,decreasing=TRUE),,drop=FALSE]
}
