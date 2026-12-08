# Run from the application root with Rscript --vanilla.
url <- Sys.getenv("REHEARSAL_REST_URL")
key <- Sys.getenv("REHEARSAL_SERVICE_JWT")
stopifnot(nzchar(url), nzchar(key))
Sys.setenv(supabase_project_url = url, supabase_secret_key = key)
suppressPackageStartupMessages(source("futmondo_functions.R"))
source("supabase_connector.R")
source("page_preferences.R")

await_response <- function(request) {
  result <- new.env()
  promises::then(request, function(value) result$value <- list(value),
    function(error) result$error <- conditionMessage(error))
  deadline <- Sys.time() + 15
  while (!length(ls(result)) && Sys.time() < deadline) later::run_now(0.05)
  if (!is.null(result$error)) stop(result$error)
  stopifnot(length(result$value) == 1L)
  result$value[[1]]
}

shiny::testServer(function(input, output, session) {}, {
  # Exercise a populated table without reading account records.
  clubs <- supabase_get("real_clubs", list(select = "id", limit = 1L))
  stopifnot(is.data.frame(clubs), nrow(clubs) == 1L)
  id <- paste0("rehearsal_", as.character(openssl::sha256(openssl::rand_bytes(16))))
  page <- function() await_response(fm_page_store(id, owner = session$token))
  stopifnot(is.null(page()))
  saved <- await_response(fm_page_store(id, "today", format(Sys.time(), "%FT%TZ", tz = "UTC"),
    owner = session$token))
  stopifnot(isTRUE(saved), is.null(page()))
})
cat("PASS Shiny table read, asynchronous preference write and rollback\n")
