# A stand-in Nominatim server for tests that must prove whether a place was sent.
#
# It runs in a child R process (the geocoder's requests block this one) on a free local port,
# answers every search with one hit in Berlin and logs each search's query string. Pointing
# PHYLOTRACE_NOMINATIM_URL (read by config.yml) at it routes the app's own requests there,
# so a test counts what really left the geocoder rather than what a mock was handed.

box::use(
  curl[curl_fetch_memory],
  httpuv[randomPort],
  processx[process],
  withr[defer],
)

STUB_SCRIPT <- '
args <- commandArgs(TRUE)
log <- args[1]
httpuv::runServer("127.0.0.1", as.integer(args[2]), list(call = function(req) {
  if (identical(req$PATH_INFO, "/search")) {
    cat(sub("^[?]", "", req$QUERY_STRING), "\\n", file = log, append = TRUE, sep = "")
  }
  list(
    status = 200L,
    headers = list("Content-Type" = "application/json"),
    body = "[{\\"lat\\":\\"52.52\\",\\"lon\\":\\"13.40\\"}]"
  )
}))
'

#' Start a stand-in Nominatim server for the calling test.
#'
#' @return List with `url` (its root) and `requests()` (the query strings of the searches it
#'   received so far). Stopped when the calling test ends.
nominatim_stub <- function(env = parent.frame()) {
  log <- tempfile(fileext = ".log")
  file.create(log)
  port <- randomPort()
  proc <- process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", STUB_SCRIPT, log, port),
    stdout = NULL,
    stderr = NULL
  )
  defer(proc$kill(), envir = env)
  url <- sprintf("http://127.0.0.1:%d", port)
  ready <- FALSE
  for (i in 1:100) {
    ready <- tryCatch(
      {
        curl_fetch_memory(paste0(url, "/ready"))
        TRUE
      },
      error = function(e) FALSE
    )
    if (ready) {
      break
    }
    Sys.sleep(0.1)
  }
  if (!ready) {
    stop("the stand-in Nominatim server did not start")
  }
  list(
    url = url,
    requests = function() readLines(log, warn = FALSE)
  )
}
