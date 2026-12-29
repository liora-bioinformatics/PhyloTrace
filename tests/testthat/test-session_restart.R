box::use(
  testthat[expect_false, expect_identical, expect_null, expect_true, test_that],
)
box::use(
  app / logic / mst_plot,
  app / logic / session_restart,
)

impl <- attr(session_restart, "namespace")
state <- impl$.state

# Puts the process-level state back to "no session yet", so each test starts
# from the state a freshly launched app is in.
fresh_state <- function() {
  state$active <- 0L
  state$epoch <- 0L
  state$notice <- NULL
  state$tab <- NULL
  state$open_db <- NULL
  state$open_tab <- NULL
  state$stopped <- FALSE
}

# A stand-in for later::later() that queues instead of scheduling; run_due()
# runs what is queued, as one turn of the event loop would.
recorder <- function() {
  queue <- list()
  list(
    schedule = function(fn, delay) {
      queue[[length(queue) + 1L]] <<- list(fn = fn, delay = delay)
    },
    run_due = function() {
      due <- queue
      queue <<- list()
      for (call in due) call$fn()
      length(due)
    },
    calls = function() queue
  )
}

# Runs the countdown for `seconds` one-second steps.
tick <- function(rec, seconds) {
  for (i in seq_len(seconds)) rec$run_due()
}

test_that("closing the window stops the app after the grace period", {
  fresh_state()
  stopped <- FALSE
  rec <- recorder()
  session_restart$begin_session()
  session_restart$end_session(
    stop = function() stopped <<- TRUE,
    schedule = rec$schedule
  )
  expect_false(stopped)
  # The first turn runs the purge and the first step; then one step a second.
  tick(rec, impl$RESTART_TIMEOUT_S - 1)
  expect_false(stopped)
  tick(rec, 1)
  expect_true(stopped)
  expect_identical(length(rec$calls()), 0L)
})

test_that("a page that reconnects in time keeps the app running", {
  # A restart, or a page reloading itself after the machine slept (PB-86).
  fresh_state()
  stopped <- FALSE
  rec <- recorder()
  session_restart$begin_session()
  session_restart$end_session(
    stop = function() stopped <<- TRUE,
    schedule = rec$schedule
  )
  tick(rec, 10)
  session_restart$begin_session()
  tick(rec, impl$RESTART_TIMEOUT_S + 1)
  expect_false(stopped)
  expect_identical(length(rec$calls()), 0L)
})

test_that("an app that has stopped does not stop the next one in the same R", {
  # Stopped from the console while its page is open, or while the countdown of
  # a closed one is running, and started again within the grace period.
  for (page_first in c(FALSE, TRUE)) {
    fresh_state()
    stopped <- FALSE
    app_stops <- NULL
    rec <- recorder()
    end <- function() {
      session_restart$end_session(
        stop = function() stopped <<- TRUE,
        schedule = rec$schedule
      )
    }
    session_restart$begin_session(on_app_stop = function(f) app_stops <<- f)
    if (page_first) {
      end()
      tick(rec, 5)
      app_stops()
    } else {
      app_stops()
      end()
    }
    tick(rec, impl$RESTART_TIMEOUT_S + 1)
    expect_false(stopped)
    expect_identical(length(rec$calls()), 0L)
  }
})

test_that("the launcher can lengthen the grace period, nonsense is ignored", {
  fresh_state()
  stopped <- FALSE
  rec <- recorder()
  withr::local_envvar(PHYLOTRACE_RESTART_TIMEOUT = "40")
  session_restart$begin_session()
  session_restart$end_session(
    stop = function() stopped <<- TRUE,
    schedule = rec$schedule
  )
  tick(rec, 39)
  expect_false(stopped)
  tick(rec, 1)
  expect_true(stopped)
  for (bad in c("", "abc", "-1")) {
    withr::local_envvar(PHYLOTRACE_RESTART_TIMEOUT = bad)
    expect_identical(impl$restart_timeout(), impl$RESTART_TIMEOUT_S)
  }
})

test_that("the new session starting first never starts a countdown", {
  fresh_state()
  stopped <- FALSE
  rec <- recorder()
  session_restart$begin_session()
  session_restart$begin_session()
  session_restart$end_session(
    stop = function() stopped <<- TRUE,
    schedule = rec$schedule
  )
  expect_false(stopped)
  expect_identical(length(rec$calls()), 0L)
})

test_that("each step of the countdown is one second", {
  # One long timer would fall due during a standby and fire on waking, before
  # the page could reconnect; short steps lose at most one step to the sleep.
  fresh_state()
  rec <- recorder()
  session_restart$begin_session()
  session_restart$end_session(stop = function() NULL, schedule = rec$schedule)
  expect_identical(rec$calls()[[2]]$delay, 1)
  tick(rec, 1)
  expect_identical(rec$calls()[[1]]$delay, 1)
})

test_that("a later disconnect restarts the countdown in full", {
  fresh_state()
  stopped <- FALSE
  rec <- recorder()
  session_restart$begin_session()
  session_restart$end_session(
    stop = function() stopped <<- TRUE,
    schedule = rec$schedule
  )
  tick(rec, 20)
  # Reconnects and drops again before the old countdown's next step runs.
  session_restart$begin_session()
  session_restart$end_session(
    stop = function() stopped <<- TRUE,
    schedule = rec$schedule
  )
  tick(rec, 20)
  expect_false(stopped)
  tick(rec, impl$RESTART_TIMEOUT_S)
  expect_true(stopped)
})

test_that("the end of the last session purges process state", {
  fresh_state()
  rec <- recorder()
  session_restart$begin_session()
  session_restart$end_session(stop = function() NULL, schedule = rec$schedule)
  expect_identical(rec$calls()[[1]]$fn, session_restart$purge_process_state)
})

test_that("the notice left by a restart reaches the next session only", {
  fresh_state()
  state$notice <- "notice"
  expect_identical(session_restart$begin_session(), "notice")
  expect_null(session_restart$begin_session())
})

test_that("the tab a restart asks for is handed to the next session only", {
  fresh_state()
  state$tab <- "db_wizard_panel"
  expect_identical(session_restart$take_start_tab(), "db_wizard_panel")
  expect_null(session_restart$take_start_tab())
})

test_that("a dropped session's database is handed to the next session once", {
  fresh_state()
  db <- tempfile(fileext = ".db")
  file.create(db)
  on.exit(unlink(db))
  session_restart$begin_session()
  session_restart$remember_open_db(db)
  session_restart$remember_open_tab("visualization_panel")
  # Standby: the old session ends, the reloaded page opens the next one.
  session_restart$end_session(stop = function() NULL, schedule = function(...) NULL)
  session_restart$begin_session()
  expect_identical(
    session_restart$take_open_db(),
    list(path = db, tab = "visualization_panel")
  )
  expect_null(session_restart$take_open_db())
})

test_that("a database that was not reopened goes to the next session, a few times", {
  fresh_state()
  db <- tempfile(fileext = ".db")
  file.create(db)
  on.exit(unlink(db))
  session_restart$begin_session()
  session_restart$remember_open_db(db)
  session_restart$remember_open_tab("typing_panel")
  handed <- 0L
  while (!is.null(open <- session_restart$take_open_db()) && handed < 20L) {
    expect_identical(open, list(path = db, tab = "typing_panel"))
    handed <- handed + 1L
    session_restart$return_open_db(open)
  }
  expect_identical(handed, 5L)
  # Loading a database starts the count again.
  session_restart$remember_open_db(db)
  session_restart$return_open_db(session_restart$take_open_db())
  expect_identical(session_restart$take_open_db()$path, db)
})

test_that("work left for a later tick is dropped with its session", {
  ran <- 0L
  session <- shiny::MockShinySession$new()
  value <- shiny::reactiveVal(1L)
  session_restart$later_in_session(session, function() ran <<- ran + value())
  later::run_now()
  expect_identical(ran, 1L)
  session_restart$later_in_session(session, function() ran <<- ran + value())
  session$close()
  later::run_now()
  expect_identical(ran, 1L)
})

test_that("a database closed on purpose is never reopened", {
  # Every deliberate exit goes through restart_session(): closing the database,
  # a failed load, the file vanishing, leaving a damaged database.
  fresh_state()
  db <- tempfile(fileext = ".db")
  file.create(db)
  on.exit(unlink(db))
  session_restart$begin_session()
  session_restart$remember_open_db(db)
  shiny::withReactiveDomain(
    shiny::MockShinySession$new(),
    session_restart$restart_session()
  )
  session_restart$end_session(stop = function() NULL, schedule = function(...) NULL)
  session_restart$begin_session()
  expect_null(session_restart$take_open_db())
})

test_that("a database file that is gone is not handed over", {
  fresh_state()
  session_restart$begin_session()
  session_restart$remember_open_db(tempfile(fileext = ".db"))
  expect_null(session_restart$take_open_db())
  expect_null(state$open_db)
})

test_that("a second window does not open the database of the first", {
  fresh_state()
  db <- tempfile(fileext = ".db")
  file.create(db)
  on.exit(unlink(db))
  session_restart$begin_session()
  session_restart$remember_open_db(db)
  session_restart$begin_session()
  expect_null(session_restart$take_open_db())
  # Still there for the first window, should its connection drop.
  expect_identical(state$open_db, db)
})

test_that("loading a database starts without a remembered tab", {
  fresh_state()
  session_restart$remember_open_tab("typing_panel")
  session_restart$remember_open_db("a.db")
  expect_null(state$open_tab)
})

test_that("purging empties the MST layout cache", {
  cache <- attr(mst_plot, "namespace")$.layout_cache
  assign("key", 1, envir = cache)
  cache$.order <- "key"
  session_restart$purge_process_state()
  expect_identical(length(ls(cache, all.names = TRUE)), 0L)
})
