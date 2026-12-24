# tests/testthat/test-geocoder.R

box::use(
  testthat[
    expect_equal,
    expect_false,
    expect_identical,
    expect_length,
    expect_match,
    expect_true,
    test_that,
  ],
  withr[local_envvar],
)
box::use(
  app / logic / geocoder,
  app / logic / urls[proxy_for],
)

impl <- attr(geocoder, "namespace")

# A lookup answering from a queue of outcomes, recording each place it was asked for.
scripted_lookup <- function(outcomes) {
  calls <- character(0)
  fn <- function(place) {
    calls <<- c(calls, place)
    out <- outcomes[[min(length(calls), length(outcomes))]]
    if (identical(out, "found")) {
      return(impl$lookup_result("found", 1, 2))
    }
    if (is.list(out)) {
      return(out)
    }
    impl$lookup_result(out, message = out)
  }
  list(fn = fn, calls = function() calls)
}

no_wait <- function(s) NULL

test_that("every place is looked up when the service answers", {
  look <- scripted_lookup(list("found", "not_found", "found"))
  res <- geocoder$geocode_places(c("a", "b", "c"), lookup = look$fn, wait = no_wait)
  expect_identical(look$calls(), c("a", "b", "c"))
  expect_equal(res$latitude, c(1, NA, 1))
  expect_identical(res$stopped, "")
})

test_that("no connection stops the run after one retry", {
  look <- scripted_lookup(list("network"))
  res <- geocoder$geocode_places(letters, lookup = look$fn, wait = no_wait)
  expect_identical(look$calls(), c("a", "a"))
  expect_identical(res$stopped, "offline")
  expect_true(all(is.na(res$latitude)))
})

test_that("a connection dropping mid-run is reported as lost, keeping earlier results", {
  look <- scripted_lookup(list("found", "network"))
  res <- geocoder$geocode_places(c("a", "b", "c"), lookup = look$fn, wait = no_wait)
  expect_identical(look$calls(), c("a", "b", "b"))
  expect_identical(res$stopped, "connection_lost")
  expect_equal(res$latitude, c(1, NA, NA))
})

test_that("a passing failure is retried once and the run goes on", {
  look <- scripted_lookup(list("network", "found", "found"))
  res <- geocoder$geocode_places(c("a", "b"), lookup = look$fn, wait = no_wait)
  expect_identical(look$calls(), c("a", "a", "b"))
  expect_identical(res$stopped, "")
  expect_equal(res$latitude, c(1, 1))
})

test_that("a refusal stops the run without a retry", {
  look <- scripted_lookup(list("blocked"))
  res <- geocoder$geocode_places(c("a", "b"), lookup = look$fn, wait = no_wait)
  expect_identical(look$calls(), "a")
  expect_identical(res$stopped, "blocked")
})

test_that("rate limiting honours a short Retry-After and gives up on a long one", {
  waited <- numeric(0)
  record <- function(s) waited <<- c(waited, s)
  short <- impl$lookup_result("rate_limited", retry_after = 7)
  look <- scripted_lookup(list(short, "found", "found"))
  res <- geocoder$geocode_places(c("a", "b"), lookup = look$fn, wait = record)
  expect_identical(res$stopped, "")
  expect_true(7 %in% waited)

  long <- impl$lookup_result("rate_limited", retry_after = 3600)
  look <- scripted_lookup(list(long))
  res <- geocoder$geocode_places(c("a", "b"), lookup = look$fn, wait = no_wait)
  expect_identical(look$calls(), "a")
  expect_identical(res$stopped, "rate_limited")
})

test_that("requests are spaced at least the minimum interval apart", {
  waited <- numeric(0)
  record <- function(s) waited <<- c(waited, s)
  look <- scripted_lookup(list("found"))
  geocoder$geocode_places(c("a", "b", "c"), lookup = look$fn, wait = record)
  expect_identical(length(waited), 2L)
  expect_true(all(waited > 0 & waited <= impl$MIN_INTERVAL_S))
})

test_that("an unreachable host is classified as a network failure, quickly", {
  started <- Sys.time()
  # Port 9 (discard) has no listener on a test machine: the connection is refused at once.
  res <- geocoder$nominatim_lookup("Berlin", timeout_s = 2, url = "http://127.0.0.1:9/search")
  expect_identical(res$outcome, "network")
  expect_true(as.numeric(difftime(Sys.time(), started, units = "secs")) < 5)
})

test_that("each stop reason has an explanation for the user", {
  reasons <- c("offline", "connection_lost", "rate_limited", "blocked", "unavailable")
  for (reason in reasons) {
    expect_match(geocoder$geocode_stop_text(reason, "nominatim.example.org"), "location service", ignore.case = TRUE)
  }
  expect_match(geocoder$geocode_stop_text("declined"), "Generate again")
  expect_match(geocoder$geocode_stop_text("disabled"), "switched off")
  expect_match(geocoder$geocode_stop_text("offline", "geo.lab.example"), "geo.lab.example")
  expect_identical(geocoder$geocode_stop_text(""), "")
})

# --- online lookup settings --------------------------------------------------

# A config.yml reader answering from a list.
config_from <- function(values) {
  function(key) values[[key]]
}

# A fetch recording each URL it is asked for, answering with one hit.
recording_fetch <- function() {
  urls <- character(0)
  fn <- function(url, handle) {
    urls <<- c(urls, url)
    list(status_code = 200L, headers = raw(0), content = charToRaw('[{"lat":"1","lon":"2"}]'))
  }
  list(fn = fn, urls = function() urls)
}

test_that("the lookup is on, against OpenStreetMap's server, unless config.yml says otherwise", {
  s <- geocoder$geocoder_settings(config_from(list()))
  expect_true(s$online)
  expect_identical(s$url, "https://nominatim.openstreetmap.org")
  expect_identical(s$host, "nominatim.openstreetmap.org")
  expect_false(s$custom)

  for (off in list(FALSE, "false", "no", "off", "0")) {
    expect_false(geocoder$geocoder_settings(config_from(list(geocoder_online = off)))$online)
  }
  failing <- function(key) stop("no config.yml")
  expect_true(geocoder$geocoder_settings(failing)$online)
})

test_that("a custom Nominatim server is read without its trailing path", {
  lab <- config_from(list(nominatim_url = "https://geo.lab.example/search/"))
  s <- geocoder$geocoder_settings(lab)
  expect_identical(s$url, "https://geo.lab.example")
  expect_identical(s$host, "geo.lab.example")
  expect_true(s$custom)
  # Not a web address: OpenStreetMap's server is kept.
  s <- geocoder$geocoder_settings(config_from(list(nominatim_url = "geo.lab.example")))
  expect_false(s$custom)
})

test_that("config.yml's environment variables reach the settings", {
  local_envvar(
    PHYLOTRACE_GEOCODER_ONLINE = "false",
    PHYLOTRACE_NOMINATIM_URL = "https://geo.lab.example"
  )
  s <- geocoder$geocoder_settings()
  expect_false(s$online)
  expect_identical(s$url, "https://geo.lab.example")
})

test_that("with the lookup switched off no request is made", {
  fetch <- recording_fetch()
  off <- geocoder$geocoder_settings(config_from(list(geocoder_online = "false")))
  res <- geocoder$nominatim_lookup("Berlin, Germany", settings = off, fetch = fetch$fn)
  expect_identical(res$outcome, "disabled")
  expect_length(fetch$urls(), 0L)

  # A run stops at the first place, without a retry.
  calls <- 0L
  lookup <- function(place) {
    calls <<- calls + 1L
    geocoder$nominatim_lookup(place, settings = off, fetch = fetch$fn)
  }
  res <- geocoder$geocode_places(c("a", "b"), lookup = lookup, wait = no_wait)
  expect_identical(calls, 1L)
  expect_identical(res$stopped, "disabled")
  expect_length(fetch$urls(), 0L)
})

test_that("requests go to the configured server", {
  fetch <- recording_fetch()
  lab <- geocoder$geocoder_settings(config_from(list(nominatim_url = "https://geo.lab.example")))
  res <- geocoder$nominatim_lookup("Berlin, Germany", settings = lab, fetch = fetch$fn)
  expect_identical(res$outcome, "found")
  expect_identical(
    fetch$urls(),
    "https://geo.lab.example/search?format=jsonv2&limit=1&q=Berlin%2C%20Germany"
  )
})

test_that("the configured server is asked end to end", {
  stub <- nominatim_stub()
  local_envvar(PHYLOTRACE_NOMINATIM_URL = stub$url, PHYLOTRACE_GEOCODER_ONLINE = "true")
  res <- geocoder$nominatim_lookup("Berlin, Germany")
  expect_identical(res$outcome, "found")
  expect_identical(stub$requests(), "format=jsonv2&limit=1&q=Berlin%2C%20Germany")
})

test_that("the system proxy is used unless a proxy variable is set, and asked once per host", {
  local_envvar(https_proxy = "", HTTPS_PROXY = "", http_proxy = "", HTTP_PROXY = "",
               all_proxy = "", ALL_PROXY = "")
  asked <- 0L
  system <- function(url) {
    asked <<- asked + 1L
    "proxy.example:8080"
  }
  expect_identical(proxy_for("https://a.example/x", system), "proxy.example:8080")
  expect_identical(proxy_for("https://a.example/y", system), "proxy.example:8080")
  expect_identical(asked, 1L)
  expect_identical(proxy_for("https://b.example", function(url) "DIRECT"), NULL)
  expect_identical(proxy_for("https://c.example", function(url) stop("no WinHTTP")), NULL)
  expect_identical(proxy_for("https://d.example", NULL), NULL)
  local_envvar(HTTPS_PROXY = "http://set.example:3128")
  expect_identical(proxy_for("https://e.example", system), NULL)
})
