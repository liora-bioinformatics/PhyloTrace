# app/logic/geocode_cache.R
#
# Geocoded places (place string -> coordinates) kept inside the loaded
# database, so they travel with it through Export and a colleague opening the
# same file maps it without looking anything up again. The database also keeps
# whether its user agreed to have places looked up online without being asked
# each time; that consent stays with the file it was given for and is not
# carried into exports (app/logic/db_export.R copies named settings only).

box::use(
  DBI[dbDisconnect, dbExecute, dbExistsTable, dbGetQuery, dbWithTransaction],
)
box::use(
  app / logic / db_connect[connect],
)

#' Name of the Geocode Cache Table
#' @export
GEOCODE_TABLE <- "phylotrace_geocodes"

.DDL <- "CREATE TABLE IF NOT EXISTS phylotrace_geocodes (
  place TEXT PRIMARY KEY,
  latitude REAL NOT NULL,
  longitude REAL NOT NULL
)"

# The cache's columns with no rows.
.empty <- function() {
  data.frame(
    place = character(0),
    latitude = numeric(0),
    longitude = numeric(0),
    stringsAsFactors = FALSE
  )
}

# Whether `db_path` names a database file that can be opened.
.usable <- function(db_path) {
  is.character(db_path) && length(db_path) == 1L && !is.na(db_path) &&
    file.exists(db_path)
}

#' Place Strings of Isolates
#'
#' Joins postcode/city/state/country (most specific first) into one string per
#' isolate, so Nominatim resolves each to the finest available point; the
#' postcode leads its city ("10115 Berlin, Berlin, Germany"), as addresses write
#' it. The one definition of the cache's keys: the lookup, the count announced
#' before it and the export all have to agree on them.
#'
#' @param meta Data frame of isolate metadata.
#' @param postcode Logical. `FALSE` gives the coarser string the map retries
#'   with.
#' @return Character vector, `""` for an isolate without a place.
#' @export
build_place_strings <- function(meta, postcode = TRUE) {
  col <- function(name) {
    v <- if (name %in% names(meta)) {
      meta[[name]]
    } else {
      rep(NA_character_, nrow(meta))
    }
    v <- trimws(as.character(v))
    v[is.na(v)] <- ""
    v
  }
  city <- col("geo_loc_name_city")
  if (postcode) {
    city <- trimws(paste(col("geo_loc_name_postal_code"), city))
  }
  country <- col("geo_loc_name_country")
  # A state alone is a guess for the geocoder: "WA" comes back as Western
  # Australia, "IL" as Israel. Without a country it is left out, and
  # build_map_coords() reports the isolates it leaves with no place.
  state <- ifelse(nzchar(country), col("geo_loc_name_state_province"), "")
  vapply(
    seq_len(nrow(meta)),
    function(i) {
      parts <- c(city[i], state[i], country[i])
      paste(parts[nzchar(parts)], collapse = ", ")
    },
    character(1)
  )
}

#' Read the Geocode Cache
#'
#' @param db_path Character path to the SQLite database file, or `NULL`.
#' @return Data frame with `place`, `latitude` and `longitude`; empty when there
#'   is no database, no table yet, or it cannot be read.
#' @export
read_geocodes <- function(db_path) {
  if (!.usable(db_path)) {
    return(.empty())
  }
  tryCatch(
    {
      con <- connect(db_path)
      on.exit(dbDisconnect(con), add = TRUE)
      if (!dbExistsTable(con, GEOCODE_TABLE)) {
        return(.empty())
      }
      dbGetQuery(con, "SELECT place, latitude, longitude FROM phylotrace_geocodes")
    },
    error = function(e) .empty()
  )
}

#' Add Places to the Geocode Cache
#'
#' Best effort: a database that cannot be written (read-only, locked) only
#' loses the speed-up, so a failure is ignored.
#'
#' @param db_path Character path to the SQLite database file, or `NULL`.
#' @param df Data frame with `place`, `latitude` and `longitude`. Rows without
#'   coordinates are skipped; a place already cached is replaced.
#' @return `TRUE` when the rows were written, invisibly.
#' @export
write_geocodes <- function(db_path, df) {
  keep <- !is.na(df$place) & nzchar(df$place) & !is.na(df$latitude) & !is.na(df$longitude)
  df <- df[keep, , drop = FALSE]
  if (!.usable(db_path) || !nrow(df)) {
    return(invisible(FALSE))
  }
  ok <- tryCatch(
    {
      con <- connect(db_path)
      on.exit(dbDisconnect(con), add = TRUE)
      dbWithTransaction(con, {
        dbExecute(con, .DDL)
        dbExecute(
          con,
          "INSERT OR REPLACE INTO phylotrace_geocodes (place, latitude, longitude)
             VALUES (?, ?, ?)",
          params = list(df$place, df$latitude, df$longitude)
        )
      })
      TRUE
    },
    error = function(e) FALSE
  )
  invisible(ok)
}

#' Empty the Geocode Cache
#'
#' Every place is looked up afresh on the next map generation, e.g. after one
#' was resolved to the wrong spot.
#'
#' @param db_path Character path to the SQLite database file.
#' @return `TRUE` when the cache is empty afterwards.
#' @export
clear_geocodes <- function(db_path) {
  if (!.usable(db_path)) {
    return(FALSE)
  }
  tryCatch(
    {
      con <- connect(db_path)
      on.exit(dbDisconnect(con), add = TRUE)
      if (dbExistsTable(con, GEOCODE_TABLE)) {
        dbExecute(con, "DELETE FROM phylotrace_geocodes")
      }
      TRUE
    },
    error = function(e) FALSE
  )
}

#' Settings Key of the Online Lookup Consent
#'
#' @description Key in the database's `phylotrace_meta` table; its value is the time consent
#'   was given (ISO 8601, UTC).
#' @export
GEOCODE_CONSENT_KEY <- "geocode_online_consent"

#' Whether Places May Be Looked Up Online Without Asking
#'
#' @param db_path Character path to the SQLite database file, or `NULL`.
#' @return `TRUE` when the database records consent; `FALSE` when it does not, or there is no
#'   database or it cannot be read.
#' @export
read_geocode_consent <- function(db_path) {
  if (!.usable(db_path)) {
    return(FALSE)
  }
  tryCatch(
    {
      con <- connect(db_path)
      on.exit(dbDisconnect(con), add = TRUE)
      if (!dbExistsTable(con, "phylotrace_meta")) {
        return(FALSE)
      }
      got <- dbGetQuery(
        con,
        "SELECT value FROM phylotrace_meta WHERE key = ?",
        params = list(GEOCODE_CONSENT_KEY)
      )
      nrow(got) > 0L && !is.na(got$value[1]) && nzchar(got$value[1])
    },
    error = function(e) FALSE
  )
}

#' Record or Revoke Consent to Online Lookups
#'
#' @param db_path Character path to the SQLite database file.
#' @param consent `TRUE` to stop asking before lookups for this database, `FALSE` to ask again.
#' @return `TRUE` when the database holds the new state, `FALSE` when it could not be written.
#' @export
write_geocode_consent <- function(db_path, consent = TRUE) {
  if (!.usable(db_path)) {
    return(FALSE)
  }
  tryCatch(
    {
      con <- connect(db_path)
      on.exit(dbDisconnect(con), add = TRUE)
      dbExecute(
        con,
        "CREATE TABLE IF NOT EXISTS phylotrace_meta (key TEXT PRIMARY KEY, value TEXT)"
      )
      if (isTRUE(consent)) {
        dbExecute(
          con,
          "INSERT OR REPLACE INTO phylotrace_meta (key, value) VALUES (?, ?)",
          params = list(
            GEOCODE_CONSENT_KEY,
            format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
          )
        )
      } else {
        dbExecute(
          con,
          "DELETE FROM phylotrace_meta WHERE key = ?",
          params = list(GEOCODE_CONSENT_KEY)
        )
      }
      TRUE
    },
    error = function(e) FALSE
  )
}
