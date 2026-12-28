# app/logic/geocode_cache.R
#
# Geocoded places (place string -> coordinates) kept inside the loaded
# database, so they travel with it through Export and a colleague opening the
# same file maps it without looking anything up again. Whether the user agreed
# to have places looked up online without being asked each time is kept outside
# the database, per installation.

box::use(
  DBI[dbDisconnect, dbExecute, dbExistsTable, dbGetQuery, dbWithTransaction],
  jsonlite[read_json],
  openssl[sha256],
)
box::use(
  app / logic / db_connect[connect],
  app / logic / db_sources[db_uuid],
  app / logic / dialog_memory[config_dir, write_config],
  app / logic / logging[or_log],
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
    error = or_log("Reading the geocode cache", .empty())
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
    error = or_log("Writing the geocode cache", FALSE)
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
    error = or_log("Emptying the geocode cache", FALSE)
  )
}

# Consent to online lookups is given by a person at a computer, not by a file:
# it is kept in the config folder of this installation, never in the database,
# where it would travel to the next lab.
CONSENT_FILE <- "geocode-consent.json"

.consent_path <- function() {
  dir <- config_dir()
  if (is.na(dir)) NA_character_ else file.path(dir, CONSENT_FILE)
}

# The databases consent was given for: a list of times, named by .consent_key().
.read_consents <- function() {
  path <- .consent_path()
  if (is.na(path) || !file.exists(path)) {
    return(list())
  }
  data <- tryCatch(
    read_json(path),
    error = or_log("Reading the geocoding consent"),
    warning = function(w) NULL
  )
  got <- if (is.list(data)) data$databases
  if (is.list(got)) got else list()
}

# One database at one place: another file saved over it, or a copy of it
# elsewhere, is asked about again.
.consent_key <- function(db_path) {
  con <- connect(db_path)
  on.exit(dbDisconnect(con), add = TRUE)
  uuid <- db_uuid(con)
  # Two databases without one could not be told apart: ask each time.
  if (is.na(uuid)) stop("The database has no uuid.")
  as.character(sha256(paste(uuid, normalizePath(db_path, winslash = "/"))))
}

#' Whether This Installation Can Remember Consent
#'
#' @return `FALSE` where no per-user config folder is used (a shared server).
#' @export
can_store_consent <- function() !is.na(.consent_path())

#' Whether Places May Be Looked Up Online Without Asking
#'
#' @param db_path Character path to the SQLite database file, or `NULL`.
#' @return `TRUE` when consent was stored on this installation for this
#'   database; `FALSE` otherwise, whatever the database itself says.
#' @export
read_geocode_consent <- function(db_path) {
  if (!.usable(db_path)) {
    return(FALSE)
  }
  tryCatch(
    !is.null(.read_consents()[[.consent_key(db_path)]]),
    error = or_log("Reading the geocoding consent", FALSE)
  )
}

#' Record or Revoke Consent to Online Lookups
#'
#' @param db_path Character path to the SQLite database file.
#' @param consent `TRUE` to stop asking before lookups for this database, `FALSE` to ask again.
#' @return `TRUE` when the new state is stored, `FALSE` when it could not be written.
#' @export
write_geocode_consent <- function(db_path, consent = TRUE) {
  if (!.usable(db_path) || !can_store_consent()) {
    return(FALSE)
  }
  tryCatch(
    {
      given <- .read_consents()
      given[[.consent_key(db_path)]] <- if (isTRUE(consent)) {
        format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      }
      write_config(list(version = 1L, databases = given), .consent_path())
    },
    error = or_log("Storing the geocoding consent", FALSE)
  )
}
