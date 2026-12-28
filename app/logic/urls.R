# app/logic/urls.R
#
# Every external web address the app writes into its own code, and the remote services it
# draws basemaps from. Other modules import from here instead of spelling out a URL, so the
# link check (tests/testthat/test-external_links.R) covers each of them. Scheme providers keep
# their addresses together with their terms and citation in scheme_sources.R, and the scheme
# index and species metadata carry theirs as data.

box::use(
  curl[curl_escape, ie_get_proxy_for_url],
)

#' Website of PhyloTrace
#' @export
WEBSITE <- "https://liora-bioinformatics.com/phylotrace"

#' Privacy Policy of Liora Bioinformatics
#' @export
PRIVACY <- "https://liora-bioinformatics.com/privacy"

#' Source Code Repository
#' @export
GITHUB <- "https://github.com/liora-bioinformatics/PhyloTrace"

#' DOI of the PhyloTrace Release Archive
#' @export
DOI <- "https://doi.org/10.5281/zenodo.10996423"

#' Endpoint Receiving Issue Reports
#'
#' @description POST target of app/logic/issue_report.R (overridable via
#'   `PHYLOTRACE_REPORT_URL`).
#' @export
REPORT_ENDPOINT <- "https://reports.liora-bioinformatics.com/api/phylotrace-report"

#' Licence Text of PhyloTrace (GPL v3)
#' @export
GPL_LICENSE <- "https://www.gnu.org/licenses/gpl-3.0"

#' Basemaps Offered on the Map
#'
#' @description Display name to `leaflet.providers` name. Only providers that serve tiles
#'   without an API key: CARTO's basemaps stamp "API KEY REQUIRED" across every tile requested
#'   without one, so they are not offered.
#' @export
MAP_BASEMAPS <- c(
  "OpenStreetMap" = "OpenStreetMap",
  "OSM Humanitarian" = "OpenStreetMap.HOT",
  "OSM (German style)" = "OpenStreetMap.DE",
  "OpenTopoMap" = "OpenTopoMap",
  "Esri Satellite" = "Esri.WorldImagery",
  "Esri Topographic" = "Esri.WorldTopoMap",
  "Esri Streets" = "Esri.WorldStreetMap",
  "Esri NatGeo" = "Esri.NatGeoWorldMap",
  "Esri Gray Canvas" = "Esri.WorldGrayCanvas"
)

#' Copyright and Licence Page of OpenStreetMap
#'
#' @description Linked from the attribution of the standard OpenStreetMap basemap.
#' @export
OSM_COPYRIGHT <- "https://www.openstreetmap.org/copyright"

#' Label Tiles over the Choropleth
#'
#' @description Esri's labels-only reference layer for its gray canvas. It is not in
#'   `leaflet.providers`, hence a URL rather than a provider name. `{z}`, `{y}` and `{x}` are
#'   filled in by Leaflet.
#' @export
MAP_LABEL_TILES <- paste0(
  "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/",
  "World_Light_Gray_Reference/MapServer/tile/{z}/{y}/{x}"
)

#' OpenStreetMap's Public Nominatim Server
#'
#' @description The geocoder the Map asks unless config.yml names another server
#'   (`nominatim_url`, see app/logic/geocoder.R).
#' @export
NOMINATIM_URL <- "https://nominatim.openstreetmap.org"

#' Usage Policy of OpenStreetMap's Public Nominatim Server
#' @export
NOMINATIM_USAGE_POLICY <- "https://operations.osmfoundation.org/policies/nominatim/"

#' Privacy Policy of the OpenStreetMap Foundation
#' @export
OSMF_PRIVACY_POLICY <- "https://osmfoundation.org/wiki/Privacy_Policy"

#' Nominatim Search Request for a Place
#'
#' @description A Nominatim geocoder, asked for the single best match of a free-text place as
#'   JSON.
#'
#' @param place Character string, e.g. `"Berlin, Germany"`.
#' @param base Root of the Nominatim server, without a trailing slash; OpenStreetMap's public
#'   one unless given.
#' @return URL of the search request.
#' @export
nominatim_search_url <- function(place, base = NOMINATIM_URL) {
  paste0(
    base,
    "/search?format=jsonv2&limit=1&q=",
    curl_escape(place)
  )
}

#' NCBI Taxonomy Page of a Taxon
#'
#' @param taxid Integer NCBI taxonomy id.
#' @return URL of the taxon's NCBI Taxonomy Browser page.
#' @export
taxonomy_url <- function(taxid) {
  paste0("https://www.ncbi.nlm.nih.gov/Taxonomy/Browser/wwwtax.cgi?id=", taxid)
}

#' Creative Commons Licence Page
#'
#' @param kind Licence kind: `"by"`, `"by-sa"` or `"zero"` (CC0).
#' @param version Licence version such as `"4.0"`; ignored for `"zero"`.
#' @return URL of the licence deed.
#' @export
cc_license_url <- function(kind, version = NULL) {
  if (identical(kind, "zero")) {
    return("https://creativecommons.org/publicdomain/zero/1.0/")
  }
  sprintf("https://creativecommons.org/licenses/%s/%s/", kind, version)
}

#' PubMLST REST API
#'
#' @description Root of the API of PubMLST's databases, named in the scheme download guide's
#'   commands (`<root>/<database>/schemes/<id>/loci`).
#' @export
PUBMLST_API <- "https://rest.pubmlst.org/db"

#' Institut Pasteur BIGSdb Web Interface
#'
#' @description Base of the scheme pages the download guide links to
#'   (`?db=<database>&page=downloadAlleles&scheme_id=<id>`).
#' @export
PASTEUR_ACCOUNT <- "https://bigsdb.pasteur.fr/cgi-bin/bigsdb/bigsdb.pl"

#' How to Request a BIGSdb-Pasteur API Key
#' @export
PASTEUR_API_KEY_HELP <- "https://bigsdb.pasteur.fr/requesting-api-key/"

#' Chewie-NS Schemas Page
#'
#' @description Overview of the hosted schemas; each has a "Schema details" page offering the
#'   compressed schema.
#' @export
CHEWIE_NS_SCHEMAS <- "https://chewbbaca.online/stats"

#' EnteroBase Scheme Directory
#'
#' @description Public directory with one folder per scheme: a gzipped FASTA file per locus
#'   and, for MLST, the profile table.
#' @export
ENTEROBASE_SCHEMES <- "https://enterobase.warwick.ac.uk/schemes/"

#' Chewie-NS API Request
#'
#' @description The API root is no page of its own, so the guide builds its requests from it.
#'
#' @param path Character path below the API root, starting with `/`.
#' @return URL of the request.
#' @export
chewie_ns_api <- function(path) {
  paste0("https://chewbbaca.online/api/NS/api", path)
}

# Proxy found for each host, so the system is asked once per host and process.
.proxies <- new.env(parent = emptyenv())

#' Proxy for a Request
#'
#' @description libcurl reads a proxy from `HTTPS_PROXY`, `HTTP_PROXY` or `ALL_PROXY` itself,
#'   but never from the Windows system settings, so behind a company proxy every request
#'   would fail as if offline. Without such a variable this asks Windows for the proxy of
#'   `url` (its manual setting, or the automatic configuration script).
#'
#' @param url Character string, the address about to be requested.
#' @param system Function returning the system proxy for a URL, or `NULL` for none; `NULL`
#'   off Windows.
#' @return `"host:port"` of the proxy, or `NULL` to connect directly (or let libcurl read
#'   its variables).
#' @export
proxy_for <- function(url,
                      system = if (.Platform$OS.type == "windows") ie_get_proxy_for_url) {
  vars <- Sys.getenv(c("https_proxy", "HTTPS_PROXY", "http_proxy", "HTTP_PROXY",
                       "all_proxy", "ALL_PROXY"))
  if (is.null(system) || any(nzchar(vars))) {
    return(NULL)
  }
  host <- sub("^[a-z]+://([^/]+).*$", "\\1", url)
  if (!exists(host, envir = .proxies, inherits = FALSE)) {
    # ponytail: an automatic configuration script can take a few seconds, once per host
    # and process; it is looked up on the calling thread.
    # expected: no answer from the system means no proxy is set
    found <- tryCatch(system(url), error = function(e) NULL)
    found <- found[!is.na(found) & nzchar(found) & toupper(found) != "DIRECT"]
    assign(host, if (length(found)) found[[1]], envir = .proxies)
  }
  get(host, envir = .proxies, inherits = FALSE)
}
