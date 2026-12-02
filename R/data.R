# Data layer: fetch + clean the two open sources, with a bundled snapshot fallback.
#
#   1. data.ca.gov "Surface Water - Freshwater Harmful Algal Blooms" (the official,
#      staff-reviewed release): bloom reports, cases, advisory responses, results.
#   2. FHAB Database Modernized provisional open-data JSON API: lab chemistry in the
#      CEDEN structure + the geospatial crosswalk (joined on ResultRowID).

PORTAL_PKG <- "surface-water-freshwater-harmful-algal-blooms"
PORTAL_URL <- paste0("https://data.ca.gov/dataset/", PORTAL_PKG)
PORTAL_RES <- c(
  reports   = "c6a36b91-ad38-4611-8750-87ee99e497dd",
  cases     = "67648948-034f-4882-bbc0-c07c7d38daf9",
  responses = "4283c060-c22f-48f5-a75c-8bccf0c54a99",
  results   = "9d4e1df4-0cd6-4165-9e63-effcafd9dccc"
)
API_BASE <- sub("/+$", "", Sys.getenv("FHAB_API_BASE", "https://fhab-web.onrender.com"))
SNAPSHOT <- file.path("data", "snapshot", "fhab_snapshot.rds")

ADVISORY_LEVELS <- c("Danger", "Warning", "Caution", "Other notice", "None / not recorded")
TIER_LEVELS <- c("Danger", "Warning", "Caution", "Non-detect")
TOXINS <- c("Microcystins", "Anatoxin-a", "Cylindrospermopsin", "Saxitoxin")
# CA recreational trigger levels, ug/L in water. NA caution = any detection is Caution.
TRIGGERS <- list(
  "Microcystins"       = c(caution = 0.8, warning = 6,  danger = 20),
  "Anatoxin-a"         = c(caution = NA,  warning = 20, danger = 90),
  "Cylindrospermopsin" = c(caution = 1,   warning = 4,  danger = 17),
  "Saxitoxin"          = c(caution = NA,  warning = NA, danger = NA)
)

# ---------- fetch helpers ----------

fetch_raw <- function(url, timeout = 30) {
  h <- curl::new_handle(
    useragent = "Mozilla/5.0 (FHAB-Data-Explorer; R curl)",
    followlocation = TRUE, connecttimeout = 10, timeout = timeout
  )
  res <- curl::curl_fetch_memory(url, handle = h)
  if (res$status_code != 200) stop("HTTP ", res$status_code, " for ", url)
  res$content
}

fetch_csv <- function(url, timeout = 60) {
  raw <- fetch_raw(url, timeout)
  if (length(raw) > 3 && identical(raw[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) raw <- raw[-(1:3)]
  txt <- rawToChar(raw)
  Encoding(txt) <- "UTF-8"
  utils::read.csv(text = txt, stringsAsFactors = FALSE, check.names = FALSE,
                  na.strings = c("", "NA"), encoding = "UTF-8")
}

fetch_api <- function(slug, timeout = 30) {
  txt <- rawToChar(fetch_raw(paste0(API_BASE, "/api/open/", slug, ".json"), timeout))
  Encoding(txt) <- "UTF-8"
  jsonlite::fromJSON(txt)
}

# ---------- cleaning ----------

us_date <- function(x) as.Date(x, format = "%m/%d/%Y")   # "1/7/2022 12:00:00 AM"
num <- function(x) suppressWarnings(as.numeric(x))
valid_year <- function(d) {                               # typo dates (1976, 2555) -> NA
  y <- as.integer(format(d, "%Y"))
  ifelse(!is.na(y) & y >= 2015 & y <= as.integer(format(Sys.Date(), "%Y")), y, NA_integer_)
}

clean_coords <- function(df, lat = "lat", lon = "lon") {
  la <- num(df[[lat]]); lo <- num(df[[lon]])
  lo <- ifelse(!is.na(lo) & lo > 0, -lo, lo)             # a few longitudes lack the minus
  bad <- is.na(la) | is.na(lo) | la < 32 | la > 42.5 | lo < -125 | lo > -113.5
  df[[lat]] <- ifelse(bad, NA, la); df[[lon]] <- ifelse(bad, NA, lo)
  df
}

advisory_level <- function(x) {
  lvl <- ifelse(is.na(x) | x == "None", "None / not recorded",
         ifelse(x %in% c("Danger", "Warning", "Caution"), x, "Other notice"))
  factor(lvl, levels = ADVISORY_LEVELS)
}

clean_reports <- function(d) {
  out <- data.frame(
    report_id   = d$Bloom_Report_ID,
    case_id     = d$Case_ID,
    obs_date    = us_date(d$Observation_Date),
    waterbody   = trimws(d$Water_Body_Name),
    landmark    = d$Landmark,
    county      = d$County,
    region      = d$Regional_Water_Board,
    lat         = d$Bloom_Latitude,
    lon         = d$Bloom_Longitude,
    report_type = d$Report_Type,
    wb_type     = d$Water_Body_Type,
    bloom_size  = d$Bloom_Size,
    advisory    = d$Advisory_Recommended,
    advisory_detail = d$AdvisoryDetail,
    advisory_start  = us_date(d$AdvisoryStartDate),
    case_status = d$Case_Status,
    stringsAsFactors = FALSE
  )
  # A report repeats when it has several advisories: keep the most recent one.
  out <- out[order(out$report_id, out$advisory_start, decreasing = TRUE, na.last = TRUE), ]
  out <- out[!duplicated(out$report_id), ]
  out <- clean_coords(out)
  out$level <- advisory_level(out$advisory)
  out$year  <- valid_year(out$obs_date)
  out$month <- as.integer(format(out$obs_date, "%m"))
  out[order(out$obs_date), ]
}

clean_cases <- function(d) {
  data.frame(
    case_id    = d$Case_ID,
    year       = as.integer(d$Case_Year),
    waterbody  = trimws(d$Case_Water_Body_Name),
    class      = d$Case_Class,
    status     = d$Case_Status,
    start_date = us_date(d$Case_Start_Date),
    end_date   = us_date(d$Case_End_Date),
    region     = d$Regional_Water_Board,
    county     = d$County,
    reports_linked = as.integer(d$Number_of_Blooms_Linked_to_Case),
    stringsAsFactors = FALSE
  )
}

clean_responses <- function(d) {
  out <- data.frame(
    response_id = d$Response_Action_ID,
    report_id   = d$Bloom_Report_ID,
    case_id     = d$Case_ID,
    date        = us_date(d$Advisory_Date),
    waterbody   = trimws(d$Water_Body_Name),
    county      = d$County,
    region      = d$Regional_Water_Board,
    advisory    = d$Advisory_Recommended,
    detail      = d$Advisory_Detail,
    stringsAsFactors = FALSE
  )
  out$level <- advisory_level(out$advisory)
  out$year  <- valid_year(out$date)
  out
}

clean_portal_results <- function(d) {
  data.frame(
    result_id   = d[["RESULT ID UNIQUE"]],
    report_id   = d$Bloom_Report_ID,
    waterbody   = trimws(d$Water_Body_Name),
    county      = d$County,
    region      = d$Regional_Water_Board,
    sample_type = d$Sample_Type,
    data_type   = d$Data_Type,
    sample_date = us_date(d$Sample_Date),
    bloom_type  = d$Bloom_Type,
    analysis    = d$Analysis_Type,
    method      = d$Method,
    analyte     = d$Analyte,
    taxa        = d$Taxa,
    measurement = d$Measurement_Type,
    value       = d$Measurement_Value,
    unit        = d$Measurement_Unit,
    stringsAsFactors = FALSE
  )
}

toxin_tier <- function(analyte, value, detected) {
  tier <- rep(NA_character_, length(analyte))
  for (a in names(TRIGGERS)) {
    t <- TRIGGERS[[a]]; i <- which(analyte == a)
    v <- value[i]; det <- detected[i] & !is.na(v)
    x <- rep("Non-detect", length(i))
    x[det & (is.na(t[["caution"]]) | v >= t[["caution"]])] <- "Caution"
    if (!is.na(t[["warning"]])) x[det & v >= t[["warning"]]] <- "Warning"
    if (!is.na(t[["danger"]]))  x[det & v >= t[["danger"]]]  <- "Danger"
    tier[i] <- x
  }
  tier
}

clean_lab <- function(chem, xwalk) {
  x <- xwalk[!duplicated(xwalk$ResultRowID),
             c("ResultRowID", "County", "Regional_Water_Board", "HUC12",
               "Water_Body_Name", "Station_GeoConnex", "Latitude", "Longitude")]
  d <- merge(chem, x, by = "ResultRowID", all.x = TRUE, sort = FALSE)
  unit <- d$UnitName
  # micro sign / Greek mu -> "u", matched by bytes so it works in any locale
  unit <- gsub("\xc2\xb5|\xce\xbc", "u", unit, useBytes = TRUE)
  unit[unit %in% "ppb"] <- "ug/L"
  unit[unit == "toxin/g"] <- "toxins/g"
  value <- num(gsub("[<>]", "", d$Result))
  nd <- !is.na(d$ResQualCode) & d$ResQualCode %in% c("ND", "<")
  status <- ifelse(nd, "Non-detect",
            ifelse(!is.na(d$Result) & (is.na(value) | value > 0), "Detected",
            ifelse(!is.na(value), "Non-detect", "No result")))
  out <- data.frame(
    result_id   = d$ResultRowID,
    sample_date = as.Date(d$SampleDate),
    station     = d$StationCode,
    station_name = d$StationName,
    watershed   = d$Water_Body_Name,
    huc12       = d$HUC12,
    county      = d$County,
    region      = d$Regional_Water_Board,
    lat         = ifelse(is.na(d$Latitude), d$TargetLatitude, d$Latitude),
    lon         = ifelse(is.na(d$Longitude), d$TargetLongitude, d$Longitude),
    analyte     = d$AnalyteName,
    method      = d$MethodName,
    matrix      = sub("^sample", "", d$MatrixName),
    sample_type = d$SampleTypeCode,
    result      = d$Result,
    value       = value,
    unit        = unit,
    qualifier   = d$ResQualCode,
    rl          = num(d$RL),
    status      = status,
    project     = d$ProjectCode,
    geoconnex   = d$Station_GeoConnex,
    stringsAsFactors = FALSE
  )
  out <- clean_coords(out)
  water_tox <- out$analyte %in% TOXINS & out$unit %in% "ug/L" & out$matrix == "water"
  out$tier <- NA_character_
  out$tier[water_tox] <- toxin_tier(out$analyte[water_tox], out$value[water_tox],
                                    out$status[water_tox] == "Detected")
  out$tier[water_tox & out$status == "No result"] <- NA
  out$year <- valid_year(out$sample_date)
  out[order(out$sample_date), ]
}

# ---------- loaders ----------

load_portal_live <- function() {
  meta <- jsonlite::fromJSON(rawToChar(fetch_raw(
    paste0("https://data.ca.gov/api/3/action/package_show?id=", PORTAL_PKG))))
  res <- meta$result$resources
  url_for <- function(id) res$url[match(id, res$id)]
  list(
    reports   = clean_reports(fetch_csv(url_for(PORTAL_RES[["reports"]]))),
    cases     = clean_cases(fetch_csv(url_for(PORTAL_RES[["cases"]]))),
    responses = clean_responses(fetch_csv(url_for(PORTAL_RES[["responses"]]))),
    results   = clean_portal_results(fetch_csv(url_for(PORTAL_RES[["results"]]))),
    as_of     = as.Date(substr(max(res$last_modified[res$id %in% PORTAL_RES]), 1, 10)),
    live      = TRUE
  )
}

load_lab_live <- function() {
  chem <- fetch_api("chemistry-results")
  xw   <- fetch_api("chemistry-crosswalk")
  list(lab = clean_lab(chem$records, xw$records),
       as_of = as.Date(substr(chem$generated_at, 1, 10)), live = TRUE)
}

# Live first, bundled snapshot if a source is unreachable. FHAB_OFFLINE=1 skips the network.
load_fhab <- function(offline = nzchar(Sys.getenv("FHAB_OFFLINE"))) {
  snap <- if (file.exists(SNAPSHOT)) readRDS(SNAPSHOT) else NULL
  try_live <- function(f, fallback) {
    if (offline) return(fallback)
    out <- tryCatch(f(), error = function(e) {
      message("Live fetch failed, using snapshot: ", conditionMessage(e)); NULL })
    if (is.null(out)) fallback else out
  }
  portal <- try_live(load_portal_live, snap$portal)
  lab    <- try_live(load_lab_live, snap$lab)
  if (is.null(portal) || is.null(lab))
    stop("No data: live sources unreachable and no snapshot at ", SNAPSHOT)
  list(portal = portal, lab = lab)
}

write_snapshot <- function() {
  portal <- load_portal_live(); lab <- load_lab_live()
  portal$live <- FALSE; lab$live <- FALSE
  dir.create(dirname(SNAPSHOT), recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(portal = portal, lab = lab), SNAPSHOT, compress = "xz")
  invisible(SNAPSHOT)
}
