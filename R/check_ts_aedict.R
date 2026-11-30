#' Release date of the dictionary batch currently in force
#'
#' MedDRA publishes `x.0` in March and `x.1` in September; WHODrug Global
#' publishes on March 1 and September 1. Both checks share the same rule: the
#' batch is treated as changing on the first Monday of May and of November,
#' which leaves a two month safety margin after each release.
#'
#' The switch dates are found with `format(date, "%u")` rather than
#' `weekdays()`, because `weekdays()` returns locale specific names and would
#' never match `"Monday"` in a non English locale.
#'
#' @param date `Date`. Date to evaluate. Defaults to today.
#'
#' @return `Date`. Either March 1 or September 1 of the relevant year.
#'
#' @noRd
current_release_date <- function(date = Sys.Date()) {
  date <- as.Date(date)
  year <- as.integer(format(date, "%Y"))

  first_monday <- function(month) {
    days <- seq(
      from = as.Date(sprintf("%d-%02d-01", year, month)),
      by = "1 day",
      length.out = 7
    )
    days[format(days, "%u") == "1"][1]
  }

  if (date < first_monday(5)) {
    as.Date(sprintf("%d-09-01", year - 1L))
  } else if (date < first_monday(11)) {
    as.Date(sprintf("%d-03-01", year))
  } else {
    as.Date(sprintf("%d-09-01", year))
  }
}
#' Current MedDRA version as of a given date
#'
#' MedDRA publishes `x.0` in March and `x.1` in September. This package treats
#' the version as changing on the first Monday of May and of November, which
#' leaves a two month safety margin after each release.
#'
#' The switch dates are found with `format(date, "%u")` rather than
#' `weekdays()`, because `weekdays()` returns locale specific names and would
#' never match `"Monday"` in a non English locale.
#'
#' @param date `Date`. Date to evaluate. Defaults to today.
#'
#' @return character string such as `"29.1"`.
#'
#' @noRd
current_meddra_version <- function(date = Sys.Date()) {
  date <- as.Date(date)
  year <- as.integer(format(date, "%Y"))

  first_monday <- function(month) {
    days <- seq(
      from = as.Date(sprintf("%d-%02d-01", year, month)),
      by = "1 day",
      length.out = 7
    )
    days[format(days, "%u") == "1"][1]
  }

  ### Version 24.0 is the reference point for 2021
  base <- year - 2021 + 24

  if (date < first_monday(5)) {
    paste0(base - 1L, ".1")
  } else if (date < first_monday(11)) {
    paste0(base, ".0")
  } else {
    paste0(base, ".1")
  }
}

#' Extract the version number from a MedDRA version string
#'
#' More robust than taking the last four characters: tolerates surrounding
#' whitespace, trailing text such as `"MedDRA 28.1 (2025)"`, and single digit
#' major versions such as `"MedDRA 9.0"`.
#'
#' @param x character vector.
#'
#' @return character vector of `"x.y"` version numbers, `NA` where no version
#'   number can be found.
#'
#' @noRd
meddra_version_string <- function(x) {
  x <- as.character(x)
  pos <- regexpr("[0-9]+\\.[0-9]+", x)
  len <- attr(pos, "match.length")

  out <- rep(NA_character_, length(x))
  hit <- !is.na(pos) & pos > 0L
  if (any(hit)) {
    out[hit] <- substring(x[hit], pos[hit], pos[hit] + len[hit] - 1L)
  }

  out
}
#' @title Check for missing MedDRA version in TS
#'
#' @description This check looks for missing MedDRA version;
#' if it's present, also checking it's the current version
#'
#' @param TS Trial Summary SDTM dataset with variables TSPARMCD and TSVAL
#'
#' @return boolean value if check failed or passed with 'msg' attribute if the
#'   test failed
#'
#' @export
#'
#' @importFrom dplyr %>% filter select pull case_when mutate
#'
#' @author Jh
#'
#' @examples
#'
#' TS1 <- data.frame(
#'   STUDYID = 1,
#'   TSPARMCD = "AEDICT",
#'   TSVAL = "MedDRA 22.0",
#'   TSVAL2 = ""
#' )
#'
#' TS2 <- data.frame(
#'   STUDYID = 2,
#'   TSPARMCD = "AEDICT",
#'   TSVAL = "",
#'   TSVAL1 = "meddra v22.0"
#' )
#'
#' TS3 <- data.frame(
#'   STUDYID = 3,
#'   TSPARMCD = "AEDICT",
#'   TSVAL = ""
#' )
#'
#' TS4 <- data.frame(
#'   STUDYID = 4,
#'   TSPARMCD = "CMDICT",
#'   TSVAL = ""
#' )
#'
#' TS5 <- data.frame(
#'   STUDYID = 1,
#'   TSPARMCD = "AEDICT",
#'   TSVAL = "meddra 24.0",
#'   TSVAL2 = ""
#' )
#'
#' TS6 <- data.frame(
#'   STUDYID = 1,
#'   TSPARMCD = "AEDICT",
#'   TSVAL = "    meddra    23.0   ",
#'   TSVAL2 = ""
#' )
#'
#' check_ts_aedict(TS1)
#' check_ts_aedict(TS2)
#' check_ts_aedict(TS3)
#' check_ts_aedict(TS4)
#' check_ts_aedict(TS5)
#' check_ts_aedict(TS6)
#' check_ts_aedict(rbind(TS1, TS1))


check_ts_aedict <- function(TS) {
  ### First check that required variables exist and return a message if they don't
  if (TS %lacks_any% c("TSPARMCD", "TSVAL")) {
    return(fail(lacks_msg(TS, c("TSPARMCD", "TSVAL"))))
  }

  ### Identify the current MedDRA version, derived from today's date.
  ### Kept in a separate helper so tests can pin it instead of depending on
  ### the clock.
  meddra_version_num <- current_meddra_version()

  ### Subset TS to only AEDICT record
  mydf <- subset(TS, TS$TSPARMCD == "AEDICT", c("TSPARMCD", "TSVAL"))

  if (nrow(mydf) < 1) {
    return(fail("No record where TS.TSPARMCD=AEDICT."))
  }
  if (nrow(mydf) > 1) {
    return(fail("Multiple records where TS.TSPARMCD=AEDICT.", mydf))
  }

  ### Adding calculated MedDRA Version so it is included in the dataframe that
  ### is returned if the check fails
  mydf <- mydf %>%
    mutate(Current_MedDRA_version = meddra_version_num)

  meddra <- trimws(mydf$TSVAL)
  meddra_short <- meddra_version_string(meddra)

  if (is_sas_na(meddra)) {
    fail("No value in TS.TSVAL where TS.TSPARMCD=AEDICT.", mydf)
  } else if (!identical(meddra_short, meddra_version_num)) {
    fail(
      paste(
        "MedDRA version in TS.TSVAL where TS.TSPARMCD=AEDICT is not the latest version as of",
        Sys.Date()
      ),
      mydf
    )
  } else if (!grepl("MEDDRA", meddra, ignore.case = TRUE)) {
    fail("The string 'MedDRA' not found in TS.TSVAL where TS.TSPARMCD=AEDICT.", mydf)
  } else {
    pass()
  }
}
