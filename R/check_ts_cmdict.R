#' Current WHODrug Global version as of a given date
#'
#' Built on `current_release_date()`. WHODrug Global publishes on March 1 and
#' September 1, and TSVAL is expected to read
#' `"WHODRUG GLOBAL B3 MARCH 1, 2026"`.
#'
#' The month name is taken from a fixed lookup rather than `format(date, "%B")`,
#' because `%B` returns locale specific names, so a Chinese locale would yield
#' a translated month name and the string comparison would fail.
#'
#' @param date `Date`. Date to evaluate. Defaults to today.
#'
#' @return character string such as `"WHODRUG GLOBAL B3 MARCH 1, 2026"`.
#'
#' @noRd
current_whodrug_version <- function(date = Sys.Date()) {
  release <- current_release_date(date)

  months <- c(
    "JANUARY", "FEBRUARY", "MARCH", "APRIL", "MAY", "JUNE",
    "JULY", "AUGUST", "SEPTEMBER", "OCTOBER", "NOVEMBER", "DECEMBER"
  )
  month <- months[as.integer(format(release, "%m"))]

  paste0(
    "WHODRUG GLOBAL B3 ", month, " 1, ",
    as.integer(format(release, "%Y"))
  )
}

#' @title Check for missing WHODrug version in TS
#'
#' @description This check looks for missing WHODrug version;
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
#'   TSPARMCD = "CMDICT",
#'   TSVAL = "WHODRUG GLOBAL B3 MARCH 1, 2021",
#'   TSVAL2 = ""
#' )
#'
#' TS2 <- data.frame(
#'   STUDYID = 2,
#'   TSPARMCD = "CMDICT",
#'   TSVAL = "",
#'   TSVAL1 = "WHODRUG GLOBAL B3 MARCH 1, 2021"
#' )
#'
#' TS3 <- data.frame(
#'   STUDYID = 3,
#'   TSPARMCD = "CMDICT",
#'   TSVAL = ""
#' )
#'
#' TS4 <- data.frame(
#'   STUDYID = 4,
#'   TSPARMCD = "AEDICT",
#'   TSVAL = ""
#' )
#'
#' TS5 <- data.frame(
#'   STUDYID = 5,
#'   TSPARMCD = "CMDICT",
#'   TSVAL = "meddra 24.0",
#'   TSVAL2 = ""
#' )
#'
#' TS6 <- data.frame(
#'   STUDYID = 6,
#'   TSPARMCD = "CMDICT",
#'   TSVAL = "WHODRUG vGLOBAL B3 MARCH 1, 2021",
#'   TSVAL2 = ""
#' )
#'
#' check_ts_cmdict(TS1)
#' check_ts_cmdict(TS2)
#' check_ts_cmdict(TS3)
#' check_ts_cmdict(TS4)
#' check_ts_cmdict(TS5)
#' check_ts_cmdict(TS6)
#' check_ts_cmdict(rbind(TS1, TS1))
check_ts_cmdict <- function(TS) {
  ### First check that required variables exist and return a message if they don't
  if (TS %lacks_any% c("TSPARMCD", "TSVAL")) {
    return(fail(lacks_msg(TS, c("TSPARMCD", "TSVAL"))))
  }

  ### Identify the current WHODrug version, derived from today's date.
  ### Kept in a separate helper so tests can pin it instead of depending on
  ### the clock.
  whodrug_version <- current_whodrug_version()

  ### Subset TS to only CMDICT record
  mydf <- subset(TS, TS$TSPARMCD == "CMDICT", c("TSPARMCD", "TSVAL"))

  if (nrow(mydf) < 1) {
    return(fail("No record where TS.TSPARMCD=CMDICT. "))
  }
  if (nrow(mydf) > 1) {
    return(fail("Multiple records where TS.TSPARMCD=CMDICT. ", mydf))
  }

  ### Adding calculated WHODrug Version so it is included in the dataframe that
  ### is returned if the check fails
  mydf <- mydf %>%
    mutate(Current_WHODRUG_ver = whodrug_version)

  whodrug <- trimws(mydf$TSVAL)

  if (is_sas_na(whodrug)) {
    fail("No value in TS.TSVAL where TS.TSPARMCD=CMDICT. ", mydf)
  } else if (!identical(toupper(whodrug), toupper(whodrug_version))) {
    fail(
      paste(
        "WHODrug version in TS.TSVAL where TS.TSPARMCD=CMDICT is not latest version as of",
        Sys.Date(),
        "or not an exact string match."
      ),
      mydf
    )
  } else if (!grepl("WHODRUG", whodrug, ignore.case = TRUE)) {
    fail("The string `WHODRUG` not found in TS.TSVAL where TS.TSPARMCD=CMDICT. ", mydf)
  } else {
    pass()
  }
}
