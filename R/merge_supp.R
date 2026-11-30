#' Merge SUPP with main SDTM domain; return `data` when SUPP is empty
#'
#' This function merges a supplemental qualifiers dataset (SUPPxx) into its
#' corresponding parent SDTM domain. If `supp` has 0 rows, the original `data`
#' is returned unchanged.
#'
#' Required columns in `supp`:
#' - STUDYID, RDOMAIN, USUBJID, QNAM, QVAL
#' - For non-DM domains also require: IDVAR, IDVARVAL (used to recover the
#'   record identifier)
#'
#' The record identifier recovered from `IDVARVAL` is the `--SEQ` variable for
#' most domains. `SV` is the exception: it has no `--SEQ` variable, so
#' `VISITNUM` is used instead and `data` must contain `VISITNUM`.
#'
#' `SUBJID` is optional in `supp`. When it is present it is added to the merge
#' keys (`STUDYID`, `USUBJID`, `SUBJID`), together with the record identifier
#' for non-DM domains, so SUPP datasets that carry a subject identifier are
#' merged at the correct granularity. `SUBJID` must then also exist in `data`;
#' if it does not, a warning is issued and `SUBJID` is ignored as a key.
#'
#' If `QLABEL` exists in `supp`, variable labels are applied to the new columns.
#'
#' @param data data frame. Parent SDTM domain (e.g., AE, CM, DM, ...)
#' @param supp data frame. Supplemental qualifiers for the domain (e.g., SUPPAE)
#'
#' @return data frame. Merged dataset; or original `data` when `supp` is empty
#'
#' @examples
#' # Example 1: Empty SUPP -> returns original data
#' dm <- data.frame(STUDYID = "S1", USUBJID = c("01", "02"), DOMAIN = "DM")
#' suppdm <- dm[0, ] # 0-row SUPPDM
#' merge_supp(dm, suppdm)
#'
#' # Example 2: Non-DM with minimal SUPP
#' ae <- data.frame(
#'   STUDYID = "S1",
#'   USUBJID = c("01", "01"),
#'   DOMAIN = "AE",
#'   AESEQ = c(1, 2),
#'   stringsAsFactors = FALSE
#' )
#' suppae <- data.frame(
#'   STUDYID = "S1",
#'   RDOMAIN = "AE",
#'   USUBJID = c("01", "01"),
#'   IDVAR = "AESEQ",
#'   IDVARVAL = c("1", "2"),
#'   QNAM = c("AESOC", "AESEV"),
#'   QVAL = c("SOC1", "MILD"),
#'   stringsAsFactors = FALSE
#' )
#' merge_supp(ae, suppae)
#'
#' # Example 3: SUPP carrying SUBJID -> SUBJID joins the merge keys
#' dm <- data.frame(
#'   STUDYID = "S1",
#'   USUBJID = c("S1-01", "S1-02"),
#'   SUBJID = c("01", "02"),
#'   DOMAIN = "DM",
#'   stringsAsFactors = FALSE
#' )
#' suppdm <- data.frame(
#'   STUDYID = "S1",
#'   RDOMAIN = "DM",
#'   USUBJID = c("S1-01", "S1-02"),
#'   SUBJID = c("01", "02"),
#'   QNAM = c("RACEOTH", "RACEOTH"),
#'   QVAL = c("Other A", "Other B"),
#'   stringsAsFactors = FALSE
#' )
#' merge_supp(dm, suppdm)
#'
#' # Example 4: SV has no SVSEQ -> SUPPSV is merged on VISITNUM
#' sv <- data.frame(
#'   STUDYID = "S1",
#'   USUBJID = c("S1-01", "S1-01"),
#'   DOMAIN = "SV",
#'   VISITNUM = c(1, 2),
#'   stringsAsFactors = FALSE
#' )
#' suppsv <- data.frame(
#'   STUDYID = "S1",
#'   RDOMAIN = "SV",
#'   USUBJID = c("S1-01", "S1-01"),
#'   IDVAR = "VISITNUM",
#'   IDVARVAL = c("1", "2"),
#'   QNAM = "SVUPDES",
#'   QVAL = c("", "Dose reduced"),
#'   stringsAsFactors = FALSE
#' )
#' merge_supp(sv, suppsv)
#'
#' @export
#' @importFrom dplyr left_join
#' @importFrom tidyr pivot_wider
#' @importFrom tidyselect all_of
#' @importFrom labelled var_label

merge_supp <- function(data, supp) {
  # Early return if SUPP is empty
  if (is.null(supp) || nrow(supp) == 0) {
    return(data)
  }

  # Detect domain from data with basic sanity checks
  data_domain_vals <- unique(data$DOMAIN)
  data_domain_vals <- data_domain_vals[!is.na(data_domain_vals)]
  if (length(data_domain_vals) != 1) {
    stop(sprintf(
      "`data$DOMAIN` should have a single value, but found: %s",
      paste(data_domain_vals, collapse = ", ")
    ))
  }
  data_domain <- data_domain_vals

  # Required columns check on non-empty SUPP
  required_cols <- c("STUDYID", "RDOMAIN", "USUBJID", "QNAM", "QVAL")
  missing_cols <- setdiff(required_cols, names(supp))
  if (length(missing_cols) > 0) {
    stop(sprintf(
      "SUPP missing required columns: %s; please ensure columns are included: %s",
      paste(missing_cols, collapse = ", "),
      paste(required_cols, collapse = ", ")
    ))
  }
  if (data_domain != "DM") {
    required_non_dm <- c("IDVAR", "IDVARVAL")
    missing_ndm <- setdiff(required_non_dm, names(supp))
    if (length(missing_ndm) > 0) {
      stop(sprintf(
        "SUPP (non-DM) missing required columns: %s; please ensure columns are included: %s",
        paste(missing_ndm, collapse = ", "),
        paste(c(required_cols, required_non_dm), collapse = ", ")
      ))
    }
  }

  # Check domain consistency
  supp_domain_vals <- unique(supp$RDOMAIN)
  supp_domain_vals <- supp_domain_vals[!is.na(supp_domain_vals)]
  if (length(supp_domain_vals) != 1) {
    stop(sprintf(
      "`supp$RDOMAIN` should have a single value, but found: %s",
      paste(supp_domain_vals, collapse = ", ")
    ))
  }
  supp_domain <- supp_domain_vals
  if (data_domain != supp_domain) {
    stop(sprintf(
      "Domain mismatch: main domain is %s, but SUPP RDOMAIN is %s",
      data_domain, supp_domain
    ))
  }

  # Variable that identifies a record of the parent domain. Most domains use
  # --SEQ, but SV has no SVSEQ and is identified by VISITNUM instead.
  seq_key <- if (identical(data_domain, "SV")) {
    "VISITNUM"
  } else {
    paste0(data_domain, "SEQ")
  }

  if (data_domain != "DM" && !(seq_key %in% names(data))) {
    stop(sprintf(
      "`data` does not contain `%s`, which is required to merge %s records with SUPP%s",
      seq_key, data_domain, data_domain
    ))
  }

  # Determine merge keys. SUBJID is not a standard SUPP identifier, but some
  # SUPP datasets carry it (typically SUPPDM); when present it must take part
  # in the merge, otherwise qualifiers can be attached to the wrong record.
  subjid_key <- character(0)
  if ("SUBJID" %in% names(supp)) {
    if ("SUBJID" %in% names(data)) {
      subjid_key <- "SUBJID"
    } else {
      warning(
        "`supp` contains SUBJID but `data` does not; ",
        "SUBJID is ignored as a merge key.",
        call. = FALSE
      )
    }
  }
  merge_keys <- c("STUDYID", "USUBJID", subjid_key)

  # Columns that keep one SUPP record per row when reshaping to wide
  supp_id_cols <- c("STUDYID", "RDOMAIN", "USUBJID", subjid_key)

  # Reshape SUPP to wide and prepare for merge
  if (data_domain == "DM") {
    wide_data <- tidyr::pivot_wider(
      data = supp,
      id_cols = tidyselect::all_of(supp_id_cols),
      names_from = tidyselect::all_of("QNAM"),
      values_from = tidyselect::all_of("QVAL")
    )
  } else {
    seqvar_vals <- unique(supp$IDVAR)
    seqvar_vals <- seqvar_vals[!is.na(seqvar_vals)]
    if (length(seqvar_vals) != 1) {
      stop(sprintf(
        "`supp$IDVAR` should have a single value to determine sequence variable, but found: %s",
        paste(seqvar_vals, collapse = ", ")
      ))
    }
    SEQVAR <- seqvar_vals

    # The identifier named by IDVAR must be the one the parent domain uses
    if (!identical(SEQVAR, seq_key)) {
      stop(sprintf(
        "`supp$IDVAR` is `%s`, but %s records are identified by `%s`; please check the SUPP dataset",
        SEQVAR, data_domain, seq_key
      ))
    }

    wide_data <- tidyr::pivot_wider(
      data = supp,
      id_cols = tidyselect::all_of(c(supp_id_cols, "IDVAR", "IDVARVAL")),
      names_from = tidyselect::all_of("QNAM"),
      values_from = tidyselect::all_of("QVAL")
    )
    wide_data[[seq_key]] <- as.double(wide_data[["IDVARVAL"]])
    wide_data[["IDVAR"]] <- NULL
    wide_data[["IDVARVAL"]] <- NULL
  }

  # RDOMAIN only says where the qualifier came from; it is not part of the
  # parent domain and must not be carried into the merged dataset
  wide_data[["RDOMAIN"]] <- NULL

  # Apply labels when QLABEL exists
  if ("QLABEL" %in% names(supp)) {
    labels_df <- unique(supp[, c("QNAM", "QLABEL")])
    labels_dict <- stats::setNames(labels_df[["QLABEL"]], labels_df[["QNAM"]])
    vars_to_label <- intersect(names(labels_dict), names(wide_data))
    if (length(vars_to_label) > 0) {
      labelled::var_label(wide_data[vars_to_label]) <- labels_dict[vars_to_label]
    }
  }

  # Merge back to parent domain
  if (data_domain == "DM") {
    merge_data <- dplyr::left_join(data, wide_data, by = merge_keys)
  } else {
    merge_data <- dplyr::left_join(
      data,
      wide_data,
      by = c(merge_keys, seq_key)
    )
  }

  return(merge_data)
}
