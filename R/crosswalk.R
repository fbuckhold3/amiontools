# =============================================================================
# RDM <-> Amion identity crosswalk.
#
# RDM's resident_data form carries amion_staff_id/amion_name/amion_verified/
# amion_match_date fields (added 2026-08-14) that link a record_id to its
# Amion Staff ID. This wraps the read so every consumer (rotation summary,
# attendance reconciliation, duty-hour tracking) pulls it the same way.
# =============================================================================

#' @importFrom REDCapR redcap_read
#' @importFrom gmed calculate_resident_level
NULL

#' Pull the RDM record_id <-> Amion Staff ID crosswalk, with PGY level.
#'
#' Level is computed via `gmed::calculate_resident_level()` — the same
#' canonical type/grad_yr decode used elsewhere in the RDM ecosystem —
#' rather than re-implemented here, to avoid a second copy of that logic
#' drifting out of sync (see gmed commit 4b6766c, 2026-08-14, which fixed a
#' grad_yr decode range bug that silently broke Level for ~85 of 90
#' residents; this function inherits that fix automatically).
#'
#' @param rdm_token RDM REDCap API token (test or prod — caller's choice,
#'   this function does not default one for you).
#' @param redcap_url REDCap API URL.
#' @param verified_only Logical. If TRUE (default), only return residents
#'   whose match has been human-verified (`amion_verified == "1"`) rather
#'   than every non-blank row.
#' @param record_ids Optional character vector: read only these records.
#'   One request instead of REDCapR's batched read (~0.3 s vs ~5 s), for
#'   callers that need a single resident's schedule.
#' @return Tibble with record_id, name, amion_staff_id (integer),
#'   amion_verified, amion_match_date, Level.
#' @export
get_amion_crosswalk <- function(rdm_token, redcap_url, verified_only = TRUE,
                                record_ids = NULL) {
  fields <- c("record_id", "name", "amion_staff_id", "amion_verified",
              "amion_match_date", "type", "grad_yr")
  dat <- if (is.null(record_ids)) {
    REDCapR::redcap_read(redcap_uri = redcap_url, token = rdm_token, fields = fields)$data
  } else {
    REDCapR::redcap_read_oneshot(redcap_uri = redcap_url, token = rdm_token, fields = fields,
                                 records = as.character(record_ids), verbose = FALSE)$data
  }

  dat <- dat[!is.na(dat$amion_staff_id) & dat$amion_staff_id != "", ]
  if (isTRUE(verified_only)) {
    dat <- dat[!is.na(dat$amion_verified) & dat$amion_verified == "1", ]
  }
  dat$amion_staff_id <- as.integer(dat$amion_staff_id)

  # REDCapR::redcap_read() type-guesses columns -- since every record_id in
  # this project is numeric-looking, it comes back as a double, not a
  # string. That silently breaks any downstream join against a record_id
  # pulled via the plain REDCap API (which is always character), e.g.
  # overlay_duty_hour_entries()'s anti_join against pull_duty_hour_log().
  # Force character here so record_id stays consistently typed through the
  # whole crosswalk-derived pipeline.
  dat$record_id <- as.character(dat$record_id)

  dat <- gmed::calculate_resident_level(dat)

  # calculate_resident_level() returns the frame unchanged (no Level column)
  # when it is empty — which happens here whenever the filters above leave no
  # rows, e.g. no amion-verified residents in this read. Add an empty Level so
  # the select still yields the documented columns instead of erroring with
  # "Column `Level` doesn't exist".
  if (!"Level" %in% names(dat)) dat$Level <- character(nrow(dat))

  dat[, c("record_id", "name", "amion_staff_id", "amion_verified",
          "amion_match_date", "Level")]
}
