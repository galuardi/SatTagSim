#' ICCAT Bluefin Tuna Conventional Tag Subset (1999-present)
#'
#' Subset of Atlantic bluefin tuna (\emph{Thunnus thynnus}) conventional
#' mark-recapture tag release and recovery records from the ICCAT tagging
#' database (released 1999-2024) with complete release and recovery dates and
#' coordinates.
#'
#' @format A data frame with 1408 rows and 8 variables:
#' \describe{
#'   \item{TagID}{Character specimen/tag identifier.}
#'   \item{Species}{Character species code (`"BFT"`).}
#'   \item{rel_date}{Date of release.}
#'   \item{rel_lon}{Release longitude (decimal degrees).}
#'   \item{rel_lat}{Release latitude (decimal degrees).}
#'   \item{rec_date}{Date of recovery.}
#'   \item{rec_lon}{Recovery longitude (decimal degrees).}
#'   \item{rec_lat}{Recovery latitude (decimal degrees).}
#' }
#' @source International Commission for the Conservation of Atlantic Tunas (ICCAT),
#'   Atlantic Bluefin Tuna Conventional Tagging Database (ICCAT Task I /
#'   `ICCAT.DB`, as of 2026-01-31; \url{https://www.iccat.int/en/accesingdb.html}).
#' @usage data(bft_cvtags)
"bft_cvtags"
