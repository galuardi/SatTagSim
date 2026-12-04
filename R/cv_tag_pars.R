#' Estimate advection and diffusion parameters from conventional tags
#'
#' Computes zonal advection (`u`), meridional advection (`v`), and diffusion (`D`)
#' from conventional (mark-recapture) tag release and recovery records, then
#' summarizes them by spatial stratification box and release month. Column names
#' are configurable so data from any tagging program (not only ICCAT) can be used.
#'
#' @param cvtags A `data.frame` containing conventional tag release and recovery
#'   records.
#' @param inbox Spatial stratification polygons (`sf` or `SpatialPolygons*`).
#' @param rel_date,rec_date Character names of release and recovery date columns
#'   (`Date`, `POSIXct`, or ISO character strings).
#' @param rel_lon,rel_lat,rec_lon,rec_lat Character names of release and recovery
#'   longitude/latitude columns (decimal degrees).
#' @param box_col Character name of the box identifier column in `inbox`. Defaults
#'   to `"ID"`, falling back to `"Id"` or `"box"` if `"ID"` is absent.
#' @param min_dal Numeric minimum days at liberty required to retain a record for
#'   parameter estimation. Defaults to `30`.
#'
#' @return A list with three elements:
#' \describe{
#'   \item{by_box}{Data frame summarized by `box` (`mu`, `usd`, `mv`, `vsd`, `mD`, `Dsd`, `n`).}
#'   \item{by_month}{Data frame summarized by numeric `Month` (`1:12`) with the same columns.}
#'   \item{records}{Filtered record-level data frame with `box`, `Month`, `DAL`, `dist_nm`, `u`, `v`, `D`.}
#' }
#' @export
get_cv_pars <- function(cvtags,
                        inbox,
                        rel_date = "rel_date",
                        rel_lon = "rel_lon",
                        rel_lat = "rel_lat",
                        rec_date = "rec_date",
                        rec_lon = "rec_lon",
                        rec_lat = "rec_lat",
                        box_col = "ID",
                        min_dal = 30) {
  req_cols <- c(rel_date, rel_lon, rel_lat, rec_date, rec_lon, rec_lat)
  missing_cols <- setdiff(req_cols, names(cvtags))
  if (length(missing_cols) > 0) {
    stop("Missing required column(s) in `cvtags`: ", paste(missing_cols, collapse = ", "))
  }

  if (inherits(inbox, "Spatial")) inbox <- sf::st_as_sf(inbox)
  if (!inherits(inbox, "sf")) stop("`inbox` must be an `sf` or `Spatial` polygon object.")
  inbox <- sf::st_make_valid(inbox)
  if (is.na(sf::st_crs(inbox))) sf::st_crs(inbox) <- 4326

  if (!box_col %in% names(inbox)) {
    fallback <- intersect(c("ID", "Id", "box"), names(inbox))
    if (length(fallback) == 0) {
      stop("Column `", box_col, "` not found in `inbox`.")
    }
    box_col <- fallback[1]
  }

  zi <- function(lon, lat) {
    cbind(-(lon) * 60 * cos(lat * pi / 180), lat * 60)
  }

  rel_dt <- as.POSIXct(cvtags[[rel_date]], tz = "UTC")
  rec_dt <- as.POSIXct(cvtags[[rec_date]], tz = "UTC")
  dal <- as.numeric(difftime(rec_dt, rel_dt, units = "days"))

  r_lon <- as.numeric(cvtags[[rel_lon]])
  r_lat <- as.numeric(cvtags[[rel_lat]])
  c_lon <- as.numeric(cvtags[[rec_lon]])
  c_lat <- as.numeric(cvtags[[rec_lat]])

  zi_rel <- zi(r_lon, r_lat)
  zi_rec <- zi(c_lon, c_lat)

  df <- data.frame(
    rel_dt = rel_dt,
    rel_lon = r_lon,
    rel_lat = r_lat,
    rec_lon = c_lon,
    rec_lat = c_lat,
    DAL = dal,
    u = (zi_rec[, 1] - zi_rel[, 1]) / dal,
    v = (zi_rec[, 2] - zi_rel[, 2]) / dal
  )

  keep <- is.finite(df$rel_lon) & is.finite(df$rel_lat) &
    is.finite(df$rec_lon) & is.finite(df$rec_lat) &
    is.finite(df$u) & is.finite(df$v) &
    !is.na(df$DAL) & df$DAL > 0 & df$DAL >= min_dal
  df <- df[keep, , drop = FALSE]

  if (nrow(df) == 0) {
    stop("No valid conventional tag records remain after filtering (DAL >= ", min_dal, ").")
  }

  rel_sf <- sf::st_as_sf(df, coords = c("rel_lon", "rel_lat"), crs = 4326, remove = FALSE)
  rec_sf <- sf::st_as_sf(df, coords = c("rec_lon", "rec_lat"), crs = 4326, remove = FALSE)

  # Great-circle distance in nautical miles (1 nm = 1852 m)
  df$dist_nm <- as.numeric(sf::st_distance(rel_sf, rec_sf, by_element = TRUE)) / 1852
  df$D <- (df$dist_nm^2) / df$DAL
  df$Month <- as.integer(format(df$rel_dt, "%m"))

  rel_in_box <- sf::st_transform(rel_sf, sf::st_crs(inbox))
  joined <- sf::st_join(rel_in_box, inbox[, box_col, drop = FALSE], left = TRUE)
  df$box <- as.numeric(joined[[box_col]])
  df <- df[!is.na(df$box), , drop = FALSE]

  if (nrow(df) == 0) {
    stop("No conventional tag release locations fall within `inbox`.")
  }

  summarize_cv <- function(data, grp) {
    data |>
      dplyr::group_by(.data[[grp]]) |>
      dplyr::summarise(
        usd = stats::sd(u, na.rm = TRUE),
        mu  = mean(u, na.rm = TRUE),
        vsd = stats::sd(v, na.rm = TRUE),
        mv  = mean(v, na.rm = TRUE),
        mD  = mean(D, na.rm = TRUE),
        Dsd = stats::sd(D, na.rm = TRUE),
        n   = dplyr::n(),
        .groups = "drop"
      )
  }

  list(
    by_box = summarize_cv(df, "box"),
    by_month = summarize_cv(df, "Month"),
    records = df[, c("box", "Month", "DAL", "dist_nm", "u", "v", "D"), drop = FALSE]
  )
}


#' Integrate conventional tag and electronic tag parameter arrays
#'
#' Gap-fills an electronic tag 3D parameter array (`box x month x parameter`)
#' using conventional tag summaries from [get_cv_pars()]. Missing cells are
#' filled in order: e-tag value -> conventional tag box mean -> conventional tag
#' month mean -> circular monthly carry-forward -> monthly/global mean.
#'
#' @param par_array A 3D numeric array (`box x 12 x 6`) with third-dimension
#'   names `c("u", "v", "D", "u.sd", "v.sd", "D.sd")`, e.g. from
#'   [modern_process_tracks()] or [make.par.array()].
#' @param cv_pars A list returned by [get_cv_pars()].
#' @param min_D Numeric minimum diffusion floor applied to `D`. Defaults to `100`.
#' @param fill_months Logical; if `TRUE`, apply circular monthly fill across any
#'   remaining `NA`s before falling back to monthly/global means.
#' @param include_sd Logical; if `TRUE`, also gap-fill `u.sd`, `v.sd`, `D.sd` from
#'   conventional tag SDs and enforce positive variance floors.
#'
#' @return A 3D numeric array with the same dimensions and `dimnames` as
#'   `par_array`.
#' @export
integrate_cv_etags <- function(par_array,
                               cv_pars,
                               min_D = 100,
                               fill_months = TRUE,
                               include_sd = TRUE) {
  if (length(dim(par_array)) != 3 || dim(par_array)[2] != 12) {
    stop("`par_array` must be a 3D array with 12 month columns.")
  }
  if (!all(c("by_box", "by_month") %in% names(cv_pars))) {
    stop("`cv_pars` must be a list returned by `get_cv_pars()`.")
  }

  fill_month_par <- function(x) {
    if (all(is.na(x))) return(x)
    sn <- min(which(!is.na(x))) - 1
    y <- if (sn > 0) c(x[(sn + 1):length(x)], x[1:sn]) else x
    for (i in 2:length(y)) {
      if (is.na(y[i])) y[i] <- y[i - 1]
    }
    if (sn > 0) c(y[(length(y) - sn + 1):length(y)], y[1:(length(y) - sn)]) else y
  }

  box_ids <- suppressWarnings(as.numeric(dimnames(par_array)[[1]]))
  if (any(is.na(box_ids))) box_ids <- seq_len(dim(par_array)[1])
  months <- seq_len(12)

  by_box <- cv_pars$by_box
  by_month <- cv_pars$by_month

  merge_layer <- function(mat, box_col, month_col) {
    out <- mat
    box_vals <- by_box[[box_col]][match(box_ids, by_box$box)]
    month_vals <- by_month[[month_col]][match(months, by_month$Month)]

    for (r in seq_along(box_ids)) {
      for (c in months) {
        if (is.na(out[r, c])) out[r, c] <- box_vals[r]
        if (is.na(out[r, c])) out[r, c] <- month_vals[c]
      }
    }

    if (fill_months) {
      out <- t(apply(out, 1, fill_month_par))
    }

    for (c in months) {
      na_idx <- is.na(out[, c])
      if (any(na_idx)) {
        col_mean <- mean(out[, c], na.rm = TRUE)
        if (!is.na(col_mean)) out[na_idx, c] <- col_mean
      }
    }

    if (any(is.na(out))) {
      g_mean <- mean(out, na.rm = TRUE)
      if (!is.na(g_mean)) out[is.na(out)] <- g_mean
    }
    out
  }

  u2 <- merge_layer(par_array[, , "u"], "mu", "mu")
  v2 <- merge_layer(par_array[, , "v"], "mv", "mv")
  d2 <- merge_layer(par_array[, , "D"], "mD", "mD")
  d2[!is.na(d2) & d2 <= min_D] <- min_D

  if (include_sd) {
    u2_sd <- merge_layer(par_array[, , "u.sd"], "usd", "usd")
    v2_sd <- merge_layer(par_array[, , "v.sd"], "vsd", "vsd")
    d2_sd <- merge_layer(par_array[, , "D.sd"], "Dsd", "Dsd")
  } else {
    u2_sd <- par_array[, , "u.sd"]
    v2_sd <- par_array[, , "v.sd"]
    d2_sd <- par_array[, , "D.sd"]
  }

  guard_sd <- function(mat, default_val) {
    pos <- mat[!is.na(mat) & mat > 0]
    fallback <- if (length(pos) > 0) mean(pos) else default_val
    mat[is.na(mat) | mat <= 0] <- fallback
    mat
  }

  u2_sd <- guard_sd(u2_sd, 1)
  v2_sd <- guard_sd(v2_sd, 1)
  d2_sd <- guard_sd(d2_sd, 10)

  out <- abind::abind(
    u2, v2, d2, u2_sd, v2_sd, d2_sd,
    along = 3,
    new.names = c("u", "v", "D", "u.sd", "v.sd", "D.sd")
  )
  dimnames(out) <- dimnames(par_array)
  out
}
