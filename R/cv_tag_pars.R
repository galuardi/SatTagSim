.fill_month_par <- function(x) {
  if (all(is.na(x))) return(x)
  sn <- min(which(!is.na(x))) - 1
  y <- if (sn > 0) c(x[(sn + 1):length(x)], x[1:sn]) else x
  for (i in 2:length(y)) {
    if (is.na(y[i])) y[i] <- y[i - 1]
  }
  if (sn > 0) c(y[(length(y) - sn + 1):length(y)], y[1:(length(y) - sn)]) else y
}

.guard_sd <- function(mat, default_val) {
  pos <- mat[!is.na(mat) & mat > 0]
  fallback <- if (length(pos) > 0) mean(pos) else default_val
  mat[is.na(mat) | mat <= 0] <- fallback
  mat
}

.resolve_box_ids <- function(inbox, box_col = "ID") {
  if (inherits(inbox, "Spatial")) inbox <- sf::st_as_sf(inbox)
  if (!inherits(inbox, "sf")) stop("`inbox` must be an `sf` or `Spatial` polygon object.")
  if (!box_col %in% names(inbox)) {
    fallback <- intersect(c("ID", "Id", "box"), names(inbox))
    if (length(fallback) == 0) {
      stop("Column `", box_col, "` not found in `inbox`.")
    }
    box_col <- fallback[1]
  }
  sort(unique(as.numeric(inbox[[box_col]])))
}

.fill_na_matrix <- function(mat, fill_months = TRUE) {
  if (fill_months) {
    mat <- t(apply(mat, 1, .fill_month_par))
  }
  for (c in seq_len(ncol(mat))) {
    na_idx <- is.na(mat[, c])
    if (any(na_idx)) {
      col_mean <- mean(mat[, c], na.rm = TRUE)
      if (!is.na(col_mean)) mat[na_idx, c] <- col_mean
    }
  }
  if (any(is.na(mat))) {
    g_mean <- mean(mat, na.rm = TRUE)
    if (!is.na(g_mean)) mat[is.na(mat)] <- g_mean
  }
  mat
}

.build_cv_matrix <- function(cv_pars, box_ids, stat_col, fill_months = TRUE, fill_remaining = TRUE) {
  months <- seq_len(12)
  out <- matrix(
    NA_real_,
    nrow = length(box_ids),
    ncol = 12,
    dimnames = list(as.character(box_ids), as.character(months))
  )

  if ("by_box_month" %in% names(cv_pars)) {
    bm <- cv_pars$by_box_month
    for (i in seq_len(nrow(bm))) {
      r <- match(bm$box[i], box_ids)
      c <- bm$Month[i]
      if (!is.na(r) && !is.na(c) && c >= 1 && c <= 12) {
        out[r, c] <- bm[[stat_col]][i]
      }
    }
  }

  by_box <- cv_pars$by_box
  by_month <- cv_pars$by_month
  box_vals <- by_box[[stat_col]][match(box_ids, by_box$box)]
  month_vals <- by_month[[stat_col]][match(months, by_month$Month)]

  for (r in seq_along(box_ids)) {
    for (c in months) {
      if (is.na(out[r, c])) out[r, c] <- box_vals[r]
      if (is.na(out[r, c])) out[r, c] <- month_vals[c]
    }
  }

  if (fill_remaining) {
    out <- .fill_na_matrix(out, fill_months = fill_months)
  }
  out
}

#' Estimate advection and diffusion parameters from conventional tags
#'
#' Computes zonal advection (`u`), meridional advection (`v`), and diffusion (`D`)
#' from conventional (mark-recapture) tag release and recovery records, then
#' summarizes them by spatial stratification box, release month, and box-month.
#' Column names are configurable so data from any tagging program (not only
#' ICCAT) can be used.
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
#' @return A list with four elements:
#' \describe{
#'   \item{by_box}{Data frame summarized by `box` (`mu`, `usd`, `mv`, `vsd`, `mD`, `Dsd`, `n`).}
#'   \item{by_month}{Data frame summarized by numeric `Month` (`1:12`) with the same columns.}
#'   \item{by_box_month}{Data frame summarized by `box` and `Month` with the same columns.}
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
      dplyr::group_by(dplyr::across(dplyr::all_of(grp))) |>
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
    by_box_month = summarize_cv(df, c("box", "Month")),
    records = df[, c("box", "Month", "DAL", "dist_nm", "u", "v", "D"), drop = FALSE]
  )
}


#' Build a 3D parameter array using only conventional tags
#'
#' Constructs a `box x 12 x 6` parameter array (`u`, `v`, `D`, `u.sd`, `v.sd`,
#' `D.sd`) compatible with [sim_tracks_par()] directly from conventional tag
#' summaries returned by [get_cv_pars()]. Missing box-month cells are filled
#' via `by_box_month` -> `by_box` -> `by_month` -> circular monthly carry-forward
#' -> monthly/global mean, with diffusion clamped to `min_D` and positive SD
#' guards enforced.
#'
#' @param cv_pars A list returned by [get_cv_pars()].
#' @param inbox Optional spatial stratification polygons (`sf` or
#'   `SpatialPolygons*`) used to define the full set of box rows. If `NULL`,
#'   boxes present in `cv_pars$by_box$box` are used.
#' @param box_col Character name of the box identifier column in `inbox`.
#' @param min_D Numeric minimum diffusion floor applied to `D`. Defaults to `100`.
#' @param max_D Numeric maximum diffusion cap applied to `D` (matching
#'   [simm.kf()] `Dlim = c(0, 5000)`). Set to `NULL` to disable capping.
#' @param fill_months Logical; if `TRUE`, apply circular monthly carry-forward
#'   before monthly/global mean fallback.
#'
#' @return A 3D numeric array (`box x 12 x 6`) with third-dimension names
#'   `c("u", "v", "D", "u.sd", "v.sd", "D.sd")`.
#' @export
make_cv_par_array <- function(cv_pars,
                              inbox = NULL,
                              box_col = "ID",
                              min_D = 100,
                              max_D = 5000,
                              fill_months = TRUE) {
  if (!all(c("by_box", "by_month") %in% names(cv_pars))) {
    stop("`cv_pars` must be a list returned by `get_cv_pars()`.")
  }

  box_ids <- if (!is.null(inbox)) {
    .resolve_box_ids(inbox, box_col = box_col)
  } else {
    sort(unique(as.numeric(cv_pars$by_box$box)))
  }

  u2    <- .build_cv_matrix(cv_pars, box_ids, "mu", fill_months = fill_months)
  v2    <- .build_cv_matrix(cv_pars, box_ids, "mv", fill_months = fill_months)
  d2    <- .build_cv_matrix(cv_pars, box_ids, "mD", fill_months = fill_months)
  d2[!is.na(d2) & d2 <= min_D] <- min_D
  if (!is.null(max_D)) d2[!is.na(d2) & d2 > max_D] <- max_D

  u2_sd <- .guard_sd(.build_cv_matrix(cv_pars, box_ids, "usd", fill_months = fill_months), 1)
  v2_sd <- .guard_sd(.build_cv_matrix(cv_pars, box_ids, "vsd", fill_months = fill_months), 1)
  d2_sd <- .guard_sd(.build_cv_matrix(cv_pars, box_ids, "Dsd", fill_months = fill_months), 10)

  abind::abind(
    u2, v2, d2, u2_sd, v2_sd, d2_sd,
    along = 3,
    new.names = c("u", "v", "D", "u.sd", "v.sd", "D.sd")
  )
}


#' Integrate conventional tag and electronic tag parameter arrays
#'
#' Combines an electronic tag 3D parameter array (`box x month x parameter`)
#' with conventional tag summaries from [get_cv_pars()]. Supports either
#' gap-filling only missing e-tag cells (`method = "fill"`) or merging all
#' parameters across both sources (`method = "mean"` or `"weighted"`).
#'
#' @param par_array A 3D numeric array (`box x 12 x 6`) with third-dimension
#'   names `c("u", "v", "D", "u.sd", "v.sd", "D.sd")`, e.g. from
#'   [modern_process_tracks()] or [make.par.array()].
#' @param cv_pars A list returned by [get_cv_pars()].
#' @param min_D Numeric minimum diffusion floor applied to `D`. Defaults to `100`.
#' @param max_D Numeric maximum diffusion cap applied to `D` (matching
#'   [simm.kf()] `Dlim = c(0, 5000)`). Set to `NULL` to disable capping.
#' @param fill_months Logical; if `TRUE`, apply circular monthly fill across any
#'   remaining `NA`s before falling back to monthly/global means.
#' @param include_sd Logical; if `TRUE`, also gap-fill/merge `u.sd`, `v.sd`,
#'   `D.sd` from conventional tag SDs and enforce positive variance floors.
#' @param method Character integration mode:
#'   - `"fill"` (default): keep existing e-tag values and fill only `NA` cells
#'     from CV parameters.
#'   - `"mean"`: average e-tag and CV parameters equally (`0.5` each) wherever
#'     both are available.
#'   - `"weighted"`: merge e-tag and CV parameters using `etag_n` and CV sample
#'     counts when `etag_n` is supplied, or fixed `etag_weight` otherwise.
#' @param etag_weight Numeric weight in `[0, 1]` assigned to e-tag parameters
#'   when `method = "weighted"` and `etag_n` is `NULL`. Defaults to `0.5`.
#' @param etag_n Optional numeric matrix (`box x 12`) of electronic tag sample
#'   counts used for sample-size weighting when `method = "weighted"`.
#'
#' @return A 3D numeric array with the same dimensions and `dimnames` as
#'   `par_array`.
#' @export
integrate_cv_etags <- function(par_array,
                               cv_pars,
                               min_D = 100,
                               max_D = 5000,
                               fill_months = TRUE,
                               include_sd = TRUE,
                               method = c("fill", "mean", "weighted"),
                               etag_weight = 0.5,
                               etag_n = NULL) {
  method <- match.arg(method)
  if (length(dim(par_array)) != 3 || dim(par_array)[2] != 12) {
    stop("`par_array` must be a 3D array with 12 month columns.")
  }
  if (!all(c("by_box", "by_month") %in% names(cv_pars))) {
    stop("`cv_pars` must be a list returned by `get_cv_pars()`.")
  }
  if (!is.numeric(etag_weight) || length(etag_weight) != 1 || etag_weight < 0 || etag_weight > 1) {
    stop("`etag_weight` must be a single numeric value between 0 and 1.")
  }
  if (!is.null(etag_n) && !identical(dim(etag_n), dim(par_array)[1:2])) {
    stop("`etag_n` must be a matrix matching the first two dimensions of `par_array`.")
  }

  box_ids <- suppressWarnings(as.numeric(dimnames(par_array)[[1]]))
  if (any(is.na(box_ids))) box_ids <- seq_len(dim(par_array)[1])

  cv_n_mat <- if (method == "weighted" && !is.null(etag_n)) {
    .build_cv_matrix(cv_pars, box_ids, "n", fill_months = FALSE, fill_remaining = FALSE)
  } else {
    NULL
  }

  combine_layer <- function(etag_mat, stat_col, is_sd = FALSE) {
    cv_mat <- .build_cv_matrix(
      cv_pars, box_ids, stat_col,
      fill_months = fill_months,
      fill_remaining = TRUE
    )

    if (method == "fill") {
      out <- ifelse(is.na(etag_mat), cv_mat, etag_mat)
      return(.fill_na_matrix(out, fill_months = fill_months))
    }

    both <- !is.na(etag_mat) & !is.na(cv_mat)
    out <- ifelse(is.na(etag_mat), cv_mat, etag_mat)

    if (any(both)) {
      if (method == "mean" || is.null(etag_n)) {
        w_e <- matrix(if (method == "mean") 0.5 else etag_weight, nrow = nrow(etag_mat), ncol = ncol(etag_mat))
      } else {
        ne <- ifelse(is.na(etag_n) | etag_n < 0, 0, etag_n)
        nc <- ifelse(is.na(cv_n_mat) | cv_n_mat < 0, 0, cv_n_mat)
        tot <- ne + nc
        w_e <- ifelse(tot > 0, ne / tot, etag_weight)
      }
      w_c <- 1 - w_e

      if (is_sd) {
        out[both] <- sqrt(w_e[both] * (etag_mat[both]^2) + w_c[both] * (cv_mat[both]^2))
      } else {
        out[both] <- w_e[both] * etag_mat[both] + w_c[both] * cv_mat[both]
      }
    }

    .fill_na_matrix(out, fill_months = fill_months)
  }

  u2 <- combine_layer(par_array[, , "u"], "mu", is_sd = FALSE)
  v2 <- combine_layer(par_array[, , "v"], "mv", is_sd = FALSE)
  d2 <- combine_layer(par_array[, , "D"], "mD", is_sd = FALSE)
  d2[!is.na(d2) & d2 <= min_D] <- min_D
  if (!is.null(max_D)) d2[!is.na(d2) & d2 > max_D] <- max_D

  if (include_sd) {
    u2_sd <- combine_layer(par_array[, , "u.sd"], "usd", is_sd = TRUE)
    v2_sd <- combine_layer(par_array[, , "v.sd"], "vsd", is_sd = TRUE)
    d2_sd <- combine_layer(par_array[, , "D.sd"], "Dsd", is_sd = TRUE)
  } else {
    u2_sd <- par_array[, , "u.sd"]
    v2_sd <- par_array[, , "v.sd"]
    d2_sd <- par_array[, , "D.sd"]
  }

  u2_sd <- .guard_sd(u2_sd, 1)
  v2_sd <- .guard_sd(v2_sd, 1)
  d2_sd <- .guard_sd(d2_sd, 10)

  out <- abind::abind(
    u2, v2, d2, u2_sd, v2_sd, d2_sd,
    along = 3,
    new.names = c("u", "v", "D", "u.sd", "v.sd", "D.sd")
  )
  dimnames(out) <- dimnames(par_array)
  out
}
