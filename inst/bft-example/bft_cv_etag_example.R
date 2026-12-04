# ==============================================================================
# Example: Merging Conventional (CV) and Electronic Tag Parameters
# Uses package datasets: bft_cvtags (1999-2024), nsfish (2005-2007), and box11
# ==============================================================================

# library(SatTagSim)
devtools::load_all('.')

data("bft_cvtags", package = "SatTagSim")
data("nsfish", package = "SatTagSim")
data("box11", package = "SatTagSim")

# 1. Estimate u, v, D summaries from conventional tags
cv_pars <- get_cv_pars(
  cvtags = bft_cvtags,
  inbox = box11,
  rel_date = "rel_date",
  rel_lon = "rel_lon",
  rel_lat = "rel_lat",
  rec_date = "rec_date",
  rec_lon = "rec_lon",
  rec_lat = "rec_lat",
  min_dal = 30
)

cat("CV records retained (DAL >= 30 & inside box11):", nrow(cv_pars$records), "\n")
print(cv_pars$by_box)

# 1b. Build a 3D parameter array using only conventional tags
cv_only_par <- make_cv_par_array(
  cv_pars = cv_pars,
  inbox = box11,
  min_D = 100
)
cat("\nCV-only par_array dimensions:", paste(dim(cv_only_par), collapse = " x "), "\n")

# 2. Estimate electronic tag parameter array (without manual missvec substitution)
etag_par <- modern_process_tracks(
  tracks = nsfish,
  inbox = box11
)

cat("\nMissing cells in raw e-tag u/v/D before CV integration:\n")
print(apply(etag_par[, , c("u", "v", "D")], 3, function(m) sum(is.na(m))))

# 3a. Integrate by filling only missing e-tag cells (default method = "fill")
filled_par <- integrate_cv_etags(
  par_array = etag_par,
  cv_pars = cv_pars,
  min_D = 100,
  method = "fill"
)

# 3b. Integrate by merging all parameters across e-tags and CV tags
merged_par <- integrate_cv_etags(
  par_array = etag_par,
  cv_pars = cv_pars,
  min_D = 100,
  method = "weighted",
  etag_weight = 0.7
)

cat("\nMissing cells after CV integration:\n")
print(apply(merged_par, 3, function(m) sum(is.na(m))))

cat("\nMerged D slice (box x month, weighted merge):\n")
print(round(merged_par[, , "D"], 1))
