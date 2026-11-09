# ==============================================================================
# Modernized ETP Dolphinfish Simulation Workflow (etp_sim_dolphin_script_bg.R)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Libraries and Environment Setup
# ------------------------------------------------------------------------------
# library(SatTagSim)
devtools::load_all()
library(tidyverse)
library(sf)
library(raster)
library(fields)
library(rnaturalearth)
library(parallel)
library(doParallel)

# Helper function: 90-degree matrix rotation without requiring 'matlab' package
rot90 <- function(x, k = 1) {
  k <- k %% 4
  if (k == 1) {
    t(x)[ncol(x):1, , drop = FALSE]
  } else if (k == 2) {
    x[nrow(x):1, ncol(x):1, drop = FALSE]
  } else if (k == 3) {
    t(x[nrow(x):1, , drop = FALSE])
  } else {
    x
  }
}

# Helper function: convert RasterLayer to tibble for ggplot2
ras2df <- function(r) {
  rpts <- raster::coordinates(r)
  tibble::as_tibble(rpts) |>
    dplyr::mutate(val = as.vector(raster::values(r)))
}

# Helper function: rasterize tag locations by season/month
make.tag.raster <- function(simdat, xmn = -110, xmx = -75, ymn = -20, ymx = 40, boxsize = 60) {
  r <- raster::raster(
    nrow = (ymx - ymn) * 60 / boxsize,
    ncol = (xmx - xmn) * 60 / boxsize,
    xmn = xmn, xmx = xmx, ymn = ymn, ymx = ymx
  )
  simdat$CID <- 1
  raster::rasterize(simdat, r, field = "CID", fun = "count")
}

# Load built-in color palettes & WOA SST climatology
data(myramps, package = "SatTagSim")

# Google Drive shortcut path for shared project data
drive_shortcut_id <- "1VqcwCpfQqv4LhoEaU7rGgY8qrRUmOOLC"
drive_etp_dir <- file.path("G:", ".shortcut-targets-by-id", drive_shortcut_id, "WES-MAHI", "ETP")

# Fallback check across alternate mount points if G: is not used
if (!dir.exists(drive_etp_dir)) {
  alt_candidates <- c(
    file.path("H:", ".shortcut-targets-by-id", drive_shortcut_id, "WES-MAHI", "ETP"),
    file.path(Sys.getenv("USERPROFILE"), "Google Drive", ".shortcut-targets-by-id", drive_shortcut_id, "WES-MAHI", "ETP"),
    file.path(Sys.getenv("HOME"), "Google Drive", ".shortcut-targets-by-id", drive_shortcut_id, "WES-MAHI", "ETP")
  )
  found_dir <- alt_candidates[dir.exists(alt_candidates)]
  if (length(found_dir) > 0) drive_etp_dir <- found_dir[1]
}

woasst <- readRDS(file.path(drive_etp_dir, "woa23_etp_monthly_climatology.rds"))

# Base land map
myworld <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")

# Color and season definitions
seasons <- c("Winter", "Spring", "Summer", "Fall")
cols <- setNames(month.colors[, 2], month.colors[, 1])

# ------------------------------------------------------------------------------
# 2. Temperature Preference Raster Mask (rmask)
# ------------------------------------------------------------------------------
# Filter WOA SST between 18°C and 32°C for dolphinfish
rmask1 <- woasst
rmask1$sst[rmask1$sst > 32 | rmask1$sst < 18] <- NA
rmask1$sst[!is.na(rmask1$sst)] <- 1

my_rmask_layers <- lapply(seq_len(dim(rmask1$sst)[3]), function(i) {
  raster::raster(
    x = rot90(rmask1$sst[, , i], 1),
    xmn = min(rmask1$lon),
    xmx = max(rmask1$lon),
    ymn = min(rmask1$lat),
    ymx = max(rmask1$lat),
    crs = "+proj=longlat +datum=WGS84 +no_defs"
  )
})

my_rmask <- raster::stack(my_rmask_layers)
names(my_rmask) <- month.name

# ------------------------------------------------------------------------------
# 3. Stratification Boxes & Tag Data
# ------------------------------------------------------------------------------
my_boxes <- sf::read_sf(file.path(drive_etp_dir, "dolphinfish_boxes_etp", "dolphinfish_boxes_etp.shp"))
if (!"ID" %in% names(my_boxes) && "Id" %in% names(my_boxes)) {
  my_boxes$ID <- my_boxes$Id
}
my_boxes_sp <- sf::as_Spatial(my_boxes)

# Load ETP tracking observations
dlfish_etp <- read.csv(file.path(drive_etp_dir, "dlfish_etp.csv"), header = TRUE, sep = ",") |>
  sf::st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326) |>
  dplyr::mutate(
    seas = dplyr::case_when(
      Month %in% c(1, 2, 3) ~ "Winter",
      Month %in% c(4, 5, 6) ~ "Spring",
      Month %in% c(7, 8, 9) ~ "Summer",
      Month %in% c(10, 11, 12) ~ "Fall"
    ),
    Month = factor(Month, levels = 1:12),
    seas = factor(seas, levels = seasons)
  )

# Plot observations with stratification boxes
p1_obs_tracks <- ggplot() +
  geom_sf(data = myworld, fill = "grey90", color = "grey50") +
  geom_sf(data = my_boxes, fill = "transparent", color = "salmon", linewidth = 0.8) +
  geom_sf_text(data = my_boxes, aes(label = ID), size = 6, color = "#7f0e0e") +
  geom_sf(data = dlfish_etp, aes(color = Month), alpha = 0.7) +
  scale_color_manual(values = cols, na.value = NA) +
  coord_sf(xlim = c(-110, -75), ylim = c(-5, 23), crs = 4326) +
  theme_bw() +
  labs(title = "ETP Dolphinfish Tracking Observations & Stratification Boxes", x = "", y = "")

# ------------------------------------------------------------------------------
# 4. Observed Tag Density Rasters by Season
# ------------------------------------------------------------------------------
rdf <- dlfish_etp |>
  dplyr::group_by(seas) |>
  dplyr::group_map(~ make.tag.raster(.x))
names(rdf) <- levels(dlfish_etp$seas)[levels(dlfish_etp$seas) %in% unique(dlfish_etp$seas)]

rdf_df <- purrr::imap_dfr(rdf, function(r, sname) {
  ras2df(r) |> dplyr::mutate(season = factor(sname, levels = seasons))
}) |>
  dplyr::rename(locations = val)

p2_obs_seasonal_density <- ggplot(rdf_df) +
  geom_tile(aes(x, y, fill = locations)) +
  scale_fill_viridis_c(na.value = NA) +
  geom_sf(data = myworld, fill = "grey90", color = "grey50") +
  coord_sf(xlim = c(-110, -75), ylim = c(-5, 23), crs = 4326) +
  facet_wrap(~season) +
  theme_bw() +
  theme(strip.text = element_text(size = 14)) +
  labs(title = "Observed Tag Location Density by Season", x = "", y = "", fill = "Locations")

# ------------------------------------------------------------------------------
# 5. Climatology (WOA) & Tag Measured Temperatures
# ------------------------------------------------------------------------------
res_lon <- diff(woasst$lon)[1]
res_lat <- diff(woasst$lat)[1]

sstr <- raster::flip(
  raster::raster(
    xmn = min(woasst$lon) - res_lon / 2,
    xmx = max(woasst$lon) + res_lon / 2,
    ymn = min(woasst$lat) - res_lat / 2,
    ymx = max(woasst$lat) + res_lat / 2,
    resolution = c(res_lon, res_lat),
    vals = t(apply(woasst$sst, 1:2, mean, na.rm = TRUE))
  ),
  direction = "y"
)

p3_woa_sst <- ggplot(ras2df(sstr)) +
  geom_tile(aes(x, y, fill = val)) +
  scale_fill_gradientn(colors = fields::tim.colors(256), na.value = NA) +
  geom_sf(data = myworld, fill = "grey90", color = "grey50") +
  coord_sf(xlim = c(-110, -75), ylim = c(-20, 40), crs = 4326) +
  theme_bw() +
  labs(title = "World Ocean Atlas Mean Surface Temperature", x = "", y = "", fill = "°C")

# ECDF of Tag Measured Temperatures
dlfish_vlines <- dlfish_etp |>
  sf::st_drop_geometry() |>
  dplyr::group_by(Month) |>
  dplyr::summarise(
    meant = mean(MaxTemp, na.rm = TRUE),
    sdt = sd(MaxTemp, na.rm = TRUE),
    qlo = quantile(MaxTemp, 0.025, na.rm = TRUE),
    qhi = quantile(MaxTemp, 0.975, na.rm = TRUE),
    .groups = "drop"
  )

p4_tag_ecdf <- ggplot(sf::st_drop_geometry(dlfish_etp), aes(MaxTemp)) +
  stat_ecdf(geom = "step") +
  geom_vline(data = dlfish_vlines, aes(xintercept = meant), color = "red") +
  geom_vline(data = dlfish_vlines, aes(xintercept = qlo), color = "lightblue", linewidth = 0.75, linetype = 5) +
  geom_vline(data = dlfish_vlines, aes(xintercept = qhi), color = "lightblue", linewidth = 0.75, linetype = 5) +
  facet_wrap(~Month) +
  theme_light() +
  labs(title = "Tag Measured Temperatures ECDF by Month", x = "MaxTemp (°C)", y = "ECDF")

# ------------------------------------------------------------------------------
# 6. SST Suitability Array (sstmat)
# ------------------------------------------------------------------------------
# Set environmental suitability to zero outside stratification boxes
my_rmask <- raster::mask(my_rmask, my_boxes_sp)

sstmat <- list(
  lon = sort(unique(raster::coordinates(my_rmask[[1]])[, 1])),
  lat = sort(unique(raster::coordinates(my_rmask[[1]])[, 2]))
)

sstdata <- array(NA, dim = dim(my_rmask)[c(2, 1, 3)])
for (i in seq_len(dim(my_rmask)[3])) {
  sstdata[, , i] <- rot90(as.array(my_rmask)[, , i], 3)
}
sstdata[is.na(sstdata)] <- 0

# Calculate rolling 3-month suitability
sstdata2 <- sstdata
for (i in 1:12) {
  idx <- if (i == 1) c(12, 1, 2) else if (i == 12) c(11, 12, 1) else c(i - 1, i, i + 1)
  sstdata2[, , i] <- apply(sstdata[, , idx], 1:2, sum, na.rm = TRUE) + sstdata[, , i]
}
sstdata2[is.na(sstdata2)] <- 0
sstmat$data <- sstdata2

# Convert for plotting suitability
sst_stack <- sstdata2 |>
  apply(3, function(x) raster::flip(t(raster::raster(x)), direction = 2)) |>
  raster::stack()
raster::extent(sst_stack) <- c(min(sstmat$lon), max(sstmat$lon), min(sstmat$lat), max(sstmat$lat))
names(sst_stack) <- month.name

sst_coords <- raster::xyFromCell(sst_stack, seq_len(raster::ncell(sst_stack)))
sst_plot_df <- cbind(
  sst_coords,
  stack(as.data.frame(raster::getValues(sst_stack)))
) |>
  dplyr::rename(n_suitable = values, Month = ind)

p5_sst_suitability <- ggplot(sst_plot_df) +
  geom_tile(aes(x, y, fill = n_suitable)) +
  facet_wrap(~Month) +
  scale_fill_viridis_c() +
  geom_sf(data = myworld, fill = "grey90", color = "grey20") +
  coord_sf(xlim = c(-110, -80), ylim = c(-30, 10), crs = 4326) +
  theme_bw() +
  labs(title = "Rolling 3-Month SST Suitability", x = "", y = "", fill = "Suitability")

# ------------------------------------------------------------------------------
# 7. Parameter Array Estimation (make.par.array)
# ------------------------------------------------------------------------------
xy_etp <- sf::st_coordinates(dlfish_etp)

# Generate synthetic/spoof rows for missing months (May-October: 5-10)
spoof <- dlfish_etp |>
  dplyr::mutate(
    Longitude = xy_etp[, 1],
    Latitude = xy_etp[, 2],
    Month = as.numeric(as.character(Month))
  ) |>
  dplyr::slice(1) |>
  dplyr::mutate(dplyr::across(-geometry, ~ NA)) |>
  dplyr::slice(rep(1, 6)) |>
  dplyr::mutate(
    Year = 2025,
    Month = 5:10,
    Day = 1,
    Longitude = -79,
    Latitude = 7
  ) |>
  sf::st_set_geometry(
    sf::st_sfc(rep(list(sf::st_point(c(-79, 7))), 6), crs = sf::st_crs(dlfish_etp))
  )

# Combine original data and spoof rows into SpatialPointsDataFrame
dlfish_etp_sp <- dlfish_etp |>
  dplyr::mutate(
    Longitude = xy_etp[, 1],
    Latitude = xy_etp[, 2],
    Month = as.numeric(as.character(Month))
  ) |>
  dplyr::bind_rows(spoof) |>
  sf::as_Spatial()

cat("Parameter estimation month distribution:\n")
print(table(dlfish_etp_sp@data$Month))

# Estimate parameter array
simpar <- SatTagSim::make.par.array(
  tracks = dlfish_etp_sp,
  inbox = my_boxes_sp,
  rasbox = NULL,
  rrows = 26 * 5,
  rcols = 29 * 5,
  use_wts = NULL,
  missvec = c(1, 3, 4, 6),
  fillvec = c(2, 2, 5, 5)
)

# Optional: export parameter slices
purrr::iwalk(asplit(round(simpar, 3), 3), ~ {
  write.csv(.x, file = file.path(drive_etp_dir, paste0("simpar_slice_", .y, ".csv")), row.names = FALSE)
})

# ------------------------------------------------------------------------------
# 8. Simulation Controls & Starting Points
# ------------------------------------------------------------------------------
msims <- 500   # Simulations starting each month
npmon <- 4    # Steps per month
nyears <- 1   # Duration in years
sstol <- 2    # SST suitability threshold

# Month simulation order
morder <- matrix(NA, nrow = 12, ncol = 12)
for (i in 1:12) {
  morder[i, ] <- if (i == 1) 1:12 else c(i:12, 1:(i - 1))
}
rownames(morder) <- month.abb
colnames(morder) <- paste0("m", 1:12)

# Extract observed tracks data frame
ds <- dlfish_etp |>
  dplyr::mutate(
    Longitude = xy_etp[, 1],
    Latitude = xy_etp[, 2],
    Month = as.integer(as.character(Month))
  ) |>
  sf::st_drop_geometry() |>
  dplyr::select(TagID, Day, Month, Year, Longitude, Latitude)

observed_months <- c(1:4, 11:12)
spts_obs <- SatTagSim::get.start.pts(
  ds,
  msims,
  months = observed_months,
  posnames = c("Longitude", "Latitude")
)
names(spts_obs) <- as.character(observed_months)

# Pool observed points for missing months (5 to 10)
spts_pool <- dplyr::bind_rows(spts_obs)
spts <- vector("list", 12)
spts[observed_months] <- spts_obs

for (m in 5:10) {
  spts[[m]] <- spts_pool |>
    dplyr::slice_sample(n = msims, replace = TRUE)
}
names(spts) <- as.character(1:12)

# Raster box matrix for fast simulation lookup
rasbox <- SatTagSim::make.rasbox(my_boxes_sp, raster = TRUE)
boxmat <- list(
  lon = unique(raster::coordinates(rasbox)[, 1]),
  lat = sort(unique(raster::coordinates(rasbox)[, 2])),
  box = t(as.matrix(raster::flip(rasbox, direction = 2)))
)

# ------------------------------------------------------------------------------
# 9. Parallel Track Simulation (sim_tracks_par)
# ------------------------------------------------------------------------------
mcoptions <- SatTagSim::setup.parallel()

cat("Simulating", length(spts) * msims, "tracks for", nyears, "year(s)...\n")
stime <- Sys.time()
simdat <- vector("list", 12)

ncores <- max(1, floor(parallel::detectCores() / 2))
cl <- parallel::makeCluster(ncores, type = ifelse(.Platform$OS.type == "windows", "SOCK", "FORK"))
doParallel::registerDoParallel(cl, cores = ncores)

for (i in 1:12) {
  subsp <- spts[[i]][sample(nrow(spts[[i]]), msims, replace = TRUE), ]
  subsp$row <- seq_len(nrow(subsp))
  sp <- split(subsp[, 1:2], subsp$row)
  simorder <- as.numeric(morder[i, ])

  cat("Simulating", length(sp), "tracks starting in", month.name[i], "...\n")

  simdat[[i]] <- SatTagSim::sim_tracks_par(
    par_array = simpar,
    boxmat = boxmat,
    simorder = rep(simorder, nyears),
    sp = sp,
    bath = NULL,
    sstmat = sstmat,
    seaslen = npmon,
    sstol = sstol,
    mcoptions = mcoptions
  )
}

parallel::stopCluster(cl)
cat("Simulations completed in:", format(Sys.time() - stime), "\n")

# Flatten list
simdat <- unlist(simdat, recursive = FALSE)

# ------------------------------------------------------------------------------
# 10. Post-Processing & Density Visualizations
# ------------------------------------------------------------------------------
simdatdf <- dplyr::bind_rows(simdat)
if ("lon," %in% names(simdatdf)) {
  names(simdatdf)[names(simdatdf) == "lon,"] <- "lon"
}

simdatdf <- simdatdf |>
  dplyr::mutate(
    seas = dplyr::case_when(
      Month %in% c(1, 2, 3) ~ 1,
      Month %in% c(4, 5, 6) ~ 2,
      Month %in% c(7, 8, 9) ~ 3,
      Month %in% c(10, 11, 12) ~ 4
    )
  )

mycol <- colorRampPalette(
  c("lightcyan", "royalblue", "blue", "lemonchiffon", "orange", "red"),
  space = "Lab"
)

# Seasonal Density Plot
sr_seasonal <- split(simdatdf, simdatdf$seas) |>
  purrr::map(~ SatTagSim::make.sim.raster(.x, boxsize = 150)) |>
  purrr::map(ras2df) |>
  dplyr::bind_rows(.id = "season_idx") |>
  dplyr::mutate(
    season = factor(seasons[as.numeric(season_idx)], levels = seasons),
    norm_val = val / max(val, na.rm = TRUE)
  )

p6_sim_seasonal_density <- ggplot(sr_seasonal) +
  geom_tile(aes(x, y, fill = norm_val)) +
  geom_sf(data = myworld, fill = "grey90", color = "grey50") +
  geom_sf(data = my_boxes, fill = "transparent", color = "salmon", linewidth = 0.8) +
  geom_sf_text(data = my_boxes, aes(label = ID), size = 5, color = "darkred") +
  scale_fill_gradientn(colors = mycol(256), na.value = NA) +
  coord_sf(xlim = c(-120, -75), ylim = c(-10, 25), crs = 4326) +
  facet_wrap(~season) +
  theme_bw() +
  labs(title = "Simulated Track Density by Season", x = "", y = "", fill = "Density")

# Monthly Density Plot
sr_monthly <- split(simdatdf, simdatdf$Month) |>
  purrr::map(~ SatTagSim::make.sim.raster(.x, boxsize = 150)) |>
  purrr::map(ras2df) |>
  purrr::imap_dfr(~ dplyr::mutate(.x, Month = factor(month.name[as.numeric(.y)], levels = month.name)))

p7_sim_monthly_density <- ggplot(sr_monthly) +
  geom_tile(aes(x, y, fill = val / max(val, na.rm = TRUE))) +
  geom_sf(data = myworld, fill = "grey90", color = "grey50") +
  geom_sf(data = my_boxes, fill = "transparent", color = "salmon", linewidth = 0.8) +
  scale_fill_gradientn(colors = mycol(256), na.value = NA) +
  coord_sf(xlim = c(-120, -75), ylim = c(-10, 25), crs = 4326) +
  facet_wrap(~Month) +
  theme_bw() +
  labs(title = "Simulated Track Density by Month", x = "", y = "", fill = "Density")

# ------------------------------------------------------------------------------
# 11. Box Transition Probabilities
# ------------------------------------------------------------------------------
datbox <- SatTagSim::get_first_box_mod(
  simdat = simdat,
  syear = 2000,
  boxes = my_boxes_sp,
  seas.len = npmon * 3
)

boxtrans <- SatTagSim::get.trans.prob(
  datbox,
  nyears = 100,
  adims = c(6, 6, 4),
  perc = TRUE
)
names(boxtrans) <- seasons

p8_box_transitions <- SatTagSim::plot.boxtrans(
  boxtrans,
  text.size = 5,
  strip.text = 14,
  axis.text = 15,
  text.col = "black",
  palette = "Greens"
)

# ------------------------------------------------------------------------------
# 12. Plot Collection & Batch Save/Display
# ------------------------------------------------------------------------------
# Named list of all generated plot objects
plot_list <- list(
  p1_obs_tracks           = p1_obs_tracks,
  p2_obs_seasonal_density = p2_obs_seasonal_density,
  p3_woa_sst              = p3_woa_sst,
  p4_tag_ecdf             = p4_tag_ecdf,
  p5_sst_suitability      = p5_sst_suitability,
  p6_sim_seasonal_density = p6_sim_seasonal_density,
  p7_sim_monthly_density  = p7_sim_monthly_density,
  p8_box_transitions      = p8_box_transitions
)

# Optional: display all plots sequentially in active graphics device
# purrr::walk(plot_list, print)

# Save all plots as PNG files into the project plots directory
plot_dir <- file.path(drive_etp_dir, "plots")
dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)

purrr::iwalk(plot_list, function(p, name) {
  ggplot2::ggsave(
    filename = file.path(plot_dir, paste0(name, ".png")),
    plot = p,
    width = 9,
    height = 7,
    dpi = 300
  )
})
cat("Saved", length(plot_list), "plots to:", plot_dir, "\n")
