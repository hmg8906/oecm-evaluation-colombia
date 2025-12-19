# =======================================================================
# 02 — OECM evaluation pipeline (baseline) using exactextractr
# -----------------------------------------------------------------------
# What this script does
#   1) Reads OECMs, PAs and Biomes from a single GeoPackage; validates key fields.
#   2) Assigns a biome to OECMs and PAs using centroid + buffer (fallback: nearest biome).
#   3) Builds reference zones:
#        - Adjacent (dynamic buffer): min( sqrt(area/pi), 10 km )
#        - Close reference: 20 km buffer
#        - Far reference: 50 km buffer
#   4) Tags PAs with lists of nearby OECM IDs (Close/Far) via robust intersections.
#   5) (Optional) Recomputes baseline indicators for PAs using exactextractr.
#   6) Computes indicators for OECMs and Adjacent zones:
#        - Continuous rasters: weighted mean by coverage_fraction
#        - Binary/threshold rasters: coverage = Σ( predicate(values) * coverage_fraction ) / Σ(coverage_fraction on valid cells)
#   7) Builds a long table of results by level:
#        level ∈ {OMEC, Adjacent, Close_reference, Far_reference, Biome4_PAs_OECMs}
#   8) Writes updated layers to the GeoPackage and exports OECM_levels_stats.csv.
#
# Key principles (do not change raster grids)
#   - Rasters are NOT reprojected/resampled.
#   - Polygons are transformed to the raster CRS before extraction (poly_in_crs()).
#
# Performance
#   - Multi-threading is supported by exactextractr; enable via:
#       Sys.setenv(EXACTEXTRACTR_NUM_THREADS = parallel::detectCores())
#   - Adjust memory threshold with options(exactextractr.max_cells_in_memory = ...).
#
# Notes
#   - "wild_IHEH0" is treated as IHEH ≈ 0 using a tolerance (default 1e-6).
#   - For binary rasters, presence is value == 1; all other values (incl. NA) are absence.
#
# Repository structure expectation (recommended)
#   data/processed/OECMs_PAs_COL.gpkg
#   data/rasters/indicators/*.tif
#   outputs/tables/
#
# =======================================================================

suppressPackageStartupMessages({
  library(sf); library(raster); library(exactextractr)
  library(dplyr); library(tidyr); library(stringr); library(purrr); library(tibble)
  library(openxlsx); library(readr)
})

# -----------------------------------------------------------------------
# Performance (optional, recommended on multi-core machines)
# -----------------------------------------------------------------------
options(exactextractr.max_cells_in_memory = 5e7)
Sys.setenv(EXACTEXTRACTR_NUM_THREADS = parallel::detectCores())

# -----------------------------------------------------------------------
# 0) Project paths (generic / relative)
# -----------------------------------------------------------------------
# Assumption: you run this script from the repository root (recommended).
# If not, set PROJECT_ROOT manually to the repo root.
PROJECT_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)

# -----------------------------------------------------------------------
# 1) Central configuration (edit only this block)
# -----------------------------------------------------------------------
CFG <- list(
  # ---- Single GeoPackage and layer names ----
  gpkg       = file.path(PROJECT_ROOT, "data", "processed", "OECMs_PAs_COL.gpkg"),
  lyr_oecm   = "OECMs_indicator_data",
  lyr_pa     = "PAs_indicators_data",
  lyr_biome  = "Biomas_data",
  
  # ---- Raster directory (indicator inputs) ----
  ind_dir    = file.path(PROJECT_ROOT, "data", "rasters", "indicators"),
  
  # ---- Working CRS (metric) ----
  epsg_m     = 9377,  # MAGNA-SIRGAS / Origen-Nacional (Colombia)
  
  # ---- Biome assignment parameters ----
  biome_centroid_buffer_m = 1000,  # centroid buffer to stabilise biome assignment
  
  # ---- Critical fields ----
  PA_ID_FIELD        = "WDPAID",
  OECM_ID_FIELD      = "ID",
  OECM_NAME_FIELD    = "Nombre",
  OECM_ESTADO_FIELD  = "Estado",
  OECM_ESTADO_VALUE  = "Nominada",
  BIOME_ID_FIELD     = "Bioma_ID",
  BIOME_SUBREG_FIELD = "Subregion",
  
  # ---- Buffer distances (metres) ----
  close_dist_m = 20000,
  far_dist_m   = 50000,
  adj_max_m    = 10000,
  
  # ---- Execution toggles ----
  RUN_BASELINE_PA   = FALSE,  # TRUE only if you need to recompute PA indicators
  SAVE_WORKBOOKS    = FALSE,  # optional
  SAVE_LEVELS_CSV   = TRUE,   # needed for 03_postprocessing
  
  # ---- Outputs ----
  tables_dir        = file.path(PROJECT_ROOT, "outputs", "tables")
)

dir.create(CFG$tables_dir, showWarnings = FALSE, recursive = TRUE)

# Helper: raster path
rp <- function(x) file.path(CFG$ind_dir, x)

# -----------------------------------------------------------------------
# 2) Simple assertions (clear errors)
# -----------------------------------------------------------------------
assert_file <- function(path, label = "File") {
  if (!file.exists(path)) stop(label, " not found: ", path, call. = FALSE)
}
assert_layer <- function(gpkg, layer) {
  layers <- tryCatch(sf::st_layers(gpkg)$name, error = function(e) character(0))
  if (!layer %in% layers) stop("Layer not found in GeoPackage: ", layer, call. = FALSE)
}
assert_cols <- function(x, cols, obj_name = "object") {
  miss <- setdiff(cols, names(x))
  if (length(miss)) stop("Missing column(s) in ", obj_name, ": ", paste(miss, collapse = ", "), call. = FALSE)
}

assert_file(CFG$gpkg, "GeoPackage")
assert_layer(CFG$gpkg, CFG$lyr_oecm)
assert_layer(CFG$gpkg, CFG$lyr_pa)
assert_layer(CFG$gpkg, CFG$lyr_biome)

# -----------------------------------------------------------------------
# 3) Indicator lists (keep names consistent with downstream scripts)
# -----------------------------------------------------------------------
MEAN_INDICATORS <- list(
  list(key="IHEH_2022_mean",                  files=rp("IHEH_2022.tif"),                               method="mean"),
  list(key="IHEH_2015_mean",                  files=rp("IHEH_2015.tif"),                               method="mean"),
  list(key="IHEH_change_2015_2022",           files=c(rp("IHEH_2022.tif"), rp("IHEH_2015.tif")),       method="delta"),
  list(key="red_list_ecosystems_mean",        files=rp("red_list_ecosystems_COL.tif"),                 method="mean"),
  list(key="underepresented_ecosystems_mean", files=rp("underepresented_ecosystems_COL.tif"),          method="mean"),
  list(key="corredores2020_mean",             files=rp("corredores2020_COL.tif"),                      method="mean"),
  list(key="agb_carbon_mean",                 files=rp("agb_carbon_COL.tif"),                          method="mean"),
  list(key="carbono_organico_suelo_mean",     files=rp("carbono_organico_suelo_COL.tif"),              method="mean"),
  list(key="soc_dif_hi_mean",                 files=rp("soc_dif_hi_COL.tif"),                          method="mean"),
  list(key="se_pollination_mean",             files=rp("se_pollination_COL.tif"),                      method="mean"),
  list(key="rendimiento_hidrico_mean",        files=rp("rendimiento_hidrico_total_ano_medio_COL.tif"), method="mean"),
  list(key="vocc85_rev_mean",                 files=rp("vocc85_rev_COL.tif"),                          method="mean"),
  list(key="threatened_richness2018_mean",    files=rp("threatened_richness2018_COL.tif"),             method="mean"),
  list(key="endemic_richness2018_mean",       files=rp("endemic_richness2018_COL.tif"),                method="mean")
)

COVERAGE_INDICATORS <- list(
  list(key="paramos2021",            files=rp("paramos2021_COL.tif"),          kind="binary"),
  list(key="bst2020",                files=rp("bst2020_COL.tif"),              kind="binary"),
  list(key="humedal_ramsar",         files=rp("wetland_ramsar_COL.tif"),       kind="binary"),
  list(key="kba_aica",               files=rp("kba_aica_global_COL.tif"),      kind="binary"),
  list(key="afro_communities",       files=rp("afro_communities2023_COL.tif"), kind="binary"),
  list(key="resguardos_indigenas",   files=rp("resguardos_indg_2023_COL.tif"), kind="binary"),
  list(key="reservas_campesinas",    files=rp("peasants_zone2023_COL.tif"),    kind="binary"),
  list(key="fsii_hi_gt14",           files=rp("fsii_hi.tif"),                  kind="threshold", op="gt", thr=14),
  list(key="wild_IHEH0",             files=rp("IHEH_2022.tif"),                kind="eq_zero",   tol=1e-6)
)

# Optional but helpful: check raster files exist up-front (fails early, fails clearly)
invisible(lapply(MEAN_INDICATORS, function(ind) {
  invisible(lapply(ind$files, assert_file, label = "Raster"))
}))
invisible(lapply(COVERAGE_INDICATORS, function(ind) {
  invisible(lapply(ind$files, assert_file, label = "Raster"))
}))

# -----------------------------------------------------------------------
# 4) exactextractr helpers (logic unchanged)
# -----------------------------------------------------------------------
poly_in_crs <- function(g, r) {
  sf::st_transform(sf::st_zm(g, drop = TRUE, what = "ZM"), raster::projection(r))
}

wmean_extract <- function(r, g, show_progress = TRUE) {
  exactextractr::exact_extract(
    r, g,
    function(values, coverage_fractions) {
      stats::weighted.mean(values, coverage_fractions, na.rm = TRUE)
    },
    progress = show_progress
  )
}

sum_extract <- function(r, g, pred_fun, show_progress = TRUE) {
  exactextractr::exact_extract(
    r, g,
    function(values, coverage_fractions) {
      sum(pred_fun(values) * coverage_fractions, na.rm = TRUE)
    },
    progress = show_progress
  )
}

count_valid <- function(r, g, show_progress = TRUE) {
  exactextractr::exact_extract(
    r, g,
    function(values, coverage_fractions) {
      sum(coverage_fractions[!is.na(values)])
    },
    progress = show_progress
  )
}

add_mean_indicators <- function(sf_obj, suffix){
  for (ind in MEAN_INDICATORS) {
    if (ind$method == "mean") {
      r  <- raster::raster(ind$files)
      pr <- poly_in_crs(sf_obj, r)
      sf_obj[[paste0(ind$key, "_", suffix)]] <- as.numeric(wmean_extract(r, pr))
    } else if (ind$method == "delta") {
      r2 <- raster::raster(ind$files[1])
      r1 <- raster::raster(ind$files[2])
      p2 <- poly_in_crs(sf_obj, r2)
      p1 <- poly_in_crs(sf_obj, r1)
      m2 <- wmean_extract(r2, p2)
      m1 <- wmean_extract(r1, p1)
      sf_obj[[paste0(ind$key, "_", suffix)]] <- as.numeric(m2) - as.numeric(m1)
    } else {
      stop("Unsupported mean method: ", ind$method)
    }
  }
  sf_obj
}

add_coverage_indicators <- function(sf_obj, suffix){
  for (ind in COVERAGE_INDICATORS) {
    r  <- raster::raster(ind$files)
    pr <- poly_in_crs(sf_obj, r)
    
    if (ind$kind == "binary") {
      s <- sum_extract(r, pr, function(v) as.numeric(v == 1))
      c <- count_valid(r, pr)
      
    } else if (ind$kind == "threshold") {
      if (isTRUE(ind$op == "gt")) {
        s <- sum_extract(r, pr, function(v) as.numeric(v > ind$thr))
      } else if (isTRUE(ind$op == "ge")) {
        s <- sum_extract(r, pr, function(v) as.numeric(v >= ind$thr))
      } else stop("Unsupported operator: use 'gt' or 'ge'")
      c <- count_valid(r, pr)
      
    } else if (ind$kind == "eq_zero") {
      tol <- if (is.null(ind$tol)) 0 else ind$tol
      s <- sum_extract(r, pr, function(v) as.numeric(v <= tol))
      c <- count_valid(r, pr)
      
    } else stop("Unsupported kind: ", ind$kind)
    
    sf_obj[[paste0(ind$key, "_sum_",      suffix)]]   <- as.numeric(s)
    sf_obj[[paste0(ind$key, "_count_",    suffix)]]   <- as.numeric(c)
    sf_obj[[paste0(ind$key, "_coverage_", suffix)]]   <- ifelse(c > 0, as.numeric(s)/as.numeric(c), NA_real_)
  }
  sf_obj
}

# Subset of PAs for each reference level with respect to one OECM row
get_pa_subset <- function(pa_df, level, om_row, cfg = CFG){
  oid <- as.character(om_row[[cfg$OECM_ID_FIELD]][1])
  if (level == "Close_reference") {
    pat <- paste0("(^|,)", stringr::fixed(oid), "($|,)")
    dplyr::filter(pa_df, !is.na(Close_OECM_IDs) & stringr::str_detect(Close_OECM_IDs, pat))
  } else if (level == "Far_reference") {
    pat <- paste0("(^|,)", stringr::fixed(oid), "($|,)")
    dplyr::filter(pa_df, !is.na(Far_OECM_IDs) & stringr::str_detect(Far_OECM_IDs, pat))
  } else if (level == "Biome4_PAs_OECMs") {
    dplyr::filter(pa_df, Biome_Subregion == om_row$Biome_Subregion[1])
  } else stop("Invalid level: ", level)
}

agg_mean_pa <- function(pa_sel, col){
  if (!nrow(pa_sel) || is.null(col) || !col %in% names(pa_sel)) return(NA_real_)
  mean(pa_sel[[col]], na.rm = TRUE)
}

agg_cov_pa <- function(pa_sel, stem){
  s_col <- paste0(stem, "_sum_full")
  c_col <- paste0(stem, "_count_full")
  if (!nrow(pa_sel) || !(s_col %in% names(pa_sel)) || !(c_col %in% names(pa_sel))) return(NA_real_)
  s <- sum(pa_sel[[s_col]], na.rm = TRUE)
  c <- sum(pa_sel[[c_col]], na.rm = TRUE)
  if (c > 0) s / c else NA_real_
}

robust_intersects <- function(A, B, tol_m = 0.5, prec_m = 1){
  A1 <- A |> st_make_valid() |> st_buffer(0) |> st_set_precision(prec_m)
  B1 <- B |> st_make_valid() |> st_buffer(0) |> st_set_precision(prec_m)
  idx <- st_intersects(A1, B1)
  if (all(lengths(idx) == 0L)) idx <- st_is_within_distance(A1, B1, dist = tol_m)
  idx
}

assign_biome_by_centroid_buffer <- function(g, bio, id_field, subreg_field, buffer_m){
  n <- nrow(g)
  out_id  <- rep(NA_character_, n)
  out_sub <- rep(NA_character_, n)
  cents <- st_centroid(g)
  bufs  <- st_buffer(cents, dist = buffer_m)
  for (i in seq_len(n)){
    bi <- tryCatch(
      suppressWarnings(st_intersection(st_make_valid(bufs[i,]), bio[, c(id_field, subreg_field)])),
      error = function(e) sf::st_sf()
    )
    if (nrow(bi) > 0){
      bi$int_area <- as.numeric(st_area(bi))
      j <- which.max(bi$int_area)
      out_id[i]  <- as.character(bi[[id_field]][j])
      out_sub[i] <- as.character(bi[[subreg_field]][j])
    } else {
      ni <- st_nearest_feature(cents[i,], bio)
      out_id[i]  <- as.character(bio[[id_field]][ni])
      out_sub[i] <- as.character(bio[[subreg_field]][ni])
    }
  }
  list(id = out_id, sub = out_sub)
}

# -----------------------------------------------------------------------
# 5) Read + validate + biome + buffers + PA tagging
# -----------------------------------------------------------------------
message("▶️ Reading layers and validating fields...")

oecm <- st_read(CFG$gpkg, layer = CFG$lyr_oecm, quiet = TRUE) |>
  st_make_valid() |> st_collection_extract("POLYGON", warn = FALSE) |>
  st_cast("MULTIPOLYGON") |> st_transform(CFG$epsg_m)

pa <- st_read(CFG$gpkg, layer = CFG$lyr_pa, quiet = TRUE) %>%
  st_make_valid() %>% st_collection_extract("POLYGON", warn = FALSE) %>%
  st_cast("MULTIPOLYGON") %>% st_transform(CFG$epsg_m) %>%
  dplyr::mutate(WDPAID = as.character(.data[[CFG$PA_ID_FIELD]]))

bio <- st_read(CFG$gpkg, layer = CFG$lyr_biome, quiet = TRUE) |>
  st_make_valid() |> st_collection_extract("POLYGON", warn = FALSE) |>
  st_cast("MULTIPOLYGON") |> st_transform(CFG$epsg_m)

assert_cols(pa,   c(CFG$PA_ID_FIELD), "PAs layer")
assert_cols(oecm, c(CFG$OECM_ID_FIELD, CFG$OECM_NAME_FIELD, CFG$OECM_ESTADO_FIELD), "OECMs layer")
assert_cols(bio,  c(CFG$BIOME_ID_FIELD, CFG$BIOME_SUBREG_FIELD), "Biomes layer")

message("▶️ Assigning biome (centroid + buffer, fallback: nearest biome)...")
bio_o <- assign_biome_by_centroid_buffer(oecm, bio, CFG$BIOME_ID_FIELD, CFG$BIOME_SUBREG_FIELD, CFG$biome_centroid_buffer_m)
oecm$Biome_ID        <- bio_o$id
oecm$Biome_Subregion <- bio_o$sub

bio_p <- assign_biome_by_centroid_buffer(pa, bio, CFG$BIOME_ID_FIELD, CFG$BIOME_SUBREG_FIELD, CFG$biome_centroid_buffer_m)
pa$Biome_ID        <- bio_p$id
pa$Biome_Subregion <- bio_p$sub

message("▶️ Building buffers (adjacent dynamic, close, far)...")
oecm_focal <- oecm |> dplyr::filter(.data[[CFG$OECM_ESTADO_FIELD]] == CFG$OECM_ESTADO_VALUE)
oecm_focal$area_m2      <- as.numeric(st_area(oecm_focal))
oecm_focal$buffer_adj_m <- pmin(sqrt(oecm_focal$area_m2 / pi), CFG$adj_max_m)

adjacent_oecm <- st_buffer(oecm_focal, dist = oecm_focal$buffer_adj_m) |>
  dplyr::select(dplyr::all_of(c(CFG$OECM_ID_FIELD, CFG$OECM_NAME_FIELD, CFG$OECM_ESTADO_FIELD, "Biome_Subregion", "buffer_adj_m")))

close_buf <- st_buffer(oecm_focal, dist = CFG$close_dist_m) |>
  dplyr::select(dplyr::all_of(c(CFG$OECM_ID_FIELD, CFG$OECM_NAME_FIELD, CFG$OECM_ESTADO_FIELD, "Biome_Subregion")))

far_buf <- st_buffer(oecm_focal, dist = CFG$far_dist_m) |>
  dplyr::select(dplyr::all_of(c(CFG$OECM_ID_FIELD, CFG$OECM_NAME_FIELD, CFG$OECM_ESTADO_FIELD, "Biome_Subregion")))

message("▶️ Tagging PAs by intersection with Close/Far reference buffers...")
idx_c <- robust_intersects(pa, close_buf, tol_m = 0.5, prec_m = 1)
pairs_c <- tibble(PA_i = rep(seq_len(nrow(pa)), lengths(idx_c)),
                  OECM_i = unlist(idx_c)) |>
  dplyr::mutate(PA_ID  = pa$WDPAID[PA_i],
                OECM_ID= as.character(close_buf[[CFG$OECM_ID_FIELD]][OECM_i]))

idx_f <- robust_intersects(pa, far_buf, tol_m = 0.5, prec_m = 1)
pairs_f <- tibble(PA_i = rep(seq_len(nrow(pa)), lengths(idx_f)),
                  OECM_i = unlist(idx_f)) |>
  dplyr::mutate(PA_ID  = pa$WDPAID[PA_i],
                OECM_ID= as.character(far_buf[[CFG$OECM_ID_FIELD]][OECM_i]))

close_by_pa <- pairs_c |>
  dplyr::distinct(PA_ID, OECM_ID) |>
  dplyr::group_by(PA_ID) |>
  dplyr::summarise(
    Close_OECM_IDs = str_c(sort(unique(OECM_ID)), collapse = ","),
    Close_OECM_n   = dplyr::n_distinct(OECM_ID),
    .groups = "drop"
  )

far_by_pa <- pairs_f |>
  dplyr::distinct(PA_ID, OECM_ID) |>
  dplyr::group_by(PA_ID) |>
  dplyr::summarise(
    Far_OECM_IDs = str_c(sort(unique(OECM_ID)), collapse = ","),
    Far_OECM_n   = dplyr::n_distinct(OECM_ID),
    .groups = "drop"
  )

pa_out <- pa %>%
  dplyr::rename(PA_ID = !!CFG$PA_ID_FIELD) %>%
  dplyr::mutate(PA_ID = as.character(PA_ID)) %>%
  dplyr::select(-dplyr::matches("^Close_OECM"), -dplyr::matches("^Far_OECM")) %>%
  dplyr::left_join(close_by_pa, by = "PA_ID") %>%
  dplyr::left_join(far_by_pa,   by = "PA_ID")

# -----------------------------------------------------------------------
# 6) (Optional) Baseline indicators for PAs (exactextractr)
# -----------------------------------------------------------------------
if (isTRUE(CFG$RUN_BASELINE_PA)) {
  message("▶️ Computing PA indicators (baseline) using exactextractr...")
  pa_out <- add_mean_indicators(pa_out, "full")
  pa_out <- add_coverage_indicators(pa_out, "full")
  message("✅ PA baseline computed in-memory.")
} else {
  message("ℹ️ RUN_BASELINE_PA = FALSE → keeping existing PA indicators from layer: ", CFG$lyr_pa)
}

st_write(pa_out, CFG$gpkg, layer = CFG$lyr_pa, driver = "GPKG",
         delete_layer = TRUE, quiet = TRUE)
message("✅ Updated PAs written to GeoPackage layer: ", CFG$lyr_pa)

# -----------------------------------------------------------------------
# 7) Indicators for OECMs and Adjacent zones
# -----------------------------------------------------------------------
message("▶️ Computing indicators for OECMs (full)...")
oecm <- add_mean_indicators(oecm, "full")
oecm <- add_coverage_indicators(oecm, "full")

message("▶️ Computing indicators for Adjacent zones (adjacent)...")
adjacent_oecm <- add_mean_indicators(adjacent_oecm, "adjacent")
adjacent_oecm <- add_coverage_indicators(adjacent_oecm, "adjacent")

# Save updated geometries and buffers into the same GeoPackage
st_write(adjacent_oecm, CFG$gpkg, layer = "OECM_adjacent_dynamic",
         driver = "GPKG", delete_layer = TRUE, quiet = TRUE)
st_write(close_buf,     CFG$gpkg, layer = "OECM_close_buffer_20km",
         driver = "GPKG", delete_layer = TRUE, quiet = TRUE)
st_write(far_buf,       CFG$gpkg, layer = "OECM_far_buffer_50km",
         driver = "GPKG", delete_layer = TRUE, quiet = TRUE)
st_write(oecm,          CFG$gpkg, layer = CFG$lyr_oecm,
         driver = "GPKG", delete_layer = TRUE, quiet = TRUE)
message("✅ Zones and OECM indicators written to GeoPackage.")

# -----------------------------------------------------------------------
# 8) Long table by levels (OMEC/Adjacent/Close/Far/Biome)
# -----------------------------------------------------------------------
message("▶️ Building long table by analysis level...")

mean_stems <- c(
  "IHEH_2022","IHEH_2015","red_list_ecosystems","underepresented_ecosystems",
  "corredores2020","agb_carbon","carbono_organico_suelo","soc_dif_hi",
  "se_pollination","rendimiento_hidrico","vocc85_rev",
  "threatened_richness2018","endemic_richness2018"
)
cov_stems <- c(
  "paramos2021","bst2020","humedal_ramsar","kba_aica",
  "afro_communities","resguardos_indigenas","reservas_campesinas",
  "fsii_hi_gt14","wild_IHEH0"
)

pa_base <- pa_out %>% st_drop_geometry()

compute_levels_for_one <- function(o_id){
  om <- oecm %>% dplyr::filter(.data[[CFG$OECM_ID_FIELD]] == o_id)
  stopifnot(nrow(om) == 1)
  adj_row <- adjacent_oecm %>% dplyr::filter(.data[[CFG$OECM_ID_FIELD]] == o_id)
  out <- list()
  
  # ---- OMEC ----
  for (st in mean_stems){
    col <- paste0(st, "_mean_full")
    if (col %in% names(oecm)) out[[length(out)+1]] <-
        tibble(OECM_ID=o_id,
               OECM_Name=as.character(om[[CFG$OECM_NAME_FIELD]][1]),
               level="OMEC", indicator=col, value=as.numeric(om[[col]]))
  }
  if ("IHEH_change_2015_2022_full" %in% names(oecm)) {
    out[[length(out)+1]] <- tibble(
      OECM_ID=o_id,
      OECM_Name=as.character(om[[CFG$OECM_NAME_FIELD]][1]),
      level="OMEC", indicator="IHEH_change_2015_2022_full",
      value=as.numeric(om$IHEH_change_2015_2022_full)
    )
  }
  for (st in cov_stems){
    col <- paste0(st, "_coverage_full")
    if (col %in% names(oecm)) out[[length(out)+1]] <-
        tibble(OECM_ID=o_id,
               OECM_Name=as.character(om[[CFG$OECM_NAME_FIELD]][1]),
               level="OMEC", indicator=col, value=as.numeric(om[[col]]))
  }
  
  # ---- Adjacent ----
  if (nrow(adj_row) == 1){
    for (st in mean_stems){
      col <- paste0(st, "_mean_adjacent")
      if (col %in% names(adjacent_oecm)) out[[length(out)+1]] <-
          tibble(OECM_ID=o_id,
                 OECM_Name=as.character(om[[CFG$OECM_NAME_FIELD]][1]),
                 level="Adjacent", indicator=col, value=as.numeric(adj_row[[col]]))
    }
    if ("IHEH_change_2015_2022_adjacent" %in% names(adjacent_oecm)) {
      out[[length(out)+1]] <- tibble(
        OECM_ID=o_id,
        OECM_Name=as.character(om[[CFG$OECM_NAME_FIELD]][1]),
        level="Adjacent", indicator="IHEH_change_2015_2022_adjacent",
        value=as.numeric(adj_row$IHEH_change_2015_2022_adjacent)
      )
    }
    for (st in cov_stems){
      col <- paste0(st, "_coverage_adjacent")
      if (col %in% names(adjacent_oecm)) out[[length(out)+1]] <-
          tibble(OECM_ID=o_id,
                 OECM_Name=as.character(om[[CFG$OECM_NAME_FIELD]][1]),
                 level="Adjacent", indicator=col, value=as.numeric(adj_row[[col]]))
    }
  }
  
  # ---- Close / Far / Biome references (aggregated from complete PAs) ----
  for (lvl in c("Close_reference","Far_reference","Biome4_PAs_OECMs")){
    pa_sel <- get_pa_subset(pa_base, lvl, om, CFG)
    
    # Continuous indicators: simple mean across selected PAs
    for (st in mean_stems){
      col_pa <- paste0(st, "_mean_full")
      val <- agg_mean_pa(pa_sel, col_pa)
      if (!is.na(val)) out[[length(out)+1]] <-
        tibble(OECM_ID=o_id,
               OECM_Name=as.character(om[[CFG$OECM_NAME_FIELD]][1]),
               level=lvl, indicator=col_pa, value=val)
    }
    
    # Delta IHEH (2015→2022) for references
    m2022 <- agg_mean_pa(pa_sel, "IHEH_2022_mean_full")
    m2015 <- agg_mean_pa(pa_sel, "IHEH_2015_mean_full")
    if (is.finite(m2022) && is.finite(m2015)) {
      out[[length(out)+1]] <- tibble(
        OECM_ID=o_id,
        OECM_Name=as.character(om[[CFG$OECM_NAME_FIELD]][1]),
        level=lvl, indicator="IHEH_change_2015_2022_full", value=m2022 - m2015
      )
    }
    
    # Coverage indicators: Σsum / Σcount across selected PAs
    for (st in cov_stems){
      val <- agg_cov_pa(pa_sel, st)
      if (!is.na(val)) out[[length(out)+1]] <-
          tibble(OECM_ID=o_id,
                 OECM_Name=as.character(om[[CFG$OECM_NAME_FIELD]][1]),
                 level=lvl, indicator=paste0(st,"_coverage_full"), value=val)
    }
  }
  
  dplyr::bind_rows(out)
}

all_ids <- oecm_focal[[CFG$OECM_ID_FIELD]] %>% as.character()
OECM_levels_stats <- purrr::map_dfr(all_ids, compute_levels_for_one) %>%
  dplyr::mutate(level = factor(level, levels = c("OMEC","Adjacent","Close_reference","Far_reference","Biome4_PAs_OECMs"))) %>%
  dplyr::arrange(OECM_ID, indicator, level)

# -----------------------------------------------------------------------
# 9) Exports
# -----------------------------------------------------------------------
if (isTRUE(CFG$SAVE_LEVELS_CSV)) {
  csv_levels <- file.path(CFG$tables_dir, "OECM_levels_stats.csv")
  readr::write_csv(OECM_levels_stats, csv_levels)
  message("✅ Levels CSV exported to: ", csv_levels)
}

if (isTRUE(CFG$SAVE_WORKBOOKS)) {
  xlsx_path <- file.path(CFG$tables_dir, "OECM_levels_stats.xlsx")
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "All")
  openxlsx::writeData(wb, "All", OECM_levels_stats)
  
  safe_sheet <- function(x) substr(gsub("[^A-Za-z0-9_]", "_", x), 1, 31)
  for (oid in unique(OECM_levels_stats$OECM_ID)) {
    nm <- safe_sheet(paste0("OECM_", oid))
    openxlsx::addWorksheet(wb, nm)
    openxlsx::writeData(wb, nm, dplyr::filter(OECM_levels_stats, OECM_ID == oid))
  }
  openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
  message("✅ Levels XLSX exported to: ", xlsx_path)
}

message("🎉 02_evaluation pipeline finished successfully.")
