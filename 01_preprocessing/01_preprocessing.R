# ============================================================
# OECM preprocessing (Colombia) — build core GeoPackage + QA products
# ============================================================
# What this script does
#   1) Reads candidate OECM shapefiles (one OECM per .shp), unions and standardises geometry.
#   2) Assigns Department and Municipality (ADM2) by maximum overlap area.
#   3) Assigns biome attributes by maximum overlap area.
#   4) Writes a single GeoPackage with:
#        - OECMs_indicator_data (candidate OECMs + attributes)
#        - PAs_data             (protected areas; if provided)
#        - Biomas_data          (biomes; if provided)
#   5) Exports:
#        - A summary CSV of OECMs
#        - A QA map (OECMs + biome background + 20 km buffers)
#
# Important
#   - This repository should NOT version large GIS inputs/outputs (see .gitignore).
#   - Users must edit the paths in the configuration section below.
#
# Authors
#   Henry M. Garcia-Diego; Elkin A. Noguera Urbano
#   Instituto de Investigación de Recursos Biológicos Alexander von Humboldt (IAvH)
# ============================================================

# -----------------------------
# 0) Packages
# -----------------------------
pkgs <- c(
  "sf", "dplyr", "stringr", "purrr", "tools",
  "ggplot2", "ggrepel", "ggspatial", "RColorBrewer"
)

new <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(new)) install.packages(new, quiet = TRUE)

suppressPackageStartupMessages(
  lapply(pkgs, library, character.only = TRUE)
)

# -----------------------------
# 1) User configuration (EDIT ME)
# -----------------------------
# NOTE: These are local paths and must be edited by the user.
#       Large GIS inputs are not included in the GitHub repository.

# Project root (any location on your machine)
project_root <- "C:/path/to/your/local/oecm-evaluation-colombia"

# Inputs (raw data) — suggested structure
#   data/raw/oecm_shapes/          -> candidate OECM shapefiles (one per OECM)
#   data/raw/admin/COL_adm2.shp    -> ADM2 boundaries (dept/municipality)
#   data/raw/wdpa/WDPA_WDOECM.shp  -> protected areas
#   data/raw/biomes/Biomas.shp     -> biomes
data_raw_dir <- file.path(project_root, "data", "raw")

shp_dir    <- file.path(data_raw_dir, "oecm_shapes")
adm2_shp   <- file.path(data_raw_dir, "admin", "COL_adm2.shp")
pa_shp     <- file.path(data_raw_dir, "wdpa",  "WDPA_WDOECM.shp")
biomas_shp <- file.path(data_raw_dir, "biomes","Biomas.shp")

# Output folder (generated products)
#   outputs/01_preprocessing/Capas/    -> GeoPackage
#   outputs/01_preprocessing/Tablas/   -> tables
#   outputs/01_preprocessing/Graficas/ -> plots
base_dir <- file.path(project_root, "outputs", "01_preprocessing")

# Spatial reference system
target_epsg  <- 9377  # MAGNA-SIRGAS / Origen Nacional (metric CRS)

# -----------------------------
# 2) Create output structure
# -----------------------------
dir.create(base_dir, showWarnings = FALSE, recursive = TRUE)

dirs <- c("Capas", "Tablas", "Graficas")
purrr::walk(file.path(base_dir, dirs), ~ dir.create(.x, showWarnings = FALSE, recursive = TRUE))

gpkg_out <- file.path(base_dir, "Capas", "OECMs_PAs_COL.gpkg")
csv_dir  <- file.path(base_dir, "Tablas")
map_dir  <- file.path(base_dir, "Graficas")

layer_out <- "OECMs_indicator_data"

# -----------------------------
# 3) Basic input checks
# -----------------------------
stopifnot(dir.exists(shp_dir))
stopifnot(file.exists(adm2_shp))
# Protected areas and biomes are optional but recommended for the full workflow:
# stopifnot(file.exists(pa_shp))
# stopifnot(file.exists(biomas_shp))

# ============================================================
# 4) Read and standardise candidate OECMs
# ============================================================

# Parse ID and name from filename:
# expected patterns: "001_Name.shp" or "001-Name.shp"
parse_id_name <- function(filename_no_ext) {
  m <- stringr::str_match(filename_no_ext, "^\\s*(\\d+)\\s*[_-]\\s*(.+)$")
  if (is.na(m[1, 1])) list(ID = NA_integer_, Nombre = filename_no_ext)
  else list(ID = as.integer(m[1, 2]), Nombre = m[1, 3])
}

# Read and prepare a single OECM
read_one_oecm <- function(shp_path) {
  nm   <- tools::file_path_sans_ext(basename(shp_path))
  meta <- parse_id_name(nm)
  
  sf0 <- st_read(shp_path, quiet = TRUE) |>
    st_make_valid() |>
    st_collection_extract("POLYGON", warn = FALSE)
  
  # Union into one geometry per OECM
  sfu <- sf0 |> summarise(geometry = st_union(geometry), .groups = "drop")
  sfu$geometry <- st_cast(sfu$geometry, "MULTIPOLYGON")
  
  # Reproject to metric CRS
  sfu <- st_transform(sfu, target_epsg)
  
  area_ha <- as.numeric(st_area(sfu)) / 1e4
  
  sfu |> mutate(
    ID      = meta$ID,
    Nombre  = stringr::str_squish(meta$Nombre),
    Estado  = "Nominada",
    Area_ha = round(area_ha, 3),
    .before = 1
  )
}

# Read all OECM shapefiles
shps <- list.files(shp_dir, pattern = "\\.shp$", full.names = TRUE)
stopifnot(length(shps) > 0)

oecms_all <- purrr::map_dfr(shps, read_one_oecm)
oecms_all <- st_zm(oecms_all, drop = TRUE, what = "ZM")

# ============================================================
# 5) Add Department and Municipality (ADM2) by max overlap
# ============================================================
adm2 <- st_read(adm2_shp, quiet = TRUE) |> st_make_valid()
if (st_is_longlat(adm2)) adm2 <- st_transform(adm2, target_epsg)

adm2 <- dplyr::select(adm2, NAME_1, NAME_2, geometry)

# Track original rows
oecms_all$.oid <- seq_len(nrow(oecms_all))

inter <- suppressWarnings(st_intersection(oecms_all %>% dplyr::select(.oid), adm2))

if (nrow(inter) > 0) {
  inter$._area <- st_area(inter)
  best <- inter |>
    dplyr::group_by(.oid) |>
    dplyr::slice_max(._area, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    st_drop_geometry()
  
  oecms_all <- oecms_all |>
    dplyr::left_join(best |> dplyr::select(.oid, NAME_1, NAME_2), by = ".oid") |>
    dplyr::rename(Departamento = NAME_1, Municipio = NAME_2) |>
    dplyr::select(-.oid)
}

# ============================================================
# 6) Add biomes by max overlap area
# ============================================================
# Assumes the biomes layer includes:
#   - an id field named "id"
#   - a subregion field named "Subregion"
if (file.exists(biomas_shp)) {
  bio <- st_read(biomas_shp, quiet = TRUE) |> st_make_valid() |> st_transform(target_epsg)
  bio <- bio |> dplyr::rename(Bioma_ID = id, Bioma_Subregion = Subregion)
  
  bioma_inter <- suppressWarnings(
    st_intersection(oecms_all %>% dplyr::select(ID), bio %>% dplyr::select(Bioma_ID, Bioma_Subregion))
  )
  bioma_inter$area <- st_area(bioma_inter)
  
  best_bioma <- bioma_inter |>
    dplyr::group_by(ID) |>
    dplyr::slice_max(area, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    st_drop_geometry() |>
    dplyr::select(ID, Bioma_ID, Bioma_Subregion)
  
  oecms_all <- oecms_all |> dplyr::left_join(best_bioma, by = "ID")
}

# ============================================================
# 7) Write GeoPackage (OECMs + optional PAs + optional Biomes)
# ============================================================
st_write(
  oecms_all, gpkg_out,
  layer = layer_out, driver = "GPKG",
  delete_layer = TRUE, quiet = TRUE
)
message("✅ OECMs layer written: ", layer_out)

# Protected areas (optional)
if (file.exists(pa_shp)) {
  pa <- st_read(pa_shp, quiet = TRUE) |> st_make_valid() |> st_transform(target_epsg)
  st_write(
    pa, gpkg_out,
    layer = "PAs_data", driver = "GPKG",
    delete_layer = TRUE, quiet = TRUE
  )
  message("✅ Protected areas layer added: PAs_data")
} else {
  message("ℹ️ pa_shp not found. Skipping PAs_data.")
}

# Biomes layer (optional)
if (file.exists(biomas_shp)) {
  bio <- st_read(biomas_shp, quiet = TRUE) |>
    st_make_valid() |>
    st_transform(target_epsg) |>
    st_cast("MULTIPOLYGON")
  
  # Remove problematic/duplicate ID-like fields (common source of write issues)
  bad_fields <- c("fid", "FID", "OBJECTID", "ID", "id")
  bio <- bio[, !tolower(names(bio)) %in% tolower(bad_fields), drop = FALSE]
  bio$uid <- seq_len(nrow(bio))
  
  # If layer exists, attempt overwrite with GDAL
  try(
    sf::gdal_utils(
      "vectortranslate",
      source      = gpkg_out,
      destination = gpkg_out,
      options     = c("-nln", "Biomas_data", "-overwrite")
    ),
    silent = TRUE
  )
  
  st_write(bio, gpkg_out, layer = "Biomas_data", driver = "GPKG", append = FALSE)
  message("✅ Biomes layer added: Biomas_data")
} else {
  message("ℹ️ biomas_shp not found. Skipping Biomas_data.")
}

# ============================================================
# 8) Export summary table and QA map
# ============================================================
csv_out <- file.path(csv_dir, "OECMs_resumen.csv")
write.csv(st_drop_geometry(oecms_all), csv_out, row.names = FALSE)
message("✅ Summary table exported: ", csv_out)

# QA map: biomes background + 20 km buffers + OECMs + labels
# NOTE: This map assumes the biomes file has a field called "Subregion".
#       In this script, the object 'bio' used for plotting is the last read of biomes.
if (file.exists(biomas_shp)) {
  # Create 20 km buffer around OECMs
  buf20 <- st_buffer(oecms_all, dist = 20000)
  
  # Labels
  labs_pts <- st_point_on_surface(oecms_all)
  labs_df <- cbind(
    st_coordinates(labs_pts),
    st_drop_geometry(oecms_all[, c("ID", "Nombre")])
  )
  
  p <- ggplot() +
    geom_sf(data = bio, aes(fill = Subregion), color = "grey60", linewidth = 0.3) +
    scale_fill_brewer(palette = "Pastel1", name = "Biome subregion") +
    geom_sf(data = buf20, fill = NA, color = "goldenrod2", linewidth = 0.9) +
    geom_sf(data = oecms_all, fill = NA, color = "#d47f5d", linewidth = 1.1) +
    geom_label_repel(
      data = labs_df,
      aes(X, Y, label = ID),
      size = 3,
      box.padding = 0.25,
      label.size = 0.18,
      fill = "white",
      seed = 42,
      segment.color = "black",
      segment.size = 0.3
    ) +
    annotation_north_arrow(
      location = "tr", which_north = "true",
      style = north_arrow_fancy_orienteering
    ) +
    annotation_scale(location = "bl", width_hint = 0.3) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid       = element_blank(),
      panel.border     = element_rect(color = "black", fill = NA),
      plot.background  = element_rect(fill = "white", color = NA),
      plot.title       = element_text(face = "bold"),
      legend.position  = "right"
    ) +
    labs(
      title    = "Candidate OECMs (Colombia)",
      subtitle = "Biomes (pastel) and 20 km buffer (gold)",
      caption  = "Sources: MinAmbiente, WDPA; CRS: EPSG:9377"
    )
  
  map_out <- file.path(map_dir, "Mapa_OECMs_Biomas_Buffer20.png")
  ggsave(map_out, p, width = 10, height = 7, dpi = 300, bg = "white")
  message("✅ QA map saved: ", map_out)
} else {
  message("ℹ️ Biomes file not found. Skipping QA map.")
}

message("🎯 Preprocessing completed: GeoPackage + CSV + (optional) map ready.")

# ============================================================
# Troubleshooting
# ============================================================
## Add biomes layer to an existing GeoPackage (troubleshooting snippet)
##
## Use this only if writing `Biomas_data` into the GeoPackage fails due to file locks
## or layer overwrite issues.
##
## This block is intentionally NOT executed (if FALSE). Set to TRUE only when needed.

if (FALSE) {
  suppressPackageStartupMessages({
    library(sf); library(dplyr)
  })
  
  # --- EDIT paths as needed ---
  gpkg_out   <- "C:/path/to/your/local/OECMs_PAs_COL.gpkg"
  biomas_shp <- "C:/path/to/your/local/Biomas.shp"
  target_epsg <- 9377
  
  # 1) Read and prepare biomes
  bio <- st_read(biomas_shp, quiet = TRUE) |>
    st_make_valid() |>
    st_transform(target_epsg)
  
  # 2) Standardise geometry
  bio <- st_collection_extract(bio, "POLYGON", warn = FALSE) |>
    st_cast("MULTIPOLYGON")
  
  # 3) Drop conflicting fields
  bad_fields <- c("fid", "FID", "OBJECTID")
  bio <- bio[, !tolower(names(bio)) %in% tolower(bad_fields), drop = FALSE]
  
  # 4) Rename biome id if needed + create safe uid
  if ("id" %in% names(bio)) bio <- rename(bio, Bioma_ID = id)
  if ("ID" %in% names(bio)) bio <- rename(bio, Bioma_ID = ID)
  bio$bio_uid <- seq_len(nrow(bio))
  
  # 5) Rebuild sf object explicitly
  geom_col <- names(bio)[sapply(bio, inherits, "sfc")][1]
  bio <- st_as_sf(bio, sf_column_name = geom_col, crs = target_epsg)
  
  # 6) Release connections (important on Windows)
  sf::sf_use_s2(FALSE)
  invisible(gc())
  Sys.sleep(1)
  
  # 7) Write layer
  message("→ Adding layer 'Biomas_data' to existing GeoPackage...")
  try(sf::st_delete(dsn = gpkg_out, layer = "Biomas_data"), silent = TRUE)
  
  st_write(
    bio,
    dsn = gpkg_out,
    layer = "Biomas_data",
    driver = "GPKG",
    delete_layer = TRUE,
    quiet = FALSE
  )
  
  message("✅ Layer 'Biomas_data' added successfully to: ", gpkg_out)
}
