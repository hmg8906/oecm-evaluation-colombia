# =====================================================================
# 03 — OECM evaluation: tables & plots (post-processing)
# ---------------------------------------------------------------------
# What this script does
#   1) Builds an Excel workbook with one sheet per OECM (row-wise blue gradient)
#   2) Builds an Excel workbook with one sheet per indicator
#   3) Saves per-OECM bar plots (one folder per OECM; one PNG per indicator)
#   4) Saves per-indicator multi-OECM plots (one PNG per indicator)
#
# Inputs
#   - CSV: OECM_levels_stats.csv (OECM × indicator × level)
#   - GPKG: OECMs_PAs_COL.gpkg (for OECM_ID -> OECM_Name mapping)
#
# Outputs (default, repo-friendly)
#   - outputs/tables/OECM_result_by_omec.xlsx
#   - outputs/tables/OECM_result_by_indicator.xlsx
#   - outputs/figures/individuales/<OECM_Name>/*.png
#   - outputs/figures/por_indicador/*.png
#
# Notes
#   - This script keeps the indicator naming conventions used in the pipeline.
#   - Only paths and comments were adapted for GitHub/reproducibility.
# =====================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(purrr)
  library(readr); library(openxlsx); library(ggplot2); library(tibble)
  library(sf); library(viridisLite)
})

# ------------------------------------------------------------
# 0) Project root + configuration (generic / relative paths)
# ------------------------------------------------------------
# Assumption: run from repository root (recommended).
PROJECT_ROOT <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)

CFG <- list(
  # Inputs produced by script 02
  csv_levels = file.path(PROJECT_ROOT, "outputs", "tables", "OECM_levels_stats.csv"),
  
  # Vector source for OECM names (produced by script 01 and updated by script 02)
  gpkg_oecm  = file.path(PROJECT_ROOT, "data", "processed", "OECMs_PAs_COL.gpkg"),
  lyr_oecm   = "OECMs_indicator_data",
  id_field   = "ID",
  name_field = "Nombre",
  
  # Outputs
  out_tables_dir  = file.path(PROJECT_ROOT, "outputs", "tables"),
  out_fig_dir     = file.path(PROJECT_ROOT, "outputs", "figures"),
  out_fig_ind_dir = file.path(PROJECT_ROOT, "outputs", "figures", "individuales"),
  out_fig_mul_dir = file.path(PROJECT_ROOT, "outputs", "figures", "por_indicador")
)

# Fail early with clear messages
if (!file.exists(CFG$csv_levels)) stop("CSV not found: ", CFG$csv_levels, call. = FALSE)
if (!file.exists(CFG$gpkg_oecm))  stop("GeoPackage not found: ", CFG$gpkg_oecm, call. = FALSE)
if (!CFG$lyr_oecm %in% sf::st_layers(CFG$gpkg_oecm)$name) {
  stop("Layer not found in GeoPackage: ", CFG$lyr_oecm, call. = FALSE)
}

dir.create(CFG$out_tables_dir,  showWarnings = FALSE, recursive = TRUE)
dir.create(CFG$out_fig_dir,     showWarnings = FALSE, recursive = TRUE)
dir.create(CFG$out_fig_ind_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(CFG$out_fig_mul_dir, showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------
# 1) Read data
# ------------------------------------------------------------
raw <- read.csv(CFG$csv_levels, stringsAsFactors = FALSE)

# Basic validation
need_cols <- c("OECM_ID", "level", "indicator", "value")
miss_cols <- setdiff(need_cols, names(raw))
if (length(miss_cols)) stop("Missing column(s) in CSV: ", paste(miss_cols, collapse = ", "), call. = FALSE)

# Convert numeric value robustly (handles decimal comma)
raw$value <- suppressWarnings(as.numeric(str_replace(as.character(raw$value), ",", ".")))

# OECM names from GeoPackage
oecm_names <- sf::st_read(CFG$gpkg_oecm, layer = CFG$lyr_oecm, quiet = TRUE) |>
  sf::st_drop_geometry() |>
  dplyr::transmute(
    OECM_ID   = as.character(.data[[CFG$id_field]]),
    OECM_Name = as.character(.data[[CFG$name_field]])
  ) |>
  distinct(OECM_ID, .keep_all = TRUE)

# ------------------------------------------------------------
# 2) Levels and indicator dictionaries (kept consistent)
# ------------------------------------------------------------
level_display <- c(
  "OMEC"             = "OMEC",
  "Adjacent"         = "Adyacente",
  "Close_reference"  = "Cercano",
  "Far_reference"    = "Lejano",
  "Biome4_PAs_OECMs" = "Bioma"
)
level_order  <- c("OMEC","Adyacente","Cercano","Lejano","Bioma")

# Plot palette by level (unchanged)
level_colors <- setNames(
  c("#d47f5d", "#e8dd68", "#a9d474", "#478050", "#093f54"),
  level_order
)

# Indicator labels (kept as-is for stakeholder-facing outputs)
mean_labels <- c(
  "IHEH_2015"                  = "Índice espacial de huella humana (2015)",
  "IHEH_2022"                  = "Índice espacial de huella humana (2022)",
  "red_list_ecosystems"        = "Ecosistemas amenazados (Lista Roja)",
  "underepresented_ecosystems" = "Ecosistemas subrepresentados",
  "corredores2020"             = "Corredores (potencial 2020)",
  "agb_carbon"                 = "Carbono en biomasa aérea",
  "carbono_organico_suelo"     = "Carbono orgánico del suelo",
  "soc_dif_hi"                 = "Secuestro de carbono en suelo",
  "se_pollination"             = "Servicio de polinización",
  "rendimiento_hidrico"        = "Rendimiento hídrico",
  "vocc85_rev"                 = "Estabilidad climática",
  "threatened_richness2018"    = "Riqueza de especies amenazadas",
  "endemic_richness2018"       = "Riqueza de especies endémicas"
)

delta_labels <- c(
  "IHEH_change_2015_2022"      = "Cambio de IEHU 2015→2022"
)

coverage_labels <- c(
  "paramos2021"                = "Páramos (2021)",
  "bst2020"                    = "Bosque seco tropical (2020)",
  "humedal_ramsar"             = "Humedales / RAMSAR",
  "kba_aica"                   = "Áreas clave para la biodiversidad (KBA/AICA)",
  "afro_communities"           = "Consejos comunitarios afro",
  "resguardos_indigenas"       = "Resguardos indígenas",
  "reservas_campesinas"        = "Zonas de reserva campesina",
  "fsii_hi_gt14"               = "Bosques de alta integridad (FSII>14)",
  "wild_IHEH0"                 = "Áreas silvestres (IHEH≈0)"
)

# Build indicator key -> label map matching the pipeline naming
ind_map <- c(
  setNames(unname(mean_labels), paste0(names(mean_labels), "_mean_full")),
  setNames(unname(mean_labels), paste0(names(mean_labels), "_mean_adjacent")),
  setNames(unname(delta_labels), paste0(names(delta_labels), "_full")),
  setNames(unname(delta_labels), paste0(names(delta_labels), "_adjacent")),
  setNames(unname(coverage_labels), paste0(names(coverage_labels), "_coverage_full")),
  setNames(unname(coverage_labels), paste0(names(coverage_labels), "_coverage_adjacent"))
)

# ------------------------------------------------------------
# 3) Prepare analysis dataframe
# ------------------------------------------------------------
df <- raw %>%
  mutate(
    OECM_ID      = as.character(OECM_ID),
    level_disp   = level_display[level],
    master_label = ind_map[indicator]
  ) %>%
  filter(!is.na(level_disp), !is.na(master_label)) %>%
  transmute(
    OECM_ID,
    level = factor(level_disp, levels = level_order),
    master_label,
    value
  ) %>%
  left_join(oecm_names, by = "OECM_ID") %>%
  mutate(
    OECM_Name = ifelse(is.na(OECM_Name) | trimws(OECM_Name) == "",
                       paste0("OECM_", OECM_ID), OECM_Name)
  )

# Quick diagnostic
print(table(df$level, useNA = "ifany"))

# ------------------------------------------------------------
# 4) Utility functions (safe sheet names & filenames)
# ------------------------------------------------------------
safe_sheet <- function(x) {
  x <- gsub("[^A-Za-z0-9_]", "_", x)
  substr(x, 1, 31)
}

safe_sheet_unique <- function(base_name, existing, max_len = 31) {
  name <- safe_sheet(base_name)
  if (name %in% existing) {
    i <- 2
    while (paste0(substr(name, 1, max_len - nchar(i) - 1), "_", i) %in% existing) i <- i + 1
    name <- paste0(substr(name, 1, max_len - nchar(i) - 1), "_", i)
  }
  name
}

safe_filename <- function(x) {
  # iconv may return NA on some systems; fall back to original
  x2 <- suppressWarnings(iconv(x, to = "ASCII//TRANSLIT"))
  if (is.na(x2)) x2 <- x
  x2 <- gsub("[^A-Za-z0-9_]+", "_", x2)
  x2 <- gsub("_+", "_", x2)
  gsub("^_|_$", "", x2)
}

# ------------------------------------------------------------
# 5) Excel by OECM (row-wise blue gradient)
# ------------------------------------------------------------
wb_by_omec <- createWorkbook()

# Blue palette (light -> dark); row-wise conditional colourScale
gradient_pal <- colorRampPalette(c("#08519C", "#4292C6", "#C6DBEF", "#F7FBFF"))(100)

# Indicators where "lower is better", so invert palette for visual meaning
invertidos <- c(
  "Índice espacial de huella humana (2015)",
  "Índice espacial de huella humana (2022)",
  "Cambio de IEHU 2015→2022",
  "Corredores (potencial 2020)"
)

for (oid in unique(df$OECM_ID)) {
  
  sub <- df %>%
    filter(OECM_ID == oid) %>%
    select(master_label, level, value) %>%
    pivot_wider(names_from = level, values_from = value, values_fill = NA_real_) %>%
    {
      # Ensure all level columns exist (stable output structure)
      for (nm in c("OMEC","Adyacente","Cercano","Lejano","Bioma"))
        if (!nm %in% names(.)) .[[nm]] <- NA_real_
      .
    } %>%
    select(any_of(c("master_label","OMEC","Adyacente","Cercano","Lejano","Bioma"))) %>%
    mutate(OECM_Name = unique(df$OECM_Name[df$OECM_ID == oid])) %>%
    relocate(OECM_Name, .after = master_label)
  
  # Round numeric columns only
  num_cols <- sapply(sub, is.numeric)
  sub[num_cols] <- lapply(sub[num_cols], function(x) round(x, 2))
  
  sh <- safe_sheet(paste0("OECM_", oid))
  addWorksheet(wb_by_omec, sh)
  writeData(wb_by_omec, sh, sub)
  
  # Apply conditional formatting row-by-row
  df_temp <- sub
  num_cols_idx <- which(sapply(df_temp, is.numeric))
  
  if (length(num_cols_idx) > 0 && nrow(df_temp) > 0) {
    for (r in 2:(nrow(df_temp) + 1)) {
      vals <- as.numeric(df_temp[r - 1, num_cols_idx])
      if (all(is.na(vals))) next
      vals <- vals[is.finite(vals)]
      if (!length(vals)) next
      
      minv <- min(vals, na.rm = TRUE)
      maxv <- max(vals, na.rm = TRUE)
      
      # Guard rail: colourScale may error when min == max
      if (!is.finite(minv) || !is.finite(maxv) || isTRUE(all.equal(minv, maxv))) next
      
      pal <- gradient_pal
      if (df_temp$master_label[r - 1] %in% invertidos) pal <- rev(pal)
      cols_fmt <- pal[c(1, 50, 100)]
      
      conditionalFormatting(
        wb_by_omec, sh,
        cols = num_cols_idx, rows = r,
        type = "colourScale",
        style = cols_fmt,
        min = minv, max = maxv
      )
    }
  }
  
  setColWidths(wb_by_omec, sh, cols = 1:ncol(df_temp), widths = 14)
}

saveWorkbook(
  wb_by_omec,
  file.path(CFG$out_tables_dir, "OECM_result_by_omec.xlsx"),
  overwrite = TRUE
)
message("✅ Excel with one sheet per OECM created: outputs/tables/OECM_result_by_omec.xlsx")

# ------------------------------------------------------------
# 6) Excel by indicator (one sheet per indicator)
# ------------------------------------------------------------
wb_ind <- createWorkbook()

mk_table_indicator <- function(lbl) {
  
  tb <- df %>%
    filter(master_label == lbl) %>%
    select(OECM_ID, OECM_Name, level, value) %>%
    group_by(OECM_ID, OECM_Name, level) %>%
    summarise(value = mean(value, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = level, values_from = value, values_fill = NA_real_) %>%
    arrange(OECM_Name)
  
  # Coverage indicators -> express as %
  if (grepl("cobertura|coverage|porcentaje|Páramos|Bosque|Humedales|Zonas|Áreas", lbl, ignore.case = TRUE)) {
    tb <- tb %>% mutate(across(all_of(level_order), ~ round(.x * 100, 1)))
  } else {
    tb <- tb %>% mutate(across(all_of(level_order), ~ round(.x, 2)))
  }
  
  sh <- safe_sheet_unique(lbl, names(wb_ind))
  addWorksheet(wb_ind, sh)
  writeData(wb_ind, sh, tb)
}

all_labels <- sort(unique(df$master_label))
invisible(purrr::walk(all_labels, mk_table_indicator))

excel_out <- file.path(CFG$out_tables_dir, "OECM_result_by_indicator.xlsx")
saveWorkbook(wb_ind, excel_out, overwrite = TRUE)
message("✅ Excel with one sheet per indicator created: outputs/tables/OECM_result_by_indicator.xlsx")

# ------------------------------------------------------------
# 7) Plots: individual and multi-OECM
# ------------------------------------------------------------

# Individual plots: one folder per OECM, one PNG per indicator
plot_one_omec <- function(lbl, oid, oname) {
  
  sub <- df %>%
    filter(OECM_ID == oid, master_label == lbl) %>%
    group_by(level) %>%
    summarise(value = mean(value, na.rm = TRUE), .groups = "drop") %>%
    mutate(level = factor(level, levels = level_order))
  
  if (!nrow(sub)) return(invisible(NULL))
  
  is_cov <- grepl("cobertura|coverage|porcentaje|Páramos|Bosque|Humedales|Zonas|Áreas",
                  lbl, ignore.case = TRUE)
  
  sub <- sub %>%
    mutate(val_plot = if (is_cov) value * 100 else value) %>%
    filter(is.finite(val_plot))
  
  if (!nrow(sub)) return(invisible(NULL))
  
  p <- ggplot(sub, aes(x = level, y = val_plot, fill = level)) +
    geom_col(width = 0.5) +
    scale_fill_manual(values = level_colors, guide = "none") +
    labs(
      title = oname,
      subtitle = lbl,
      x = NULL,
      y = if (is_cov) paste0(lbl, " (%)") else lbl
    ) +
    theme_minimal(base_size = 15) +
    theme(
      panel.grid = element_blank(),
      panel.border = element_rect(color = "black", fill = NA),
      axis.text.x = element_text(face = "bold"),
      axis.title.y = element_text(face = "bold")
    )
  
  dir_omec <- file.path(CFG$out_fig_ind_dir, safe_filename(oname))
  dir.create(dir_omec, showWarnings = FALSE, recursive = TRUE)
  
  ggsave(
    file.path(dir_omec, paste0(safe_filename(lbl), ".png")),
    plot = p, width = 8, height = 4, dpi = 300, bg = "white"
  )
}

for (lbl in all_labels) {
  sub_lbl <- df %>% filter(master_label == lbl)
  for (oid in unique(sub_lbl$OECM_ID)) {
    oname <- unique(sub_lbl$OECM_Name[sub_lbl$OECM_ID == oid])[1]
    if (is.na(oname) || oname == "") oname <- paste0("OECM_", oid)
    plot_one_omec(lbl, oid, oname)
  }
}
message("✅ Individual plots written to: outputs/figures/individuales/")

# Multi-OECM plots: one PNG per indicator
plot_indicator_all_omecs <- function(lbl){
  
  sub <- df %>%
    filter(master_label == lbl, level %in% level_order) %>%
    group_by(OECM_ID, OECM_Name, level) %>%
    summarise(value = mean(value, na.rm = TRUE), .groups = "drop") %>%
    mutate(level = factor(level, levels = level_order))
  
  if (!nrow(sub)) return(invisible(NULL))
  
  is_cov <- grepl("cobertura|coverage|porcentaje|Páramos|Bosque|Humedales|Zonas|Áreas",
                  lbl, ignore.case = TRUE)
  
  sub <- sub %>%
    mutate(val_plot = if (is_cov) value * 100 else value) %>%
    filter(is.finite(val_plot))
  
  if (!nrow(sub)) return(invisible(NULL))
  
  # Stable order by numeric OECM_ID (as in the original)
  id_order <- sub %>%
    distinct(OECM_ID, OECM_Name) %>%
    arrange(suppressWarnings(as.numeric(OECM_ID))) %>%
    pull(OECM_Name)
  
  sub$OECM_Name <- factor(sub$OECM_Name, levels = id_order)
  
  p <- ggplot(sub, aes(x = val_plot, y = OECM_Name, fill = level)) +
    geom_col(position = position_dodge(width = 0.7), width = 0.65) +
    scale_fill_manual(values = level_colors, name = NULL) +
    labs(
      title = lbl,
      x = if (is_cov) paste0(lbl, " (%)") else lbl,
      y = NULL
    ) +
    theme_minimal(base_size = 14) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.border = element_rect(color = "black", fill = NA),
      axis.text.y = element_text(face = "bold"),
      axis.title.x = element_text(face = "bold"),
      legend.position = "top"
    )
  
  ggsave(
    file.path(CFG$out_fig_mul_dir, paste0(safe_filename(lbl), "_TODAS_OMECS.png")),
    plot = p,
    width = 12,
    height = max(4, 0.35 * length(id_order) + 1.5),
    dpi = 300,
    bg = "white"
  )
}

purrr::walk(all_labels, plot_indicator_all_omecs)
message("✅ Multi-OECM plots written to: outputs/figures/por_indicador/")
