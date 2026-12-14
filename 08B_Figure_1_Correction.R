
# ============================================================
# GBM-CNS5 PROJECT
# 08B_Figure_1_Correction.R
#
# Corrected data acquisition and integration workflow
#
# Brennan et al. (2013) removed.
# de Mendonca et al. (2025) included as secondary IDH source.
# Previous study benchmarking shown separately.
#
# Original patient classifications remain unchanged.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(openxlsx)
library(grid)

# ============================================================
# 1. INPUT AND OUTPUT
# ============================================================

resource_file <- file.path(
  "09_Final_Resource",
  "GBM_CNS5_Final_Resource.xlsx"
)

output_dir <- "07_Figures/Data_Descriptor"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

data_dir <- file.path(
  output_dir,
  "Figure_Source_Data"
)

dir.create(
  data_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ============================================================
# 2. COPY RESOURCE LOCALLY
# ============================================================

local_file <- tempfile(fileext = ".xlsx")

stopifnot(
  file.copy(
    resource_file,
    local_file,
    overwrite = TRUE
  )
)

resource <- read.xlsx(
  local_file,
  sheet = "Complete_Patient_Resource"
)

# ============================================================
# 3. EXTRACT POPULATION COUNTS
# ============================================================

n_total <- nrow(resource)

n_gbm <- sum(
  resource$GDC_Project == "TCGA-GBM",
  na.rm = TRUE
)

n_lgg <- sum(
  resource$GDC_Project == "TCGA-LGG",
  na.rm = TRUE
)

assessed <- resource$Final_Classification !=
  "Not_Assessed"

stopifnot(!anyNA(assessed))

n_assessed <- sum(assessed)

n_unassessed <- sum(!assessed)

n_gbm_assessed <- sum(
  resource$GDC_Project == "TCGA-GBM" &
    assessed
)

n_lgg_assessed <- sum(
  resource$GDC_Project == "TCGA-LGG" &
    assessed
)

coverage <- 100 * n_assessed / n_total

n_principal <- sum(
  resource$Frozen_Principal_GBM == TRUE,
  na.rm = TRUE
)

n_conservative <- sum(
  resource$Frozen_Conservative_GBM == TRUE,
  na.rm = TRUE
)

# ============================================================
# 4. QUALITY CONTROL
# ============================================================

stopifnot(

  n_total == 1133,

  !anyDuplicated(resource$Patient_ID),

  n_gbm == 617,

  n_lgg == 516,

  n_gbm + n_lgg == n_total,

  n_assessed == 1122,

  n_unassessed == 11,

  n_gbm_assessed == 606,

  n_lgg_assessed == 516,

  n_gbm_assessed +
    n_lgg_assessed == n_assessed,

  n_principal == 387,

  n_conservative == 357
)

cat("Population counts verified successfully.\n")

# ============================================================
# 5. FORMATTING
# ============================================================

fmt <- function(x) {

  format(
    x,
    big.mark = ",",
    scientific = FALSE,
    trim = TRUE
  )
}

coverage_label <- sprintf(
  "%.2f%%",
  coverage
)

# Correct spelling with Unicode characters

mendonca <- "de Mendon\u00e7a"

# ============================================================
# 6. FIGURE COLOURS
# ============================================================

col_gbm <- "#DCE8F6"

col_lgg <- "#F8E9D1"

col_neutral <- "#EDF2F7"

col_green <- "#DCEFE5"

col_supported <- "#C9E5D6"

col_unassessed <- "#E7E9EC"

col_border <- "#53616E"

col_text <- "#19232D"

# ============================================================
# 7. COORDINATE FUNCTIONS
# ============================================================

# Coordinates are expressed on a 0-100 scale.
# Origin is the top-left corner.

ux <- function(x) {
  unit(x / 100, "npc")
}

uy <- function(y) {
  unit(1 - y / 100, "npc")
}

# ============================================================
# 8. DRAWING FUNCTIONS
# ============================================================

draw_box <- function(
    x, y, w, h,
    heading,
    body = "",
    fill = col_neutral,
    heading_size = 13,
    body_size = 11
) {

  grid.rect(

    x = ux(x),

    y = uy(y),

    width = unit(w / 100, "npc"),

    height = unit(h / 100, "npc"),

    gp = gpar(

      fill = fill,

      col = col_border,

      lwd = 1.2
    )
  )

  if (body == "") {

    grid.text(

      heading,

      x = ux(x),

      y = uy(y),

      gp = gpar(

        fontsize = heading_size,

        fontface = "bold",

        fontfamily = "sans",

        col = col_text
      )
    )

  } else {

    # Arrange heading and body as one vertically
    # centred text block to prevent overlap.

    pushViewport(

      viewport(

        x = ux(x),

        y = uy(y),

        width = unit(w / 100, "npc"),

        height = unit(h / 100, "npc")
      )
    )

    heading_grob <- textGrob(

      heading,

      gp = gpar(

        fontsize = heading_size,

        fontface = "bold",

        fontfamily = "sans",

        col = col_text
      )
    )

    body_grob <- textGrob(

      body,

      gp = gpar(

        fontsize = body_size,

        lineheight = 1.15,

        fontfamily = "sans",

        col = col_text
      )
    )

    heading_height <- grobHeight(heading_grob)

    body_height <- grobHeight(body_grob)

    gap <- unit(2.2, "mm")

    total_height <- heading_height +
      gap + body_height

    grid.text(

      heading,

      x = unit(0.5, "npc"),

      y = unit(0.5, "npc") +
        total_height / 2 -
        heading_height / 2,

      gp = gpar(

        fontsize = heading_size,

        fontface = "bold",

        fontfamily = "sans",

        col = col_text
      )
    )

    grid.text(

      body,

      x = unit(0.5, "npc"),

      y = unit(0.5, "npc") -
        total_height / 2 +
        body_height / 2,

      gp = gpar(

        fontsize = body_size,

        lineheight = 1.15,

        fontfamily = "sans",

        col = col_text
      )
    )

    popViewport()
  }
}

# Draw a connector without an arrowhead.

draw_line <- function(x, y) {

  grid.lines(

    x = ux(x),

    y = uy(y),

    gp = gpar(

      col = col_border,

      lwd = 1.2,

      lineend = "butt"
    )
  )
}

# Draw a connector with a single terminal arrow.

draw_arrow <- function(x, y) {

  grid.lines(

    x = ux(x),

    y = uy(y),

    arrow = grid::arrow(

      length = unit(2.8, "mm"),

      type = "closed",

      ends = "last"
    ),

    gp = gpar(

      col = col_border,

      fill = col_border,

      lwd = 1.2,

      lineend = "butt"
    )
  )
}

# ============================================================
# 9. DRAW CORRECTED FIGURE 1
# ============================================================

draw_figure1 <- function() {

  grid.newpage()

  grid.rect(

    gp = gpar(

      fill = "white",

      col = NA
    )
  )

  # ----------------------------------------------------------
  # CONNECTORS
  # All connectors are horizontal or vertical.
  # ----------------------------------------------------------

  # Original TCGA projects to GDC inventory

  draw_line(
    c(25, 25),
    c(9, 11)
  )

  draw_line(
    c(75, 75),
    c(9, 11)
  )

  draw_line(
    c(25, 75),
    c(11, 11)
  )

  draw_arrow(
    c(50, 50),
    c(11, 13)
  )

  # GDC inventory to assessed and unassessed

  draw_line(
    c(50, 50),
    c(20, 22)
  )

  draw_line(
    c(26, 76),
    c(22, 22)
  )

  draw_arrow(
    c(26, 26),
    c(22, 25)
  )

  draw_arrow(
    c(76, 76),
    c(22, 25)
  )

  # Assessed population to evidence acquisition

  draw_arrow(
    c(26, 26, 50, 50),
    c(34, 36, 36, 38)
  )

  # Evidence acquisition to three data sources

  draw_line(
    c(50, 50),
    c(44, 46)
  )

  draw_line(
    c(17, 83),
    c(46, 46)
  )

  draw_arrow(
    c(17, 17),
    c(46, 49)
  )

  draw_arrow(
    c(50, 50),
    c(46, 49)
  )

  draw_arrow(
    c(83, 83),
    c(46, 49)
  )

  # Evidence sources to integration

  draw_line(
    c(17, 17),
    c(59, 61)
  )

  draw_line(
    c(83, 83),
    c(59, 61)
  )

  draw_line(
    c(17, 83),
    c(61, 61)
  )

  draw_arrow(
    c(50, 50),
    c(59, 64)
  )

  # Integrated evidence to classification

  draw_arrow(
    c(50, 50),
    c(72, 76)
  )

  # Classification to validation and benchmarking

  draw_line(
    c(50, 50),
    c(83, 86)
  )

  draw_line(
    c(26, 74),
    c(86, 86)
  )

  draw_arrow(
    c(26, 26),
    c(86, 89)
  )

  draw_arrow(
    c(74, 74),
    c(86, 89)
  )

  # ----------------------------------------------------------
  # BOX 1: TCGA-GBM
  # ----------------------------------------------------------

  draw_box(

    x = 25,
    y = 5.5,
    w = 42,
    h = 7,

    heading = "TCGA-GBM",

    body = paste0(
      fmt(n_gbm),
      " registered patients"
    ),

    fill = col_gbm
  )

  # ----------------------------------------------------------
  # BOX 2: TCGA-LGG
  # ----------------------------------------------------------

  draw_box(

    x = 75,
    y = 5.5,
    w = 42,
    h = 7,

    heading = "TCGA-LGG",

    body = paste0(
      fmt(n_lgg),
      " registered patients"
    ),

    fill = col_lgg
  )

  # ----------------------------------------------------------
  # BOX 3: GDC POPULATION
  # ----------------------------------------------------------

  draw_box(

    x = 50,
    y = 16.5,
    w = 60,
    h = 7,

    heading = "GDC case inventory",

    body = paste0(
      fmt(n_total),
      " unique patients"
    )
  )

  # ----------------------------------------------------------
  # BOX 4: ASSESSED PATIENTS
  # ----------------------------------------------------------

  draw_box(

    x = 26,
    y = 29.5,
    w = 46,
    h = 9,

    heading = "Assessed population",

    body = paste0(

      fmt(n_assessed),

      " patients (",

      coverage_label,

      ")\n",

      n_gbm_assessed,

      " TCGA-GBM + ",

      n_lgg_assessed,

      " TCGA-LGG"
    ),

    fill = col_green
  )

  # ----------------------------------------------------------
  # BOX 5: NOT ASSESSED
  # ----------------------------------------------------------

  draw_box(

    x = 76,
    y = 29.5,
    w = 42,
    h = 9,

    heading = paste0(
      "Not assessed: ",
      n_unassessed,
      " patients"
    ),

    body = "Disease type not reported in GDC",

    fill = col_unassessed
  )

  # ----------------------------------------------------------
  # BOX 6: EVIDENCE ACQUISITION
  # ----------------------------------------------------------

  draw_box(

    x = 50,
    y = 41,
    w = 60,
    h = 6,

    heading = "Patient-level evidence acquisition",

    fill = col_gbm
  )

  # ----------------------------------------------------------
  # BOX 7: CECCARELLI
  # ----------------------------------------------------------

  draw_box(

    x = 17,
    y = 54,
    w = 30,
    h = 10,

    heading = "Ceccarelli et al. (2016)",

    body = paste(

      "Curated histological and",

      "molecular annotations",

      sep = "\n"
    ),

    heading_size = 12,

    body_size = 10.5
  )

  # ----------------------------------------------------------
  # BOX 8: CBIOPORTAL
  # ----------------------------------------------------------

  draw_box(

    x = 50,
    y = 54,
    w = 30,
    h = 10,

    heading = "cBioPortal PanCancer Atlas",

    body = paste(

      "Clinical, mutation, sequencing",

      "and copy-number evidence",

      sep = "\n"
    ),

    heading_size = 12,

    body_size = 10.5
  )

  # ----------------------------------------------------------
  # BOX 9: DE MENDONCA
  # ----------------------------------------------------------

  draw_box(

    x = 83,
    y = 54,
    w = 30,
    h = 10,

    heading = paste0(
      mendonca,
      " et al. (2025)"
    ),

    body = paste(

      "Additional published",

      "IDH annotations",

      "Secondary evidence review",

      sep = "\n"
    ),

    heading_size = 12,

    body_size = 10.5
  )

  # ----------------------------------------------------------
  # BOX 10: DIAGNOSTIC EVIDENCE INTEGRATION
  # ----------------------------------------------------------

  draw_box(

    x = 50,
    y = 68,
    w = 80,
    h = 8,

    heading = "Patient-level diagnostic evidence integration",

    body = paste(

      "TCGA patient identifier matching",

      "Evidence provenance, reconciliation and uncertainty",

      sep = "\n"
    ),

    fill = col_gbm
  )

  # ----------------------------------------------------------
  # BOX 11: WHO CNS5 CLASSIFICATION
  # ----------------------------------------------------------

  draw_box(

    x = 50,
    y = 79.5,
    w = 80,
    h = 7,

    heading = "WHO CNS5-aligned operational classification",

    body = paste0(

      fmt(n_assessed),

      " assessed patients"
    ),

    fill = col_supported
  )

  # ----------------------------------------------------------
  # BOX 12: TECHNICAL VALIDATION
  # ----------------------------------------------------------

  draw_box(

    x = 26,
    y = 94,
    w = 46,
    h = 10,

    heading = "Technical validation",

    body = paste(

      "Population coverage and diagnostic evidence audit",

      "Resource integrity and cohort freeze",

      sep = "\n"
    ),

    fill = col_green,

    heading_size = 12,

    body_size = 10.5
  )

  # ----------------------------------------------------------
  # BOX 13: PREVIOUS STUDY BENCHMARKING
  # ----------------------------------------------------------

  draw_box(

    x = 74,
    y = 94,
    w = 46,
    h = 10,

    heading = "Previous study benchmarking",

    body = paste(

      "Zakharova et al. (2023)",

      paste0(mendonca, " et al. (2025)"),

      "Patient-level classification comparison",

      sep = "\n"
    ),

    fill = col_neutral,

    heading_size = 12,

    body_size = 10.5
  )
}

# ============================================================
# 10. EXPORT CORRECTED FIGURE
# ============================================================

filename <- file.path(

  output_dir,

  "Figure_1_Data_Integration_Workflow_Corrected"
)

# Vector PDF with Unicode support

grDevices::cairo_pdf(

  filename = paste0(filename, ".pdf"),

  width = 14,

  height = 15,

  family = "sans"
)

draw_figure1()

dev.off()

# High-resolution PNG

png(

  paste0(filename, ".png"),

  width = 14,

  height = 15,

  units = "in",

  res = 600,

  bg = "white"
)

draw_figure1()

dev.off()

# High-resolution TIFF

tiff(

  paste0(filename, ".tiff"),

  width = 14,

  height = 15,

  units = "in",

  res = 600,

  compression = "lzw",

  bg = "white"
)

draw_figure1()

dev.off()

# ============================================================
# 11. EXPORT FIGURE SOURCE DATA
# ============================================================

population_data <- data.frame(

  Population = c(

    "GDC registered patients",

    "TCGA-GBM registered",

    "TCGA-LGG registered",

    "Assessed patients",

    "TCGA-GBM assessed",

    "TCGA-LGG assessed",

    "Not assessed",

    "Principal GBM",

    "Conservative GBM"
  ),

  Patients = c(

    n_total,

    n_gbm,

    n_lgg,

    n_assessed,

    n_gbm_assessed,

    n_lgg_assessed,

    n_unassessed,

    n_principal,

    n_conservative
  )
)

write.csv(

  population_data,

  file.path(

    data_dir,

    "Figure_1_Corrected_Population.csv"
  ),

  row.names = FALSE
)

source_roles <- data.frame(

  Source = c(

    "GDC",

    "Ceccarelli et al. (2016)",

    "cBioPortal PanCancer Atlas",

    paste0(mendonca, " et al. (2025)"),

    "Zakharova et al. (2023)",

    paste0(mendonca, " et al. (2025)")
  ),

  Stage = c(

    "Population inventory",

    "Diagnostic evidence integration",

    "Diagnostic evidence integration",

    "Targeted secondary evidence review",

    "Previous study benchmarking",

    "Previous study benchmarking"
  ),

  Contribution = c(

    "Official TCGA patient inventory",

    "Curated histological and molecular annotations",

    "Clinical, mutation, sequencing and copy-number data",

    "Additional published IDH annotations",

    "Patient-level classification comparison",

    "Patient-level classification comparison"
  )
)

write.csv(

  source_roles,

  file.path(

    data_dir,

    "Figure_1_Corrected_Data_Sources.csv"
  ),

  row.names = FALSE,

  fileEncoding = "UTF-8"
)

# ============================================================
# 12. VERIFY OUTPUT FILES
# ============================================================

output_files <- paste0(

  filename,

  c(".pdf", ".png", ".tiff")
)

stopifnot(

  all(file.exists(output_files)),

  all(file.info(output_files)$size > 0)
)

print(

  file.info(output_files)[
    , c("size", "mtime")
  ]
)

# Display and open corrected figure

if (interactive()) {

  draw_figure1()
}

if (.Platform$OS.type == "windows") {

  shell.exec(

    normalizePath(
      paste0(filename, ".png")
    )
  )
}

# ============================================================
# 13. FINAL REPORT
# ============================================================

cat("\n============================================\n")

cat("CORRECTED FIGURE 1 GENERATED\n")

cat("============================================\n")

cat("GDC population:", n_total, "\n")

cat("Assessed population:", n_assessed, "\n")

cat("Population coverage:", coverage_label, "\n")

cat("Not assessed:", n_unassessed, "\n")

cat("Principal GBM:", n_principal, "\n")

cat("Conservative GBM:", n_conservative, "\n")

cat("\nBrennan et al. (2013) removed.\n")

cat(
  "Additional published IDH evidence source included.\n"
)

cat(
  "Diagnostic integration and benchmarking separated.\n"
)

cat("\nOriginal Figure 1 preserved.\n")

cat("Frozen patient classifications unchanged.\n")

cat("\nOUTPUT DIRECTORY:\n")

cat(output_dir, "\n")

cat("============================================\n")
