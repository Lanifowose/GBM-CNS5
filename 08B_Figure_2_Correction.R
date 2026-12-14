
# ============================================================
# GBM-CNS5 PROJECT
# 08B_Figure_2_Correction.R
#
# Final publication Figure 2
# WHO CNS5-aligned operational classification workflow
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

# Local temporary copy to avoid network-drive errors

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
# 2. EXTRACT VERIFIED CLASSIFICATION COUNTS
# ============================================================

class_counts <- table(
  resource$Final_Classification
)

n_total <- nrow(resource)

n_supported <- as.integer(
  class_counts["CNS5_GBM_Supported"]
)

n_provisional <- as.integer(
  class_counts["CNS5_GBM_Provisional"]
)

n_non_gbm <- as.integer(
  class_counts["Non_GBM"]
)

n_unresolved <- as.integer(
  class_counts["Unresolved"]
)

n_unassessed <- as.integer(
  class_counts["Not_Assessed"]
)

n_assessed <- n_total - n_unassessed

n_conservative <- sum(
  resource$Frozen_Conservative_GBM == TRUE,
  na.rm = TRUE
)

n_withheld <- n_supported - n_conservative

# ============================================================
# 3. EXTRACT CLASSIFICATION REASONS
# ============================================================

reason_count <- function(category, reason) {

  sum(
    resource$Final_Classification == category &
      resource$Final_Classification_Reason == reason,
    na.rm = TRUE
  )
}

# NON-GBM

n_idh_mutant <- reason_count(
  "Non_GBM",
  "Documented IDH-mutant status"
)

n_h3_hotspot <- reason_count(
  "Non_GBM",
  "Defining H3 hotspot detected"
)

# PROVISIONAL GBM

n_missing_h3 <- reason_count(
  "CNS5_GBM_Provisional",
  "Missing H3 diagnostic evidence"
)

n_alternative <- reason_count(
  "CNS5_GBM_Provisional",
  "Alternative diagnosis or clinical conflict requires review"
)

n_other_h3 <- reason_count(
  "CNS5_GBM_Provisional",
  "Nonhotspot H3 variant requires review"
)

n_chr7_10 <- reason_count(
  "CNS5_GBM_Provisional",
  "Potentially decisive chromosome 7/10 methodology unverified"
)

n_secondary_idh <- reason_count(
  "CNS5_GBM_Provisional",
  "Published IDH wildtype annotation pending verification"
)

n_adult_context <- reason_count(
  "CNS5_GBM_Provisional",
  "Adult clinical context not established"
)

# UNRESOLVED

n_insufficient_idh <- reason_count(
  "Unresolved",
  "Insufficient IDH evidence"
)

n_no_feature <- reason_count(
  "Unresolved",
  "No qualifying GBM feature observed"
)

n_idh_conflict <- reason_count(
  "Unresolved",
  "IDH variant or discordant evidence requires review"
)

# ============================================================
# 4. QUALITY CONTROL
# ============================================================

stopifnot(

  n_total == 1133,

  !anyDuplicated(resource$Patient_ID),

  n_assessed == 1122,

  n_supported == 387,

  n_provisional == 127,

  n_non_gbm == 462,

  n_unresolved == 146,

  n_unassessed == 11,

  n_conservative == 357,

  n_withheld == 30,

  n_idh_mutant + n_h3_hotspot ==
    n_non_gbm,

  sum(
    n_missing_h3,
    n_alternative,
    n_other_h3,
    n_chr7_10,
    n_secondary_idh,
    n_adult_context
  ) == n_provisional,

  sum(
    n_insufficient_idh,
    n_no_feature,
    n_idh_conflict
  ) == n_unresolved,

  sum(
    n_supported,
    n_provisional,
    n_non_gbm,
    n_unresolved
  ) == n_assessed
)

cat("All classification counts verified.\n")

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

pct_conservative <- sprintf(
  "%.2f%%",
  100 * n_conservative / n_supported
)

pct_withheld <- sprintf(
  "%.2f%%",
  100 * n_withheld / n_supported
)

# ============================================================
# 6. FIGURE COLOURS
# ============================================================

col_input <- "#DCE8F6"
col_decision <- "#EDF2F7"
col_supported <- "#C9E5D6"
col_provisional <- "#F8E9D1"
col_unresolved <- "#E7E9EC"
col_non_gbm <- "#DCE8F6"
col_border <- "#53616E"
col_text <- "#19232D"
col_arrow <- "#485461"

# ============================================================
# 7. DRAWING FUNCTIONS
# ============================================================

# Coordinates use a 0-100 layout.
# The origin is the top-left corner.

ux <- function(x) {
  unit(x / 100, "npc")
}

uy <- function(y) {
  unit(1 - y / 100, "npc")
}

draw_box <- function(
    x, y, w, h,
    heading,
    body = "",
    fill = col_decision,
    heading_size = 12,
    body_size = 10.5
) {

  grid.rect(

    x = ux(x),

    y = uy(y),

    width = unit(w / 100, "npc"),

    height = unit(h / 100, "npc"),

    gp = gpar(
      fill = fill,
      col = col_border,
      lwd = 1.1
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

    grid.text(

      heading,

      x = ux(x),

      y = uy(y - h / 2 + 1.9),

      just = c("centre", "top"),

      gp = gpar(
        fontsize = heading_size,
        fontface = "bold",
        fontfamily = "sans",
        col = col_text
      )
    )

    grid.text(

      body,

      x = ux(x),

      y = uy(y + 1),

      gp = gpar(
        fontsize = body_size,
        lineheight = 1.2,
        fontfamily = "sans",
        col = col_text
      )
    )
  }
}

# Draw connectors with an arrowhead
# only at the final destination.

draw_arrow <- function(x, y) {

  grid.lines(

    x = ux(x),

    y = uy(y),

    arrow = grid::arrow(
      length = unit(2.5, "mm"),
      type = "closed",
      ends = "last"
    ),

    gp = gpar(
      col = col_arrow,
      fill = col_arrow,
      lwd = 1.2,
      lineend = "butt"
    )
  )
}

# Draw shared connector without arrowhead.

draw_line <- function(x, y) {

  grid.lines(

    x = ux(x),

    y = uy(y),

    gp = gpar(
      col = col_arrow,
      lwd = 1.2
    )
  )
}

# Decision labels are drawn separately
# so they cannot overlap connectors.

draw_label <- function(
    x, y, label,
    size = 10
) {

  grid.text(

    label,

    x = ux(x),

    y = uy(y),

    gp = gpar(
      fontsize = size,
      fontface = "bold",
      fontfamily = "sans",
      col = col_arrow
    )
  )
}

# ============================================================
# 8. FINAL FIGURE LAYOUT
# ============================================================

draw_figure2 <- function() {

  grid.newpage()

  grid.rect(
    gp = gpar(
      fill = "white",
      col = NA
    )
  )

  # ----------------------------------------------------------
  # CONNECTORS
  # ----------------------------------------------------------

  # Complete GDC population to assessed population

  draw_arrow(
    c(25, 25),
    c(10, 14)
  )

  # Complete population to unassessed cases

  draw_arrow(
    c(46, 51),
    c(6, 6)
  )

  # Assessed population to exclusion decision

  draw_arrow(
    c(25, 25),
    c(22, 26)
  )

  # Defining exclusion evidence present

  draw_arrow(
    c(46, 51),
    c(31, 31)
  )

  # No defining exclusion identified

  draw_arrow(
    c(25, 25),
    c(36, 41)
  )

  # Supported requirements not satisfied.
  # One horizontal arrow, no corner attachment.

  draw_arrow(
    c(46, 51),
    c(49, 49)
  )

  # Supported requirements satisfied

  draw_arrow(
    c(25, 25),
    c(57, 62)
  )

  # Uncertainty pathway:
  # shared vertical connector and horizontal split

  draw_line(
    c(74, 74),
    c(56, 60)
  )

  draw_line(
    c(63, 86),
    c(60, 60)
  )

  draw_arrow(
    c(63, 63),
    c(60, 64)
  )

  draw_arrow(
    c(86, 86),
    c(60, 64)
  )

  # Principal cohort to conservative assessment

  draw_arrow(
    c(25, 25),
    c(70, 74)
  )

  # Conservative cohort selection

  draw_line(
    c(25, 25),
    c(82, 85)
  )

  draw_line(
    c(14, 36),
    c(85, 85)
  )

  draw_arrow(
    c(14, 14),
    c(85, 89)
  )

  draw_arrow(
    c(36, 36),
    c(85, 89)
  )

  # ----------------------------------------------------------
  # BOX 1: COMPLETE POPULATION
  # ----------------------------------------------------------

  draw_box(

    x = 25,
    y = 6,
    w = 42,
    h = 8,

    heading = "Complete GDC case inventory",

    body = paste0(
      fmt(n_total),
      " TCGA patients"
    ),

    fill = col_input
  )

  # ----------------------------------------------------------
  # BOX 2: NOT ASSESSED
  # ----------------------------------------------------------

  draw_box(

    x = 74,
    y = 6,
    w = 46,
    h = 8,

    heading = paste0(
      "Not assessed: ",
      n_unassessed,
      " patients"
    ),

    body = "Disease type not reported",

    fill = col_unresolved
  )

  # ----------------------------------------------------------
  # BOX 3: ASSESSED POPULATION
  # ----------------------------------------------------------

  draw_box(

    x = 25,
    y = 18,
    w = 42,
    h = 8,

    heading = "Integrated diagnostic evidence",

    body = paste0(
      fmt(n_assessed),
      " assessed TCGA gliomas"
    ),

    fill = col_input
  )

  # ----------------------------------------------------------
  # BOX 4: DEFINING MOLECULAR EXCLUSION
  # ----------------------------------------------------------

  draw_box(

    x = 25,
    y = 31,
    w = 42,
    h = 10,

    heading = "Defining exclusion evidence present?",

    body = paste(
      "Documented IDH mutation",
      "or reviewed defining H3 hotspot",
      sep = "\n"
    )
  )

  # ----------------------------------------------------------
  # BOX 5: NON-GBM
  # ----------------------------------------------------------

  draw_box(

    x = 74,
    y = 31,
    w = 46,
    h = 10,

    heading = paste0(
      "Non-GBM: ",
      n_non_gbm,
      " patients"
    ),

    body = paste0(

      "IDH-mutant status: ",
      n_idh_mutant,

      "\nDefining H3 hotspot: ",
      n_h3_hotspot
    ),

    fill = col_non_gbm
  )

  # ----------------------------------------------------------
  # BOX 6: SUPPORTED GBM REQUIREMENTS
  # ----------------------------------------------------------

  draw_box(

    x = 25,
    y = 49,
    w = 42,
    h = 16,

    heading = "All supported GBM requirements met?",

    body = paste(

      "Documented IDH wildtype",

      "Available sequencing; no reported defining H3 hotspot",

      "Adult and compatible astrocytic histology",

      "No material diagnostic conflict",

      "",

      "At least one accepted GBM feature:",

      "Historical GBM histological proxy,",

      "TERT promoter mutation or EGFR amplification",

      sep = "\n"
    ),

    body_size = 10
  )

  # ----------------------------------------------------------
  # BOX 7: UNCERTAINTY ASSESSMENT
  # ----------------------------------------------------------

  draw_box(

    x = 74,
    y = 49,
    w = 46,
    h = 14,

    heading = "Apply uncertainty classification rules",

    body = paste(

      "Incomplete or conflicting diagnostic evidence",

      "Unverified molecular annotations",

      "Alternative diagnosis indicators",

      "Insufficient qualifying GBM evidence",

      "",

      "Unverified curated +7/-10 alone is insufficient",

      "for supported GBM classification",

      sep = "\n"
    ),

    fill = col_provisional,

    body_size = 10
  )

  # ----------------------------------------------------------
  # BOX 8: SUPPORTED GBM
  # ----------------------------------------------------------

  draw_box(

    x = 25,
    y = 66,
    w = 42,
    h = 8,

    heading = paste0(
      "Supported GBM: ",
      n_supported,
      " patients"
    ),

    body = "Principal GBM cohort",

    fill = col_supported
  )

  # ----------------------------------------------------------
  # BOX 9: PROVISIONAL GBM
  # ----------------------------------------------------------

  draw_box(

    x = 63,
    y = 79,
    w = 22,
    h = 30,

    heading = paste0(
      "Provisional GBM (n = ",
      n_provisional,
      ")"
    ),

    body = paste0(

      "Potential GBM with insufficient\n",
      "or unverified supporting evidence\n\n",

      "Missing H3 evidence: ",
      n_missing_h3,

      "\n\nAlternative diagnosis or\n",
      "clinical conflict: ",
      n_alternative,

      "\n\nNon-hotspot H3 variant: ",
      n_other_h3,

      "\n\nUnverified chromosome 7/10: ",
      n_chr7_10,

      "\n\nSecondary IDH annotation: ",
      n_secondary_idh,

      "\n\nAdult context not established: ",
      n_adult_context
    ),

    fill = col_provisional,

    heading_size = 11,

    body_size = 9.5
  )

  # ----------------------------------------------------------
  # BOX 10: UNRESOLVED
  # ----------------------------------------------------------

  draw_box(

    x = 86,
    y = 79,
    w = 22,
    h = 30,

    heading = paste0(
      "Unresolved (n = ",
      n_unresolved,
      ")"
    ),

    body = paste0(

      "Insufficient or conflicting evidence\n",
      "prevents reliable GBM assignment\n\n",

      "Insufficient IDH evidence: ",
      n_insufficient_idh,

      "\n\nNo qualifying GBM feature: ",
      n_no_feature,

      "\n\nIDH variant or discordant\n",
      "evidence: ",
      n_idh_conflict
    ),

    fill = col_unresolved,

    heading_size = 11,

    body_size = 9.5
  )

  # ----------------------------------------------------------
  # BOX 11: CONSERVATIVE SENSITIVITY ASSESSMENT
  # ----------------------------------------------------------

  draw_box(

    x = 25,
    y = 78,
    w = 42,
    h = 8,

    heading = "Additional study-specific caution rules",

    body = paste(

      "Update 11-informed sensitivity assessment",

      "Age and diagnostic review flags",

      sep = "\n"
    ),

    body_size = 10
  )

  # ----------------------------------------------------------
  # BOX 12: CONSERVATIVE COHORT
  # ----------------------------------------------------------

  draw_box(

    x = 14,
    y = 94,
    w = 20,
    h = 10,

    heading = "Conservative subset",

    body = paste0(
      n_conservative,
      " patients (",
      pct_conservative,
      ")"
    ),

    fill = col_supported,

    heading_size = 11
  )

  # ----------------------------------------------------------
  # BOX 13: WITHHELD
  # ----------------------------------------------------------

  draw_box(

    x = 36,
    y = 94,
    w = 20,
    h = 10,

    heading = "Withheld from subset",

    body = paste0(

      n_withheld,
      " patients (",
      pct_withheld,
      ")\n",

      "Remain in principal cohort"
    ),

    fill = col_provisional,

    heading_size = 11,

    body_size = 9.5
  )

  # ----------------------------------------------------------
  # DECISION LABELS
  # ----------------------------------------------------------

  # Molecular exclusion

  draw_label(
    48.5, 29.7,
    "Yes"
  )

  draw_label(
    27.2, 38.5,
    "No"
  )

  # Supported GBM requirements

  draw_label(
    48.5, 47.7,
    "No"
  )

  draw_label(
    27.2, 59.5,
    "Yes"
  )

  # Uncertainty branch labels

  draw_label(
    60, 62,
    "Provisional rules",
    size = 9
  )

  draw_label(
    89.5, 62,
    "Unresolved rules",
    size = 9
  )

  # Conservative selection labels

  draw_label(
    10.5, 87,
    "Satisfied",
    size = 9
  )

  draw_label(
    40, 87,
    "Not satisfied",
    size = 9
  )
}

# ============================================================
# 9. EXPORT PUBLICATION FIGURES
# ============================================================

filename <- file.path(

  output_dir,

  "Figure_2_Classification_Workflow_Final"
)

# Vector PDF

pdf(

  paste0(filename, ".pdf"),

  width = 16,

  height = 13,

  family = "sans",

  useDingbats = FALSE
)

draw_figure2()

dev.off()

# High-resolution PNG

png(

  paste0(filename, ".png"),

  width = 16,

  height = 13,

  units = "in",

  res = 600,

  bg = "white"
)

draw_figure2()

dev.off()

# Publication-quality TIFF

tiff(

  paste0(filename, ".tiff"),

  width = 16,

  height = 13,

  units = "in",

  res = 600,

  compression = "lzw",

  bg = "white"
)

draw_figure2()

dev.off()

# ============================================================
# 10. SAVE FIGURE SOURCE DATA
# ============================================================

source_data <- as.data.frame(

  table(

    resource$Final_Classification,

    resource$Final_Classification_Reason
  )
)

colnames(source_data) <- c(

  "Classification",

  "Classification_Reason",

  "Patients"
)

source_data <- source_data[
  source_data$Patients > 0,
]

data_dir <- file.path(
  output_dir,
  "Figure_Source_Data"
)

dir.create(
  data_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(

  source_data,

  file.path(
    data_dir,
    "Figure_2_Final_Classification_Reasons.csv"
  ),

  row.names = FALSE
)

# ============================================================
# 11. VERIFY OUTPUT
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

# Display in R plotting window

draw_figure2()

# Open newly generated PNG

if (.Platform$OS.type == "windows") {

  shell.exec(

    normalizePath(
      paste0(filename, ".png")
    )
  )
}

# ============================================================
# 12. FINAL REPORT
# ============================================================

cat("\n============================================\n")

cat("FINAL FIGURE 2 GENERATED\n")

cat("============================================\n")

cat("Complete GDC population:", n_total, "\n")

cat("Assessed population:", n_assessed, "\n")

cat("Not assessed:", n_unassessed, "\n")

cat("Supported GBM:", n_supported, "\n")

cat("Provisional GBM:", n_provisional, "\n")

cat("Non-GBM:", n_non_gbm, "\n")

cat("Unresolved:", n_unresolved, "\n")

cat("Conservative subset:", n_conservative, "\n")

cat("Withheld:", n_withheld, "\n")

cat("\nAll classification counts verified.\n")

cat("Original patient resource unchanged.\n")

cat("Previous Figure 2 files preserved.\n")

cat("\nOUTPUT DIRECTORY:\n")

cat(output_dir, "\n")

cat("============================================\n")
