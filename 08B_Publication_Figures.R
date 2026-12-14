
# ============================================================
# PROJECT: GBM-CNS5
# SCRIPT: 08B_Publication_Figures.R
#
# PUBLICATION TYPE:
# Data Descriptor
#
# FIGURE 1: Data acquisition and integration
# FIGURE 2: Diagnostic classification workflow
# FIGURE 3: Classification outcomes and diagnostic evidence
# FIGURE 4: Technical validation and benchmarking
#
# No survival analysis.
# No downstream biological analysis.
# No modification of frozen patient classifications.
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

# ============================================================
# 1. PACKAGES
# ============================================================

if (!requireNamespace("patchwork", quietly = TRUE)) {
  install.packages(
    "patchwork",
    repos = "https://cloud.r-project.org"
  )
}

library(ggplot2)
library(dplyr)
library(tidyr)
library(openxlsx)
library(patchwork)
library(grid)

options(stringsAsFactors = FALSE)

# ============================================================
# 2. INPUT AND OUTPUT
# ============================================================

audit_file <- paste0(
  "05_Validation/Final_Resource_Audit/",
  "08A_Final_Data_Resource_Audit.xlsx"
)

classification_file <- paste0(
  "04_Classification/",
  "04_GBM_CNS5_Classification.xlsx"
)

resource_file <- paste0(
  "09_Final_Resource/",
  "GBM_CNS5_Final_Resource.xlsx"
)

output_dir <- "07_Figures/Data_Descriptor"

panel_dir <- file.path(
  output_dir,
  "Individual_Panels"
)

data_dir <- file.path(
  output_dir,
  "Figure_Source_Data"
)

for (p in c(output_dir, panel_dir, data_dir)) {
  dir.create(
    p,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

stopifnot(
  file.exists(audit_file),
  file.exists(classification_file),
  file.exists(resource_file)
)

# ============================================================
# 3. LOCAL WORKBOOK COPIES
# ============================================================

# Avoid previously observed network-drive
# file permission and readability issues.

local_dir <- tempfile("GBM_CNS5_Figures_")

dir.create(local_dir)

local_audit <- file.path(
  local_dir,
  basename(audit_file)
)

local_classification <- file.path(
  local_dir,
  basename(classification_file)
)

local_resource <- file.path(
  local_dir,
  basename(resource_file)
)

stopifnot(
  file.copy(
    audit_file,
    local_audit,
    overwrite = TRUE
  ),

  file.copy(
    classification_file,
    local_classification,
    overwrite = TRUE
  ),

  file.copy(
    resource_file,
    local_resource,
    overwrite = TRUE
  )
)

read_audit <- function(sheet) {

  read.xlsx(
    local_audit,
    sheet = sheet
  )
}

# ============================================================
# 4. LOAD VALIDATED FIGURE DATA
# ============================================================

qc <- read_audit("QC_Summary")

coverage <- read_audit(
  "Population_Coverage"
)

classification <- read_audit(
  "Classification_By_Project"
)

classification_total <- read_audit(
  "Classification_Total"
)

cohorts <- read_audit(
  "Cohort_Summary"
)

routes <- read_audit(
  "Diagnostic_Routes"
)

markers <- read_audit(
  "Diagnostic_Markers"
)

recovered <- read_audit(
  "Recovered_LGG_Summary"
)

benchmark <- read_audit(
  "Benchmark_Summary"
)

overlap <- read_audit(
  "Three_Study_Overlap"
)

reverse <- read_audit(
  "Reverse_Benchmarking"
)

h3 <- read_audit(
  "H3_Hotspot_Audit"
)

withheld <- read_audit(
  "Conservative_Withheld"
)

uncertainty <- read_audit(
  "Uncertainty_Summary"
)

rules <- read.xlsx(
  local_classification,
  sheet = "Classification_Rules"
)

resource <- read.xlsx(
  local_resource,
  sheet = "Complete_Patient_Resource"
)

# ============================================================
# 5. QUALITY CONTROL
# ============================================================

get_qc <- function(metric) {

  x <- qc$Count[
    qc$Metric == metric
  ]

  stopifnot(length(x) == 1)

  as.numeric(x)
}

stopifnot(

  get_qc("Final_resource_audit_passed") == 1,

  get_qc("Failed_checks") == 0,

  get_qc("Critical_failures") == 0,

  get_qc("Membership_hashes_passed") == 10,

  nrow(resource) == 1133,

  !anyDuplicated(resource$Patient_ID),

  get_qc("Principal_GBM") == 387,

  get_qc("Conservative_GBM") == 357,

  sum(classification$Patients) == 1133,

  sum(routes$Patients) == 387,

  nrow(h3) == 5,

  nrow(withheld) == 30,

  nrow(rules) == 14
)

cat(
  "Validated source data loaded successfully.\n"
)

# ============================================================
# 6. HELPER FUNCTIONS
# ============================================================

get_cohort <- function(name, field = "Total") {

  x <- cohorts[[field]][
    cohorts$Cohort == name
  ]

  stopifnot(length(x) == 1)

  as.numeric(x)
}

get_population <- function(
    project,
    field = "Registered"
) {

  x <- coverage[[field]][
    coverage$GDC_Project == project
  ]

  stopifnot(length(x) == 1)

  as.numeric(x)
}

get_class <- function(name) {

  x <- classification_total$Patients[
    classification_total$Final_Classification == name
  ]

  stopifnot(length(x) == 1)

  as.numeric(x)
}

get_recovered <- function(label) {

  x <- recovered$Patients[
    recovered$Evidence == label
  ]

  stopifnot(length(x) == 1)

  as.numeric(x)
}

fmt <- function(x) {

  format(
    x,
    big.mark = ",",
    scientific = FALSE,
    trim = TRUE
  )
}

# ============================================================
# 7. CONSISTENT FIGURE COLOURS
# ============================================================

class_colours <- c(

  "Supported GBM" = "#217A59",

  "Provisional GBM" = "#D5A13D",

  "Non-GBM" = "#547BA8",

  "Unresolved" = "#92979F",

  "Not assessed" = "#D9DDE2"
)

project_colours <- c(

  "TCGA-GBM" = "#375E91",

  "TCGA-LGG" = "#C48B42"
)

route_colours <- c(

  "Combined evidence" = "#217A59",

  "Historical histology proxy" = "#547BA8",

  "Molecular evidence" = "#D5A13D"
)

marker_colours <- c(

  "Positive" = "#217A59",

  "Negative annotation" = "#547BA8",

  "Unknown" = "#D9DDE2"
)

benchmark_colours <- c(

  "GBM" = "#217A59",

  "Unclassified" = "#D9DDE2",

  "Non-GBM" = "#547BA8"
)

# ============================================================
# 8. CLASSIFICATION LABELS
# ============================================================

class_labels <- c(

  "CNS5_GBM_Supported" = "Supported GBM",

  "CNS5_GBM_Provisional" = "Provisional GBM",

  "Non_GBM" = "Non-GBM",

  "Unresolved" = "Unresolved",

  "Not_Assessed" = "Not assessed"
)

class_levels <- unname(class_labels)

route_labels <- c(

  "Combined" = "Combined evidence",

  "Histological" = "Historical histology proxy",

  "Molecular" = "Molecular evidence"
)

# ============================================================
# 9. PUBLICATION THEME
# ============================================================

theme_pub <- theme_classic(
  base_size = 12,
  base_family = "sans"
) +

  theme(

    text = element_text(
      colour = "black"
    ),

    axis.title = element_text(
      face = "bold",
      size = 11
    ),

    axis.text = element_text(
      colour = "black",
      size = 10
    ),

    axis.line = element_line(
      linewidth = 0.5
    ),

    axis.ticks = element_line(
      linewidth = 0.4
    ),

    legend.position = "top",

    legend.title = element_blank(),

    legend.text = element_text(
      size = 9
    ),

    legend.key.size = unit(
      0.38, "cm"
    ),

    plot.title = element_blank(),

    plot.subtitle = element_blank(),

    plot.caption = element_blank(),

    plot.tag = element_text(
      face = "bold",
      size = 16
    ),

    plot.margin = margin(
      12, 15, 12, 12
    )
  )

# ============================================================
# 10. SAVE FIGURE FUNCTION
# ============================================================

save_figure <- function(
    plot,
    name,
    width,
    height,
    directory = output_dir
) {

  ggsave(

    filename = file.path(
      directory,
      paste0(name, ".pdf")
    ),

    plot = plot,

    device = "pdf",

    width = width,

    height = height,

    units = "in",

    bg = "white"
  )

  ggsave(

    filename = file.path(
      directory,
      paste0(name, ".png")
    ),

    plot = plot,

    width = width,

    height = height,

    units = "in",

    dpi = 600,

    bg = "white"
  )

  ggsave(

    filename = file.path(
      directory,
      paste0(name, ".tiff")
    ),

    plot = plot,

    width = width,

    height = height,

    units = "in",

    dpi = 600,

    compression = "lzw",

    bg = "white"
  )

  cat(
    "Saved:",
    name,
    "\n"
  )
}

# ============================================================
# 11. FLOWCHART FUNCTIONS
# ============================================================

node <- function(
    id,
    x,
    y,
    label,
    fill = "#EDF2F7",
    width = 3,
    height = 0.85
) {

  data.frame(

    ID = id,

    x = x,

    y = y,

    Label = label,

    Fill = fill,

    Width = width,

    Height = height
  )
}

edge <- function(x, y, xend, yend) {

  data.frame(
    x = x,
    y = y,
    xend = xend,
    yend = yend
  )
}

flow_plot <- function(
    nodes,
    edges,
    xlim,
    ylim,
    text_size = 3.6
) {

  ggplot() +

    geom_segment(

      data = edges,

      aes(
        x = x,
        y = y,
        xend = xend,
        yend = yend
      ),

      arrow = arrow(
        length = unit(2, "mm"),
        type = "closed"
      ),

      linewidth = 0.55,

      colour = "#59636E"
    ) +

    geom_rect(

      data = nodes,

      aes(

        xmin = x - Width / 2,

        xmax = x + Width / 2,

        ymin = y - Height / 2,

        ymax = y + Height / 2,

        fill = Fill
      ),

      colour = "#53616E",

      linewidth = 0.55
    ) +

    geom_text(

      data = nodes,

      aes(
        x = x,
        y = y,
        label = Label
      ),

      size = text_size,

      lineheight = 0.95,

      family = "sans",

      colour = "#19232D"
    ) +

    scale_fill_identity() +

    coord_cartesian(

      xlim = xlim,

      ylim = ylim,

      expand = FALSE,

      clip = "off"
    ) +

    theme_void() +

    theme(

      plot.margin = margin(
        15, 15, 15, 15
      )
    )
}

# ============================================================
# FIGURE 1
# DATA ACQUISITION AND INTEGRATION WORKFLOW
# ============================================================

# ============================================================
# 12. FIGURE 1 POPULATION COUNTS
# ============================================================

gbm_registered <- get_population(
  "TCGA-GBM"
)

lgg_registered <- get_population(
  "TCGA-LGG"
)

total_registered <- get_population(
  "Total"
)

total_assessed <- get_population(
  "Total",
  "Assessed"
)

total_unassessed <- get_population(
  "Total",
  "Not_Assessed"
)

gbm_assessed <- get_population(
  "TCGA-GBM",
  "Assessed"
)

lgg_assessed <- get_population(
  "TCGA-LGG",
  "Assessed"
)

coverage_percent <- 100 *
  total_assessed /
  total_registered

# ============================================================
# 13. FIGURE 1 WORKFLOW
# ============================================================

f1_nodes <- bind_rows(

  node(

    "GBM",

    2.5, 10,

    paste0(
      "TCGA-GBM\n",
      fmt(gbm_registered),
      " registered cases"
    ),

    "#DCE8F6",

    3.8, 0.95
  ),

  node(

    "LGG",

    7.5, 10,

    paste0(
      "TCGA-LGG\n",
      fmt(lgg_registered),
      " registered cases"
    ),

    "#F8E9D1",

    3.8, 0.95
  ),

  node(

    "GDC",

    5, 8.5,

    paste0(
      "GDC case inventory\n",
      fmt(total_registered),
      " unique patients"
    ),

    "#EDF2F7",

    5.2, 0.95
  ),

  node(

    "Unassessed",

    8.5, 7,

    paste0(
      "Not assessed\n",
      total_unassessed,
      " cases\nDisease type not reported"
    ),

    "#F0F1F3",

    2.7, 1.15
  ),

  node(

    "Assessed",

    4, 7,

    paste0(
      "Integrated study population\n",
      fmt(total_assessed),
      " patients (",
      sprintf("%.2f", coverage_percent),
      "%)\n",
      gbm_assessed,
      " TCGA-GBM + ",
      lgg_assessed,
      " TCGA-LGG"
    ),

    "#DCEFE5",

    5.5, 1.15
  ),

  node(

    "Ceccarelli",

    2, 5.1,

    paste0(
      "Ceccarelli et al. (2016)\n",
      "Curated histological and\n",
      "molecular annotations"
    ),

    "#EDF2F7",

    3.1, 1.2
  ),

  node(

    "cBioPortal",

    5, 5.1,

    paste0(
      "cBioPortal PanCancer Atlas\n",
      "Sequencing, mutations and\n",
      "copy-number evidence"
    ),

    "#EDF2F7",

    2.8, 1.2
  ),

  node(

    "Brennan",

    8, 5.1,

    paste0(
      "Brennan et al. (2013)\n",
      "Targeted supplementary\n",
      "evidence review"
    ),

    "#EDF2F7",

    2.8, 1.2
  ),

  node(

    "Integration",

    5, 3.4,

    paste0(
      "Patient-level evidence integration\n",
      "TCGA patient identifier matching\n",
      "Evidence provenance and uncertainty"
    ),

    "#DCE8F6",

    6.5, 1.2
  ),

  node(

    "Evidence",

    5, 1.8,

    paste0(
      "Diagnostic evidence matrix\n",
      "Histology, IDH, H3, TERT, EGFR,\n",
      "chromosome 7/10 and clinical context"
    ),

    "#DCEFE5",

    6.5, 1.2
  ),

  node(

    "Classification",

    5, 0.35,

    paste0(
      "WHO CNS5-aligned classification\n",
      fmt(total_assessed),
      " assessed patients"
    ),

    "#C9E5D6",

    6.5, 0.95
  )
)

f1_edges <- bind_rows(

  edge(2.5, 9.52, 4, 8.98),

  edge(7.5, 9.52, 6, 8.98),

  edge(4.1, 8.02, 4, 7.58),

  edge(6.9, 8.02, 8.5, 7.58),

  edge(4, 6.42, 2, 5.7),

  edge(4, 6.42, 5, 5.7),

  edge(4.7, 6.42, 8, 5.7),

  edge(2, 4.5, 3.5, 4),

  edge(5, 4.5, 5, 4),

  edge(8, 4.5, 6.5, 4),

  edge(5, 2.8, 5, 2.4),

  edge(5, 1.2, 5, 0.83)
)

figure1 <- flow_plot(

  f1_nodes,

  f1_edges,

  xlim = c(0, 10),

  ylim = c(-0.3, 10.7),

  text_size = 3.9
)

save_figure(

  figure1,

  "Figure_1_Data_Integration_Workflow",

  width = 10,

  height = 11
)

# ============================================================
# FIGURE 2
# WHO CNS5-ALIGNED CLASSIFICATION WORKFLOW
# ============================================================

# ============================================================
# 14. FIGURE 2 CLASSIFICATION COUNTS
# ============================================================

n_supported <- get_class(
  "CNS5_GBM_Supported"
)

n_provisional <- get_class(
  "CNS5_GBM_Provisional"
)

n_non_gbm <- get_class(
  "Non_GBM"
)

n_unresolved <- get_class(
  "Unresolved"
)

n_conservative <- get_cohort(
  "GBM_CNS5_Conservative"
)

n_withheld <- n_supported -
  n_conservative


# ============================================================
# 15. REVISED FIGURE 2 CLASSIFICATION WORKFLOW
# ============================================================

f2_nodes <- bind_rows(

  node(
    "Input", 3.5, 12.5,
    paste0(
      "Integrated diagnostic evidence\n",
      fmt(total_assessed),
      " assessed TCGA gliomas"
    ),
    "#DCE8F6", 6.4, 0.9
  ),

  node(
    "Exclusion", 3.5, 10.9,
    paste0(
      "Defining molecular exclusion evidence?\n",
      "Documented IDH mutation or\n",
      "reviewed defining H3 hotspot"
    ),
    "#EDF2F7", 6.4, 1.3
  ),

  node(
    "NonGBM", 11, 10.9,
    paste0(
      "Non-GBM\n",
      n_non_gbm,
      " patients"
    ),
    "#DCE8F6", 3.8, 1.1
  ),

  node(
    "RequiredEvidence", 3.5, 8.5,
    paste0(
      "Required diagnostic context supported?\n\n",
      "Documented IDH wildtype\n",
      "Primary sequencing available\n",
      "No reported defining H3 hotspot\n",
      "Adult and compatible astrocytic histology\n",
      "No material diagnostic conflict"
    ),
    "#EDF2F7", 6.4, 2.5
  ),

  node(
    "Features", 3.5, 5.8,
    paste0(
      "At least one accepted GBM feature?\n\n",
      "Historical GBM histological proxy\n",
      "TERT promoter mutation\n",
      "EGFR amplification"
    ),
    "#EDF2F7", 6.4, 1.9
  ),

  node(
    "Uncertainty", 11, 7.1,
    paste0(
      "Uncertainty assessment\n\n",
      "Missing or conflicting IDH evidence\n",
      "Incomplete H3 evidence\n",
      "Unverified secondary evidence\n",
      "Alternative diagnostic indicators\n",
      "Unverified +7/-10 alone\n\n",
      "Apply detailed classification rules"
    ),
    "#F8E9D1", 5.5, 3.1
  ),

  node(
    "Supported", 3.5, 3.5,
    paste0(
      "Supported GBM\n",
      n_supported,
      " patients"
    ),
    "#C9E5D6", 5.8, 1
  ),

  node(
    "Provisional", 9.5, 3.5,
    paste0(
      "Provisional GBM\n",
      n_provisional,
      " patients"
    ),
    "#F8E9D1", 2.8, 1
  ),

  node(
    "Unresolved", 12.5, 3.5,
    paste0(
      "Unresolved\n",
      n_unresolved,
      " patients"
    ),
    "#E7E9EC", 2.8, 1
  ),

  node(
    "Update11", 3.5, 1.9,
    paste0(
      "Additional study-specific\n",
      "Update 11-informed caution rules"
    ),
    "#EDF2F7", 5.8, 1
  ),

  node(
    "Conservative", 1.8, 0.2,
    paste0(
      "Conservative subset\n",
      n_conservative,
      " patients"
    ),
    "#C9E5D6", 3.1, 1
  ),

  node(
    "Withheld", 5.2, 0.2,
    paste0(
      "Withheld from subset\n",
      n_withheld,
      " patients"
    ),
    "#F8E9D1", 3.1, 1
  )
)

# Straight arrows that terminate at box boundaries.

f2_edges <- bind_rows(

  # Input to molecular exclusion assessment
  edge(3.5, 12.05, 3.5, 11.55),

  # Exclusion evidence present
  edge(6.7, 10.9, 9.1, 10.9),

  # Exclusion evidence not identified
  edge(3.5, 10.25, 3.5, 9.75),

  # Required context supported
  edge(3.5, 7.25, 3.5, 6.75),

  # Insufficient required evidence
  edge(6.7, 8.5, 8.25, 8.5),

  # No accepted diagnostic feature
  edge(6.7, 5.8, 8.25, 5.8),

  # Accepted diagnostic feature documented
  edge(3.5, 4.85, 3.5, 4),

  # Separate uncertainty outcome arrows
  edge(10.1, 5.55, 9.5, 4),
  edge(11.9, 5.55, 12.5, 4),

  # Supported cohort to additional caution rules
  edge(3.5, 3, 3.5, 2.4),

  # Conservative sensitivity outcomes
  edge(2.5, 1.4, 1.8, 0.7),
  edge(4.5, 1.4, 5.2, 0.7)
)

# Decision labels positioned beside arrows,
# rather than directly over the arrow lines.

f2_decision_labels <- data.frame(

  x = c(
    7.9,
    3.85,
    3.85,
    7.47,
    7.47,
    3.85
  ),

  y = c(
    11.2,
    10,
    7,
    8.8,
    6.1,
    4.42
  ),

  Label = c(
    "Present",
    "No",
    "Yes",
    "Insufficient",
    "No",
    "Yes"
  )
)

figure2 <- flow_plot(
  f2_nodes,
  f2_edges,
  xlim = c(-0.2, 14.2),
  ylim = c(-0.65, 13.2),
  text_size = 3.6
) +

  geom_text(
    data = f2_decision_labels,
    aes(
      x = x,
      y = y,
      label = Label
    ),
    inherit.aes = FALSE,
    size = 3.2,
    fontface = "bold",
    colour = "#59636E"
  )

save_figure(
  figure2,
  "Figure_2_Classification_Workflow",
  width = 14,
  height = 13
)


# ============================================================
# FIGURE 3
# CLASSIFICATION OUTCOMES AND DIAGNOSTIC EVIDENCE
# ============================================================


# ============================================================
# 16. REVISED FIGURE 3A
# ALL CLASSIFICATION COUNTS AND PERCENTAGES
# ============================================================

f3a_data <- classification %>%

  mutate(
    Classification = unname(
      class_labels[Final_Classification]
    )
  ) %>%

  select(
    GDC_Project,
    Classification,
    Patients
  ) %>%

  complete(
    GDC_Project,
    Classification = class_levels,
    fill = list(Patients = 0)
  ) %>%

  group_by(GDC_Project) %>%

  mutate(

    Total = sum(Patients),

    Percent = 100 * Patients / Total,

    Project_Label = paste0(
      GDC_Project,
      " (n = ",
      Total,
      ")"
    ),

    # Display every count and percentage.
    # No minimum percentage threshold.

    Label = paste0(
      Patients,
      " (",
      sprintf("%.1f", Percent),
      "%)"
    )
  ) %>%

  ungroup() %>%

  mutate(

    Classification = factor(
      Classification,
      levels = rev(class_levels)
    ),

    Project_Label = factor(
      Project_Label,
      levels = c(
        "TCGA-GBM (n = 617)",
        "TCGA-LGG (n = 516)"
      )
    )
  )

# Quality control

stopifnot(
  nrow(f3a_data) == 10,
  sum(f3a_data$Patients) == 1133,
  all(nchar(f3a_data$Label) > 0)
)

f3a <- ggplot(

  f3a_data,

  aes(
    x = Percent,
    y = Classification,
    fill = Classification
  )
) +

  geom_col(
    width = 0.62,
    colour = "#59636E",
    linewidth = 0.2
  ) +

  geom_text(
    aes(label = Label),
    hjust = -0.12,
    size = 3.4,
    colour = "black"
  ) +

  facet_wrap(
    ~ Project_Label,
    ncol = 1
  ) +

  scale_fill_manual(
    values = class_colours,
    drop = FALSE
  ) +

  scale_x_continuous(
    breaks = seq(0, 100, 20),

    labels = function(x) {
      paste0(x, "%")
    },

    limits = c(0, 115),

    expand = expansion(
      mult = c(0, 0)
    )
  ) +

  labs(
    x = "Patients (%)",
    y = NULL
  ) +

  theme_pub +

  theme(

    legend.position = "none",

    strip.background = element_blank(),

    strip.text = element_text(
      face = "bold",
      size = 11
    ),

    panel.spacing = unit(
      0.8,
      "cm"
    ),

    axis.text.y = element_text(
      size = 9.5
    )
  )


# ============================================================
# 17. FIGURE 3B
# DIAGNOSTIC EVIDENCE ROUTES
# ============================================================

f3b_data <- routes %>%

  mutate(

    Route = unname(

      route_labels[
        Supported_Classification_Route
      ]
    ),

    Route = factor(

      Route,

      levels = rev(
        unname(route_labels)
      )
    ),

    Label = paste0(

      Patients,

      " (",

      sprintf("%.1f", Percentage),

      "%)"
    )
  )

f3b <- ggplot(

  f3b_data,

  aes(

    x = Patients,

    y = Route,

    fill = Route
  )
) +

  geom_col(
    width = 0.58
  ) +

  geom_text(

    aes(label = Label),

    hjust = -0.1,

    size = 3.5
  ) +

  scale_fill_manual(
    values = route_colours
  ) +

  scale_x_continuous(

    expand = expansion(
      mult = c(0, 0.35)
    )
  ) +

  labs(

    x = "Supported patients",

    y = NULL
  ) +

  theme_pub +

  theme(
    legend.position = "none"
  )

# ============================================================
# 18. FIGURE 3C
# DIAGNOSTIC MARKER STATUS
# ============================================================

f3c_data <- markers %>%

  filter(
    Cohort == "GBM_CNS5_Principal"
  ) %>%

  select(

    Diagnostic_Marker,

    Total,

    Positive,

    Negative,

    Unknown_or_Unverified
  ) %>%

  pivot_longer(

    cols = c(

      Positive,

      Negative,

      Unknown_or_Unverified
    ),

    names_to = "Status",

    values_to = "Patients"
  ) %>%

  mutate(

    Status = recode(

      Status,

      "Negative" = "Negative annotation",

      "Unknown_or_Unverified" = "Unknown"
    ),

    Status = factor(

      Status,

      levels = c(

        "Positive",

        "Negative annotation",

        "Unknown"
      )
    ),

    Marker = recode(

      Diagnostic_Marker,

      "TERT promoter mutation" =
        "TERT promoter",

      "EGFR amplification" =
        "EGFR amplification",

      "Curated chromosome 7/10 annotation" =
        "Curated +7/-10"
    ),

    Marker = factor(

      Marker,

      levels = c(

        "Curated +7/-10",

        "EGFR amplification",

        "TERT promoter"
      )
    ),

    Percent = 100 *
      Patients /
      Total,

    Label = ifelse(

      Percent >= 7,

      paste0(
        Patients,
        "\n",
        sprintf("%.1f%%", Percent)
      ),

      ""
    )
  )

f3c <- ggplot(

  f3c_data,

  aes(

    x = Percent,

    y = Marker,

    fill = Status
  )
) +

  geom_col(

    width = 0.6,

    colour = "white",

    linewidth = 0.35
  ) +

  geom_text(

    aes(label = Label),

    position = position_stack(
      vjust = 0.5
    ),

    size = 3.2,

    lineheight = 0.9
  ) +

  scale_fill_manual(

    values = marker_colours
  ) +

  scale_x_continuous(

    breaks = seq(0, 100, 20),

    labels = function(x) {
      paste0(x, "%")
    },

    expand = expansion(
      mult = c(0, 0.01)
    )
  ) +

  labs(

    x = "Supported patients (%)",

    y = NULL
  ) +

  theme_pub

# ============================================================
# 19. FIGURE 3D
# MOLECULAR EVIDENCE SUPPORTING RECOVERED LGG
# ============================================================

f3d_data <- data.frame(

  Evidence = c(

    "TERT positive only",

    "TERT and EGFR positive",

    "EGFR positive only"
  ),

  Patients = c(

    get_recovered(

      paste0(
        "TERT positive without documented ",
        "EGFR amplification"
      )
    ),

    get_recovered(
      "Both TERT and EGFR"
    ),

    get_recovered(

      paste0(
        "EGFR positive without documented ",
        "TERT mutation"
      )
    )
  )
)

stopifnot(
  sum(f3d_data$Patients) ==
    get_cohort("Recovered_LGG")
)

f3d_data <- f3d_data %>%

  mutate(

    Evidence = factor(

      Evidence,

      levels = rev(c(

        "TERT positive only",

        "TERT and EGFR positive",

        "EGFR positive only"
      ))
    ),

    Percent = 100 *
      Patients /
      sum(Patients),

    Label = paste0(

      Patients,

      " (",

      sprintf("%.1f", Percent),

      "%)"
    )
  )

f3d <- ggplot(

  f3d_data,

  aes(

    x = Patients,

    y = Evidence,

    fill = Evidence
  )
) +

  geom_col(
    width = 0.58
  ) +

  geom_text(

    aes(label = Label),

    hjust = -0.1,

    size = 3.5
  ) +

  scale_fill_manual(

    values = c(

      "TERT positive only" =
        "#547BA8",

      "TERT and EGFR positive" =
        "#217A59",

      "EGFR positive only" =
        "#D5A13D"
    )
  ) +

  scale_x_continuous(

    breaks = seq(0, 25, 5),

    expand = expansion(
      mult = c(0, 0.35)
    )
  ) +

  labs(

    x = "Recovered TCGA-LGG patients",

    y = NULL
  ) +

  theme_pub +

  theme(
    legend.position = "none"
  )

# ============================================================
# 20. FIGURE 3E
# PRINCIPAL AND CONSERVATIVE COHORT COMPOSITION
# ============================================================

f3e_data <- data.frame(

  Project = c(

    "TCGA-GBM",

    "TCGA-LGG"
  ),

  Retained = c(

    get_cohort(

      "GBM_CNS5_Conservative",

      "TCGA_GBM"
    ),

    get_cohort(

      "GBM_CNS5_Conservative",

      "TCGA_LGG"
    )
  ),

  Withheld = c(

    sum(
      withheld$GDC_Project == "TCGA-GBM"
    ),

    sum(
      withheld$GDC_Project == "TCGA-LGG"
    )
  )
) %>%

  pivot_longer(

    cols = c(
      Retained,
      Withheld
    ),

    names_to = "Status",

    values_to = "Patients"
  ) %>%

  mutate(

    Status = factor(

      Status,

      levels = c(

        "Retained",

        "Withheld"
      )
    )
  )

f3e <- ggplot(

  f3e_data,

  aes(

    x = Project,

    y = Patients,

    fill = Status
  )
) +

  geom_col(

    width = 0.6,

    position = position_dodge(
      width = 0.7
    )
  ) +

  geom_text(

    aes(label = Patients),

    position = position_dodge(
      width = 0.7
    ),

    vjust = -0.45,

    size = 3.6
  ) +

  scale_fill_manual(

    values = c(

      "Retained" = "#217A59",

      "Withheld" = "#D5A13D"
    ),

    labels = c(

      "Retained in conservative subset",

      "Withheld"
    )
  ) +

  scale_y_continuous(

    expand = expansion(
      mult = c(0, 0.15)
    )
  ) +

  labs(

    x = NULL,

    y = "Principal cohort patients"
  ) +

  theme_pub

# ============================================================
# 21. COMBINE FIGURE 3
# ============================================================

# Five panels:
#
# A - Classification by original project
# B - Diagnostic routes
# C - Diagnostic marker status
# D - Recovered LGG evidence
# E - Conservative cohort composition

figure3 <- wrap_plots(

  f3a,
  f3b,
  f3c,
  f3d,
  f3e,

  design = "
  AB
  CC
  DE
  ",

  heights = c(
    1.7,
    1,
    1
  )
) +

  plot_annotation(
    tag_levels = "A"
  )

save_figure(

  figure3,

  "Figure_3_Classification_and_Evidence",

  width = 14,

  height = 15
)

# Save individual Figure 3 panels.

save_figure(

  f3a,

  "Figure_3A_Classification_Outcomes",

  width = 8,

  height = 7,

  directory = panel_dir
)

save_figure(

  f3b,

  "Figure_3B_Diagnostic_Routes",

  7, 4.5,

  panel_dir
)

save_figure(

  f3c,

  "Figure_3C_Diagnostic_Markers",

  10, 4.5,

  panel_dir
)

save_figure(

  f3d,

  "Figure_3D_Recovered_LGG",

  7, 4.5,

  panel_dir
)

save_figure(

  f3e,

  "Figure_3E_Conservative_Cohort",

  7, 5,

  panel_dir
)

# ============================================================
# FIGURE 4
# TECHNICAL VALIDATION AND BENCHMARKING
# ============================================================

# ============================================================
# 22. FIGURE 4A
# POPULATION COVERAGE
# ============================================================

f4a_data <- coverage %>%

  mutate(

    Project = ifelse(

      GDC_Project == "Total",

      "Combined",

      GDC_Project
    ),

    Project = factor(

      Project,

      levels = c(

        "Combined",

        "TCGA-LGG",

        "TCGA-GBM"
      )
    )
  ) %>%

  pivot_longer(

    cols = c(

      Assessed,

      Not_Assessed
    ),

    names_to = "Status",

    values_to = "Patients"
  ) %>%

  mutate(

    Status = recode(

      Status,

      "Not_Assessed" = "Not assessed"
    ),

    Status = factor(

      Status,

      levels = c(

        "Assessed",

        "Not assessed"
      )
    ),

    Percent = 100 *
      Patients /
      Registered
  )

f4a_labels <- coverage %>%

  mutate(

    Project = ifelse(

      GDC_Project == "Total",

      "Combined",

      GDC_Project
    ),

    Project = factor(

      Project,

      levels = c(

        "Combined",

        "TCGA-LGG",

        "TCGA-GBM"
      )
    ),

    Label = paste0(

      fmt(Assessed),

      "/",

      fmt(Registered),

      " (",

      sprintf("%.2f", Coverage_Percent),

      "%)"
    )
  )

f4a <- ggplot(

  f4a_data,

  aes(

    x = Percent,

    y = Project,

    fill = Status
  )
) +

  geom_col(

    width = 0.58,

    colour = "white",

    linewidth = 0.3
  ) +

  geom_text(

    data = f4a_labels,

    aes(

      x = 50,

      y = Project,

      label = Label
    ),

    inherit.aes = FALSE,

    colour = "white",

    size = 3.7
  ) +

  scale_fill_manual(

    values = c(

      "Assessed" = "#217A59",

      "Not assessed" = "#D9DDE2"
    )
  ) +

  scale_x_continuous(

    breaks = seq(0, 100, 20),

    labels = function(x) {
      paste0(x, "%")
    },

    expand = expansion(
      mult = c(0, 0.01)
    )
  ) +

  labs(

    x = "Population coverage (%)",

    y = NULL
  ) +

  theme_pub

# ============================================================
# 23. FIGURE 4B
# THREE-STUDY OVERLAP
# ============================================================

# Use an intersection plot rather than an
# area-proportional Venn diagram.
#
# This accurately presents all seven intersections,
# including the zero patients exclusive to our cohort.

intersection_labels <- c(

  "All_three" =
    "All three",

  "Our_and_Zakharova_only" =
    "Our + Zakharova",

  "Our_and_Mendonca_only" =
    "Our + Mendonca",

  "Zakharova_and_Mendonca_only" =
    "Zakharova + Mendonca",

  "Zakharova_only" =
    "Zakharova only",

  "Mendonca_only" =
    "Mendonca only",

  "Our_only" =
    "Our cohort only"
)

region_order <- c(

  "All_three",

  "Mendonca_only",

  "Zakharova_and_Mendonca_only",

  "Zakharova_only",

  "Our_and_Mendonca_only",

  "Our_and_Zakharova_only",

  "Our_only"
)

f4b_data <- overlap %>%

  mutate(

    Intersection = unname(
      intersection_labels[Region]
    ),

    Intersection = factor(

      Intersection,

      levels = unname(
        intersection_labels[region_order]
      )
    ),

    Colour_Group = ifelse(

      Region %in% c(

        "All_three",

        "Our_and_Zakharova_only",

        "Our_and_Mendonca_only",

        "Our_only"
      ),

      "Includes our cohort",

      "Previous studies only"
    )
  )

# Intersection membership matrix.

intersection_matrix <- data.frame(

  Region = region_order,

  Our = c(
    1, 0, 0, 0, 1, 1, 1
  ),

  Zakharova = c(
    1, 0, 1, 1, 0, 1, 0
  ),

  Mendonca = c(
    1, 1, 1, 0, 1, 0, 0
  )
) %>%

  pivot_longer(

    cols = c(

      Our,

      Zakharova,

      Mendonca
    ),

    names_to = "Study",

    values_to = "Member"
  ) %>%

  mutate(

    Intersection = factor(

      unname(
        intersection_labels[Region]
      ),

      levels = unname(
        intersection_labels[region_order]
      )
    ),

    Study = recode(

      Study,

      "Our" = "Our principal cohort",

      "Zakharova" = "Zakharova (2023)",

      "Mendonca" = "de Mendonca (2025)"
    ),

    Study = factor(

      Study,

      levels = c(

        "de Mendonca (2025)",

        "Zakharova (2023)",

        "Our principal cohort"
      )
    ),

    Study_Y = as.numeric(Study)
  )

connection_data <- intersection_matrix %>%

  filter(Member == 1) %>%

  group_by(Intersection) %>%

  summarise(

    Ymin = min(Study_Y),

    Ymax = max(Study_Y),

    .groups = "drop"
  )

intersection_bars <- ggplot(

  f4b_data,

  aes(

    x = Intersection,

    y = Patients,

    fill = Colour_Group
  )
) +

  geom_col(
    width = 0.68
  ) +

  geom_text(

    aes(label = Patients),

    vjust = -0.45,

    size = 3.5
  ) +

  scale_fill_manual(

    values = c(

      "Includes our cohort" =
        "#217A59",

      "Previous studies only" =
        "#92979F"
    )
  ) +

  scale_y_continuous(

    expand = expansion(
      mult = c(0, 0.15)
    )
  ) +

  labs(

    x = NULL,

    y = "Intersection size"
  ) +

  theme_pub +

  theme(

    axis.text.x = element_blank(),

    axis.ticks.x = element_blank(),

    legend.position = "none",

    plot.margin = margin(
      10, 10, 0, 10
    )
  )

intersection_dots <- ggplot(

  intersection_matrix,

  aes(

    x = Intersection,

    y = Study_Y
  )
) +

  geom_segment(

    data = connection_data,

    aes(

      x = Intersection,

      xend = Intersection,

      y = Ymin,

      yend = Ymax
    ),

    inherit.aes = FALSE,

    linewidth = 0.8,

    colour = "#26323D"
  ) +

  geom_point(

    aes(
      colour = factor(Member)
    ),

    size = 3.5
  ) +

  scale_colour_manual(

    values = c(

      "0" = "#D9DDE2",

      "1" = "#26323D"
    )
  ) +

  scale_y_continuous(

    breaks = 1:3,

    labels = levels(
      intersection_matrix$Study
    )
  ) +

  labs(

    x = NULL,

    y = NULL
  ) +

  theme_pub +

  theme(

    axis.text.x = element_blank(),

    axis.ticks = element_blank(),

    axis.line = element_blank(),

    legend.position = "none",

    plot.margin = margin(
      0, 10, 10, 10
    )
  )

f4b <- intersection_bars /
  intersection_dots +

  plot_layout(
    heights = c(3.5, 1.25)
  )

# ============================================================
# 24. FIGURE 4C
# REVERSE BENCHMARKING
# ============================================================

f4c_data <- reverse %>%

  mutate(

    Classification = unname(
      class_labels[Final_Classification]
    ),

    Classification = factor(

      Classification,

      levels = class_levels
    ),

    Study = recode(

      Previous_Study,

      "Zakharova_2023" =
        "Zakharova (2023)",

      "Mendonca_2025" =
        "de Mendonca (2025)"
    )
  ) %>%

  group_by(Study) %>%

  mutate(

    Total = sum(Patients),

    Percent = 100 *
      Patients /
      Total,

    Study_Label = paste0(

      Study,

      "\n(n = ",

      Total,

      ")"
    ),

    Label = ifelse(

      Percent >= 5,

      paste0(

        Patients,

        "\n",

        sprintf("%.1f%%", Percent)
      ),

      ""
    )
  ) %>%

  ungroup()

f4c <- ggplot(

  f4c_data,

  aes(

    x = Study_Label,

    y = Percent,

    fill = Classification
  )
) +

  geom_col(

    width = 0.65,

    colour = "white",

    linewidth = 0.3
  ) +

  geom_text(

    aes(label = Label),

    position = position_stack(
      vjust = 0.5
    ),

    size = 3.3,

    lineheight = 0.9
  ) +

  scale_fill_manual(

    values = class_colours,

    drop = TRUE
  ) +

  scale_y_continuous(

    breaks = seq(0, 100, 20),

    labels = function(x) {
      paste0(x, "%")
    },

    expand = expansion(
      mult = c(0, 0.01)
    )
  ) +

  labs(

    x = NULL,

    y = "Previous GBM patients (%)"
  ) +

  guides(

    fill = guide_legend(
      nrow = 2,
      byrow = TRUE
    )
  ) +

  theme_pub

# ============================================================
# 25. FIGURE 4D
# H3 HOTSPOT CLASSIFICATION DISCREPANCIES
# ============================================================

f4d_data <- h3 %>%

  transmute(

    Patient = paste0(

      Patient_ID,

      "\n",

      Reviewed_H3_Alteration
    ),

    "Zakharova (2023)" =
      Zakharova_Category,

    "de Mendonca (2025)" =
      Mendonca_Category,

    "Our workflow" =
      Final_Classification
  ) %>%

  pivot_longer(

    cols = -Patient,

    names_to = "Study",

    values_to = "Classification"
  ) %>%

  mutate(

    Classification = recode(

      Classification,

      "Non_GBM" = "Non-GBM"
    ),

    Study = factor(

      Study,

      levels = c(

        "Zakharova (2023)",

        "de Mendonca (2025)",

        "Our workflow"
      )
    ),

    Patient = factor(

      Patient,

      levels = rev(unique(Patient))
    )
  )

stopifnot(

  all(

    f4d_data$Classification %in%
      names(benchmark_colours)
  )
)

f4d <- ggplot(

  f4d_data,

  aes(

    x = Study,

    y = Patient,

    fill = Classification
  )
) +

  geom_tile(

    colour = "white",

    linewidth = 1,

    width = 0.96,

    height = 0.91
  ) +

  geom_text(

    aes(

      label = Classification
    ),

    size = 3.1,

    colour = "black"
  ) +

  scale_fill_manual(

    values = benchmark_colours
  ) +

  scale_x_discrete(
    position = "top"
  ) +

  labs(

    x = NULL,

    y = NULL
  ) +

  theme_pub +

  theme(

    legend.position = "none",

    axis.line = element_blank(),

    axis.ticks = element_blank(),

    axis.text.x = element_text(

      size = 8.5,

      face = "bold"
    ),

    axis.text.y = element_text(

      size = 9,

      lineheight = 0.95
    )
  )

# ============================================================
# 26. FIGURE 4E
# BENCHMARK CORROBORATION
# ============================================================

f4e_data <- benchmark %>%

  transmute(

    Cohort = recode(

      Cohort,

      "GBM_CNS5_Principal" =
        "Principal GBM",

      "GBM_CNS5_Conservative" =
        "Conservative GBM",

      "Recovered_LGG" =
        "Recovered LGG"
    ),

    Total,

    Both = Both_Previous,

    One = At_Least_One_Previous -
      Both_Previous,

    Neither = Total -
      At_Least_One_Previous
  ) %>%

  pivot_longer(

    cols = c(

      Both,

      One,

      Neither
    ),

    names_to = "Agreement",

    values_to = "Patients"
  ) %>%

  mutate(

    Cohort = factor(

      Cohort,

      levels = c(

        "Recovered LGG",

        "Conservative GBM",

        "Principal GBM"
      )
    ),

    Agreement = recode(

      Agreement,

      "Both" = "Both studies",

      "One" = "One study",

      "Neither" = "Neither study"
    ),

    Agreement = factor(

      Agreement,

      levels = c(

        "Both studies",

        "One study",

        "Neither study"
      )
    ),

    Percent = 100 *
      Patients /
      Total,

    Label = ifelse(

      Patients > 0 & Percent >= 7,

      paste0(

        Patients,

        " (",

        sprintf("%.1f", Percent),

        "%)"
      ),

      ""
    )
  )

f4e <- ggplot(

  f4e_data,

  aes(

    x = Percent,

    y = Cohort,

    fill = Agreement
  )
) +

  geom_col(

    width = 0.58,

    colour = "white",

    linewidth = 0.3
  ) +

  geom_text(

    aes(label = Label),

    position = position_stack(
      vjust = 0.5
    ),

    size = 3.4
  ) +

  scale_fill_manual(

    values = c(

      "Both studies" = "#217A59",

      "One study" = "#D5A13D",

      "Neither study" = "#D9DDE2"
    ),

    drop = FALSE
  ) +

  scale_x_continuous(

    breaks = seq(0, 100, 20),

    labels = function(x) {
      paste0(x, "%")
    },

    expand = expansion(
      mult = c(0, 0.01)
    )
  ) +

  labs(

    x = "Previous GBM classification agreement (%)",

    y = NULL
  ) +

  theme_pub

# ============================================================
# 27. COMBINE FIGURE 4
# ============================================================

# Five panels:
#
# A - Population coverage
# B - Three-study intersection plot
# C - Reverse benchmarking
# D - H3 hotspot discrepancy matrix
# E - Previous study corroboration

# Manual panel tags ensure the intersection plot
# is treated as one panel.

f4a_tag <- f4a +
  labs(tag = "A")

f4b_tag <- f4b +

  plot_annotation(

    tag_levels = list("B", "")
  )

f4c_tag <- f4c +
  labs(tag = "C")

f4d_tag <- f4d +
  labs(tag = "D")

f4e_tag <- f4e +
  labs(tag = "E")

figure4 <- wrap_plots(

  A = f4a_tag,

  B = wrap_elements(
    full = f4b_tag
  ),

  C = f4c_tag,

  D = f4d_tag,

  E = f4e_tag,

  design = "
  AB
  CD
  EE
  "
)

save_figure(

  figure4,

  "Figure_4_Technical_Validation",

  width = 15,

  height = 13
)

# Save individual Figure 4 panels.

save_figure(

  f4a,

  "Figure_4A_Population_Coverage",

  7, 4.5,

  panel_dir
)

save_figure(

  f4b,

  "Figure_4B_Three_Study_Overlap",

  8, 5.5,

  panel_dir
)

save_figure(

  f4c,

  "Figure_4C_Reverse_Benchmarking",

  7, 5.5,

  panel_dir
)

save_figure(

  f4d,

  "Figure_4D_H3_Discrepancies",

  8, 5.5,

  panel_dir
)

save_figure(

  f4e,

  "Figure_4E_Benchmark_Corroboration",

  9, 4.5,

  panel_dir
)

# ============================================================
# 28. EXPORT FIGURE SOURCE DATA
# ============================================================

# Every numerical figure panel is accompanied
# by a machine-readable source data table.

source_tables <- list(

  Figure_1_Population = coverage,

  Figure_1_Nodes = f1_nodes,

  Figure_1_Edges = f1_edges,

  Figure_2_Rules = rules,

  Figure_2_Nodes = f2_nodes,

  Figure_2_Edges = f2_edges,

  Figure_2_Uncertainty = uncertainty,

  Figure_3A = f3a_data,

  Figure_3B = f3b_data,

  Figure_3C = f3c_data,

  Figure_3D = f3d_data,

  Figure_3E = f3e_data,

  Figure_4A = f4a_data,

  Figure_4B = f4b_data,

  Figure_4B_Membership = intersection_matrix,

  Figure_4C = f4c_data,

  Figure_4D = f4d_data,

  Figure_4E = f4e_data
)

for (nm in names(source_tables)) {

  write.csv(

    source_tables[[nm]],

    file.path(

      data_dir,

      paste0(nm, ".csv")
    ),

    row.names = FALSE,

    na = ""
  )
}

# ============================================================
# 29. CONSOLIDATED FIGURE SOURCE DATA WORKBOOK
# ============================================================

wb <- createWorkbook()

header_style <- createStyle(

  fgFill = "#203864",

  fontColour = "#FFFFFF",

  textDecoration = "bold",

  wrapText = TRUE,

  valign = "center"
)

for (nm in names(source_tables)) {

  tab <- source_tables[[nm]]

  addWorksheet(
    wb,
    nm
  )

  writeData(

    wb,

    nm,

    tab,

    headerStyle = header_style,

    withFilter = nrow(tab) > 0
  )

  freezePane(

    wb,

    nm,

    firstRow = TRUE
  )

  setColWidths(

    wb,

    nm,

    cols = seq_len(ncol(tab)),

    widths = 27
  )

  setRowHeights(

    wb,

    nm,

    rows = 1,

    heights = 35
  )
}

setColWidths(

  wb,

  "Figure_2_Rules",

  cols = 2:3,

  widths = 65
)

source_workbook <- file.path(

  data_dir,

  "08B_Publication_Figure_Source_Data.xlsx"
)

saveWorkbook(

  wb,

  source_workbook,

  overwrite = TRUE
)

# ============================================================
# 30. SAVE EDITABLE R FIGURE OBJECTS
# ============================================================

saveRDS(

  list(

    Figure_1 = figure1,

    Figure_2 = figure2,

    Figure_3 = figure3,

    Figure_4 = figure4,

    Figure_3A = f3a,

    Figure_3B = f3b,

    Figure_3C = f3c,

    Figure_3D = f3d,

    Figure_3E = f3e,

    Figure_4A = f4a,

    Figure_4B = f4b,

    Figure_4C = f4c,

    Figure_4D = f4d,

    Figure_4E = f4e
  ),

  file.path(

    output_dir,

    "GBM_CNS5_Publication_Figure_Objects.rds"
  )
)

# ============================================================
# 31. FIGURE INTERPRETATION NOTES
# ============================================================

figure_notes <- data.frame(

  Figure = c(

    "Figure 1",

    "Figure 2",

    "Figure 3A",

    "Figure 3B",

    "Figure 3C",

    "Figure 3D",

    "Figure 3E",

    "Figure 4A",

    "Figure 4B",

    "Figure 4C",

    "Figure 4D",

    "Figure 4E"
  ),

  Note = c(

    paste(

      "Data integration and population coverage.",

      "Eleven GDC cases remain unassessed."
    ),

    paste(

      "Operational decision-rule overview.",

      "The executable classification script",

      "defines precise decision precedence.",

      "Not independent clinical rediagnosis."
    ),

    paste(

      "All registered GDC cases are included",

      "in project-level denominators."
    ),

    paste(

      "Historical GBM histology is an operational",

      "proxy for qualifying grade 4 histological",

      "features."
    ),

    paste(

      "Unknown marker annotations are not negative.",

      "Curated +7/-10 annotations were not",

      "independently verified as whole-chromosome",

      "alterations."
    ),

    paste(

      "Positive evidence only means the other",

      "marker is not documented positive.",

      "It does not establish that the other",

      "marker is negative."
    ),

    paste(

      "The conservative subset uses additional",

      "study-specific Update 11-informed",

      "sensitivity rules."
    ),

    paste(

      "Coverage describes case inventory",

      "completeness, not diagnostic sensitivity."
    ),

    paste(

      "Intersection counts reflect patient-level",

      "overlap among three GBM classifications."
    ),

    paste(

      "Previous GBM cases not supported by our",

      "workflow are not necessarily incorrect",

      "previous diagnoses."
    ),

    paste(

      "Defining H3 hotspot alterations support",

      "exclusion from the GBM reference cohort.",

      "No alternative clinical diagnosis",

      "is assigned by this figure."
    ),

    paste(

      "Agreement with previous classifications",

      "provides cross-study corroboration,",

      "not independent clinical validation."
    )
  )
)

write.csv(

  figure_notes,

  file.path(

    data_dir,

    "Figure_Interpretation_Notes.csv"
  ),

  row.names = FALSE
)

# ============================================================
# 32. FINAL FIGURE INVENTORY
# ============================================================

main_names <- c(

  "Figure_1_Data_Integration_Workflow",

  "Figure_2_Classification_Workflow",

  "Figure_3_Classification_and_Evidence",

  "Figure_4_Technical_Validation"
)

figure_inventory <- expand.grid(

  Figure = main_names,

  Format = c(
    "pdf",
    "png",
    "tiff"
  ),

  stringsAsFactors = FALSE
)

figure_inventory$Path <- file.path(

  output_dir,

  paste0(

    figure_inventory$Figure,

    ".",

    figure_inventory$Format
  )
)

figure_inventory$Exists <- file.exists(

  figure_inventory$Path
)

figure_inventory$Bytes <- file.info(

  figure_inventory$Path
)$size

stopifnot(

  all(figure_inventory$Exists),

  all(figure_inventory$Bytes > 0),

  get_qc("Principal_GBM") == 387,

  get_qc("Conservative_GBM") == 357
)

write.csv(

  figure_inventory,

  file.path(

    output_dir,

    "Publication_Figure_Inventory.csv"
  ),

  row.names = FALSE
)

# ============================================================
# 33. SESSION INFORMATION
# ============================================================

writeLines(

  capture.output(
    sessionInfo()
  ),

  file.path(

    output_dir,

    "Session_Info.txt"
  )
)

# ============================================================
# 34. FINAL CONSOLE REPORT
# ============================================================

cat("\n============================================\n")

cat("     GBM-CNS5 PUBLICATION FIGURES\n")

cat("============================================\n")

cat("\nSOURCE AUDIT STATUS: PASS\n")

cat(
  "Technical checks passed:",
  get_qc("Passed_checks"),
  "\n"
)

cat(
  "Principal GBM:",
  get_qc("Principal_GBM"),
  "\n"
)

cat(
  "Conservative GBM:",
  get_qc("Conservative_GBM"),
  "\n"
)

cat("\nMAIN FIGURES GENERATED: 4\n")

cat("\nINDIVIDUAL NUMERICAL PANELS: 10\n")

cat("\nFORMATS: PDF, PNG, TIFF\n")

cat("\nMAIN FIGURE INVENTORY\n\n")

print(

  figure_inventory,

  row.names = FALSE
)

cat("\nOUTPUT DIRECTORY:\n")

cat(
  output_dir,
  "\n"
)

cat("\nFIGURE SOURCE DATA:\n")

cat(
  source_workbook,
  "\n"
)

cat("\nPUBLICATION SCOPE:\n")

cat(
  "Data Descriptor and reproducible",
  "GBM classification workflow.\n"
)

cat(
  "No survival or downstream biological",
  "analyses performed.\n"
)

cat(
  "Frozen diagnostic classifications",
  "remain unchanged.\n"
)

cat("\nPUBLICATION FIGURE GENERATION: COMPLETE\n")

cat("============================================\n")
