
# ============================================================
# GBM-CNS5 PROJECT
# 08B_Figure_3_Correction.R
#
# Regenerate the complete combined Figure 3
# Incorporate corrected Figure 3A
# Preserve panels B, C, D and E
# Preserve original publication figures
# ============================================================

setwd(normalizePath(Sys.getenv("GBM_CNS5_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE))

library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)
library(openxlsx)
library(grid)

# ============================================================
# 1. INPUT AND OUTPUT
# ============================================================

output_dir <- "07_Figures/Data_Descriptor"

panel_dir <- file.path(
  output_dir,
  "Individual_Panels"
)

data_dir <- file.path(
  output_dir,
  "Figure_Source_Data"
)

objects_file <- file.path(
  output_dir,
  "GBM_CNS5_Publication_Figure_Objects.rds"
)

resource_file <- file.path(
  "09_Final_Resource",
  "GBM_CNS5_Final_Resource.xlsx"
)

stopifnot(
  file.exists(objects_file),
  file.exists(resource_file)
)

# ============================================================
# 2. COPY INPUT FILES LOCALLY
# ============================================================

local_objects <- tempfile(fileext = ".rds")

local_resource <- tempfile(fileext = ".xlsx")

stopifnot(

  file.copy(
    objects_file,
    local_objects,
    overwrite = TRUE
  ),

  file.copy(
    resource_file,
    local_resource,
    overwrite = TRUE
  )
)

figure_objects <- readRDS(local_objects)

resource <- read.xlsx(
  local_resource,
  sheet = "Complete_Patient_Resource"
)

stopifnot(

  all(
    c(
      "Figure_3B",
      "Figure_3C",
      "Figure_3D",
      "Figure_3E"
    ) %in% names(figure_objects)
  ),

  nrow(resource) == 1133,

  !anyDuplicated(resource$Patient_ID)
)

# ============================================================
# 3. CLASSIFICATION LABELS AND COLOURS
# ============================================================

class_labels <- c(

  "CNS5_GBM_Supported" = "Supported GBM",

  "CNS5_GBM_Provisional" = "Provisional GBM",

  "Non_GBM" = "Non-GBM",

  "Unresolved" = "Unresolved",

  "Not_Assessed" = "Not assessed"
)

class_levels <- unname(class_labels)

class_colours <- c(

  "Supported GBM" = "#217A59",

  "Provisional GBM" = "#D5A13D",

  "Non-GBM" = "#547BA8",

  "Unresolved" = "#92979F",

  "Not assessed" = "#D9DDE2"
)

# ============================================================
# 4. GENERATE CORRECTED FIGURE 3A DATA
# ============================================================

f3a_data <- resource %>%

  transmute(

    GDC_Project,

    Classification = unname(
      class_labels[Final_Classification]
    )
  ) %>%

  count(
    GDC_Project,
    Classification,
    name = "Patients"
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

# ============================================================
# 5. QUALITY CONTROL
# ============================================================

stopifnot(

  nrow(f3a_data) == 10,

  sum(f3a_data$Patients) == 1133,

  !anyNA(f3a_data$Classification),

  !anyNA(f3a_data$Project_Label),

  all(nchar(f3a_data$Label) > 0),

  sum(

    f3a_data$Patients[
      f3a_data$Classification == "Supported GBM"
    ]

  ) == 387,

  sum(

    f3a_data$Patients[
      f3a_data$Classification == "Provisional GBM"
    ]

  ) == 127
)

print(f3a_data)

# ============================================================
# 6. CORRECTED FIGURE 3A
# ============================================================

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

    size = 3.5,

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

  theme_classic(

    base_size = 12,

    base_family = "sans"
  ) +

  theme(

    legend.position = "none",

    strip.background = element_blank(),

    strip.text = element_text(

      face = "bold",

      size = 12
    ),

    axis.text = element_text(

      colour = "black",

      size = 10
    ),

    axis.title = element_text(

      face = "bold",

      size = 11
    ),

    panel.spacing = unit(
      0.8, "cm"
    ),

    plot.margin = margin(
      12, 15, 12, 12
    )
  )

# ============================================================
# 7. RETRIEVE ORIGINAL PANELS B-E
# ============================================================

f3b <- figure_objects$Figure_3B

f3c <- figure_objects$Figure_3C

f3d <- figure_objects$Figure_3D

f3e <- figure_objects$Figure_3E

# Remove any existing panel tags
# before assigning new consistent tags.

f3a <- f3a + labs(tag = NULL)

f3b <- f3b + labs(tag = NULL)

f3c <- f3c + labs(tag = NULL)

f3d <- f3d + labs(tag = NULL)

f3e <- f3e + labs(tag = NULL)

# ============================================================
# 8. ASSEMBLE THE COMPLETE REVISED FIGURE 3
# ============================================================

# Layout:
#
# A A B B
# A A C C
# D D E E
#
# Panel A occupies two rows to accommodate
# all classification counts and percentages.

figure3_revised <- wrap_plots(

  A = f3a,

  B = f3b,

  C = f3c,

  D = f3d,

  E = f3e,

  design = "
AABB
AACC
DDEE
",

  heights = c(
    1,
    1.1,
    1
  ),

  widths = c(
    1,
    1,
    1.1,
    1.1
  )
) +

  plot_annotation(

    tag_levels = "A"
  )

figure3_revised <- figure3_revised &

  theme(

    plot.tag = element_text(

      face = "bold",

      size = 17,

      colour = "black"
    ),

    plot.tag.position = "topleft",

    plot.title = element_blank(),

    plot.subtitle = element_blank(),

    plot.caption = element_blank()
  )

# ============================================================
# 9. EXPORT FUNCTION
# ============================================================

save_figure <- function(
    plot,
    filename,
    width,
    height,
    directory
) {

  dir.create(

    directory,

    recursive = TRUE,

    showWarnings = FALSE
  )

  ggsave(

    filename = file.path(

      directory,

      paste0(filename, ".pdf")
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

      paste0(filename, ".png")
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

      paste0(filename, ".tiff")
    ),

    plot = plot,

    width = width,

    height = height,

    units = "in",

    dpi = 600,

    compression = "lzw",

    bg = "white"
  )
}

# ============================================================
# 10. SAVE COMPLETE COMBINED FIGURE 3
# ============================================================

save_figure(

  plot = figure3_revised,

  filename =
    "Figure_3_Classification_and_Evidence_Revised",

  width = 16,

  height = 13,

  directory = output_dir
)

# ============================================================
# 11. SAVE CORRECTED INDIVIDUAL PANEL 3A
# ============================================================

save_figure(

  plot = f3a,

  filename =
    "Figure_3A_Classification_Outcomes_Revised",

  width = 8,

  height = 8,

  directory = panel_dir
)

# ============================================================
# 12. SAVE REVISED FIGURE OBJECTS
# ============================================================

saveRDS(

  list(

    Figure_3 = figure3_revised,

    Figure_3A = f3a,

    Figure_3B = f3b,

    Figure_3C = f3c,

    Figure_3D = f3d,

    Figure_3E = f3e
  ),

  file.path(

    output_dir,

    "Figure_3_Revised_Objects.rds"
  )
)

# ============================================================
# 13. SAVE CORRECTED FIGURE 3A SOURCE DATA
# ============================================================

dir.create(

  data_dir,

  recursive = TRUE,

  showWarnings = FALSE
)

write.csv(

  f3a_data,

  file.path(

    data_dir,

    "Figure_3A_Revised_Source_Data.csv"
  ),

  row.names = FALSE
)

# ============================================================
# 14. VERIFY COMBINED FIGURE OUTPUT
# ============================================================

output_files <- file.path(

  output_dir,

  paste0(

    "Figure_3_Classification_and_Evidence_Revised",

    c(".pdf", ".png", ".tiff")
  )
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

# ============================================================
# 15. DISPLAY AND OPEN COMBINED FIGURE
# ============================================================

print(figure3_revised)

if (.Platform$OS.type == "windows") {

  shell.exec(

    normalizePath(

      file.path(

        output_dir,

        paste0(

          "Figure_3_Classification_and_Evidence",

          "_Revised.png"
        )
      )
    )
  )
}

# ============================================================
# 16. FINAL REPORT
# ============================================================

cat("\n============================================\n")

cat("REVISED COMBINED FIGURE 3 GENERATED\n")

cat("============================================\n")

cat("\nPanel A: Corrected classification outcomes\n")

cat("Panel B: Original diagnostic routes\n")

cat("Panel C: Original diagnostic marker status\n")

cat("Panel D: Original recovered LGG evidence\n")

cat("Panel E: Original conservative cohort\n")

cat("\nAll 10 classification counts displayed.\n")

cat("All five panels successfully combined.\n")

cat("Original Figure 3 preserved.\n")

cat("Frozen patient classifications unchanged.\n")

cat("\nOUTPUT DIRECTORY:\n")

cat(output_dir, "\n")

cat("============================================\n")
