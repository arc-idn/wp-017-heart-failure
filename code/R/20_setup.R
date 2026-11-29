# Step 20. Setup shared by the whole paper: packages, folders, options and the ARC chart and table style. Sourced first by the paper
# (HF_JKN_Analysis.qmd). All paths are relative to the analysis folder (Quarto and RStudio run the chunks of a document in the folder of the
# document). Reads R/arc_style.R; writes nothing except the empty output folders.

# ---- packages: stop with the install call if one is missing ---------------------------------------------------------
.pkgs <- c("bit64", "svglite", "dplyr", "tidyr", "forcats", "stringr", "ggplot2", "scales", "patchwork", "ggrepel", "gt", "sf", "rmapshaper",
           "writexl", "ggalluvial", "survey", "survival", "jsonlite", "knitr")
.miss <- .pkgs[!vapply(.pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(.miss)) stop("Install first: install.packages(c(", toString(dQuote(.miss, FALSE)), "))")
invisible(lapply(c("bit64", "svglite", "dplyr", "tidyr", "forcats", "stringr", "ggplot2", "scales", "patchwork", "ggrepel", "gt"),
                 function(p) suppressPackageStartupMessages(library(p, character.only = TRUE))))

# ---- options and folders ------------------------------------------------------------------------------------------------
options(scipen = 999, OutDec = ".", knitr.kable.NA = "-")
if (!dir.exists("data")) stop("Missing the folder data/ next to this file (see README.md).")

# ---- ARC house style: theme_arc() for charts, gt_arc() for tables, centre palette by name, figures drawn at the width they are shown ---
source("R/arc_style.R")
arc_fig_width(8)
