# ═══════════════════════════════════════════════════════════════════════════════
#  Heatmap with Clustering, Color Key & Histogram
#  Reads data directly from an xlsx file in the working directory
# ═══════════════════════════════════════════════════════════════════════════════

# ── 0. Install / load packages ─────────────────────────────────────────────────
pkgs <- c("openxlsx", "gplots", "dendextend")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(openxlsx)
library(gplots)
library(dendextend)


# ══════════════════════════════════════════════════════════════════════════════
#  STEP 1 ── READ DATA FROM XLSX
#  • Place your xlsx file in the working directory (or update the path below)
#  • First column must contain row/treatment names
#  • Remaining columns should be numeric variables (parameters)
# ══════════════════════════════════════════════════════════════════════════════

xlsx_path <- "heatmap_data.xlsx"   # ← change filename/path as needed
sheet     <- 1                     # ← sheet index or name, e.g. "Heatmap_Data"

df <- read.xlsx(xlsx_path, sheet = sheet)

# First column → row names, then convert to numeric matrix
rownames(df) <- df[[1]]
df[[1]]      <- NULL
mat          <- as.matrix(df)


# ══════════════════════════════════════════════════════════════════════════════
#  STEP 2 ── PLOT HEATMAP
# ══════════════════════════════════════════════════════════════════════════════

# ── Color palette (blue → cyan → green → yellow → orange → red) ───────────────
my_palette <- colorRampPalette(
  c("blue", "cyan", "green", "yellow", "orange", "red")
)(100)

# ── Hierarchical clustering ────────────────────────────────────────────────────
row_dend <- as.dendrogram(hclust(dist(mat),    method = "complete"))
col_dend <- as.dendrogram(hclust(dist(t(mat)), method = "complete"))

# ── Color dendrogram branches ─────────────────────────────────────────────────
row_dend_colored <- color_branches(row_dend, k = 3,
                                   col = c("magenta", "dodgerblue", "green3"))
col_dend_colored <- color_branches(col_dend, k = 2,
                                   col = c("green3", "black"))

# ── Sidebar strip colors (match branch colors) ────────────────────────────────
row_k    <- cutree(row_dend, k = 3)
row_cols <- c("1" = "magenta", "2" = "dodgerblue", "3" = "green3")[as.character(row_k)]

col_k    <- cutree(col_dend, k = 2)
col_cols <- c("1" = "green3", "2" = "black")[as.character(col_k)]

# ── Save to PDF ────────────────────────────────────────────────────────────────
pdf("heatmap_output.pdf", width = 14, height = 10)  # ← change output path as needed

heatmap.2(
  mat,
  # dendrograms
  Rowv           = row_dend_colored,
  Colv           = col_dend_colored,
  dendrogram     = "both",
  # colors
  col            = my_palette,
  # color key + histogram (top-left panel)
  key            = TRUE,
  key.title      = "Color Key\nand Histogram",
  key.xlab       = "Value",
  density.info   = "histogram",
  densadj        = 0.25,
  keysize        = 1.8,
  # white dashed trace lines across columns
  trace          = "column",
  tracecol       = "white",
  linecol        = "white",
  # colored sidebars
  RowSideColors  = row_cols,
  ColSideColors  = col_cols,
  # scaling: use "row" or "column" if data is NOT already z-scored
  scale          = "none",
  # labels
  cexRow         = 0.85,
  cexCol         = 0.85,
  srtCol         = 45,
  adjCol         = c(1, 1),
  # layout proportions
  lhei           = c(2, 5),
  lwid           = c(1.5, 5),
  margins        = c(10, 18)
)

dev.off()
cat("✔ Heatmap saved to: heatmap_output.pdf\n")

# ── Save to high-resolution JPG ────────────────────────────────────────────────
jpeg(
  filename = "heatmap_output.jpg",  # ← change output path as needed
  width    = 14,
  height   = 10,
  units    = "in",
  res      = 600,                   # 600 dpi – publication quality
  quality  = 100                    # maximum JPEG quality (no compression artefacts)
)

heatmap.2(
  mat,
  Rowv           = row_dend_colored,
  Colv           = col_dend_colored,
  dendrogram     = "both",
  col            = my_palette,
  key            = TRUE,
  key.title      = "Color Key\nand Histogram",
  key.xlab       = "Value",
  density.info   = "histogram",
  densadj        = 0.25,
  keysize        = 1.8,
  trace          = "column",
  tracecol       = "white",
  linecol        = "white",
  RowSideColors  = row_cols,
  ColSideColors  = col_cols,
  scale          = "none",
  cexRow         = 0.85,
  cexCol         = 0.85,
  srtCol         = 45,
  adjCol         = c(1, 1),
  lhei           = c(2, 5),
  lwid           = c(1.5, 5),
  margins        = c(10, 18)
)

dev.off()
cat("✔ Heatmap saved to: heatmap_output.jpg (600 dpi)\n")
