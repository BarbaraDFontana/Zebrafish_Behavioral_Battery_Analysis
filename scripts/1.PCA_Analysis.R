# =============================================================================
# PCA – Behavioral battery (NTT / MIA / SP) — 5-min windows
# =============================================================================

library(dplyr)
library(readr)
library(ggplot2)
library(ggrepel)
library(patchwork)
library(vegan)          # betadisper()

set.seed(14)            

# -----------------------------------------------------------------------------
# PATHS
# -----------------------------------------------------------------------------

BASE_PATH  <- "D:/Bateria"                          # change only here
DATA_FILE  <- file.path(BASE_PATH, "FINAL_5min.csv")

out <- function(fname) file.path(BASE_PATH, fname)  # helper

# -----------------------------------------------------------------------------
# LOAD DATA
# -----------------------------------------------------------------------------

df <- read_csv(DATA_FILE, show_col_types = FALSE)

# -----------------------------------------------------------------------------
# SEQUENCE LABELS (ordered factor)
# -----------------------------------------------------------------------------

sequence_labels <- c(
  "NTT→MIA→SP", "NTT→SP→MIA",
  "MIA→NTT→SP", "MIA→SP→NTT",
  "SP→NTT→MIA", "SP→MIA→NTT"
)

df <- df |>
  mutate(
    Sequence = case_when(
      Group_NTT_5min == "G1" ~ "NTT→MIA→SP",
      Group_NTT_5min == "G2" ~ "NTT→SP→MIA",
      Group_NTT_5min == "G3" ~ "MIA→NTT→SP",
      Group_NTT_5min == "G4" ~ "MIA→SP→NTT",
      Group_NTT_5min == "G5" ~ "SP→NTT→MIA",
      Group_NTT_5min == "G6" ~ "SP→MIA→NTT"
    ),
    Sequence = factor(Sequence, levels = sequence_labels)
  )

# -----------------------------------------------------------------------------
# PCA DATASET
# -----------------------------------------------------------------------------

pca_df <- df |>
  select(
    Sex      = Sex_NTT_5min,
    Sequence,
    Mean_dist_from_bottom_cm_NTT_5min,
    Distance_cm_NTT_5min,
    Dist_mirror_mean_MIA_5min,
    Dynamic_aggression_MIA_5min,
    Dist_stim_mean_SP_5min,
    Time_stim_SP_5min
  ) |>
  na.omit()

# -----------------------------------------------------------------------------
# PCA
# -----------------------------------------------------------------------------

pca     <- prcomp(pca_df |> select(-Sex, -Sequence), scale. = TRUE)
scores  <- as.data.frame(pca$x)
scores$Sex      <- pca_df$Sex
scores$Sequence <- pca_df$Sequence

loadings     <- as.data.frame(pca$rotation)
loadings$var <- rownames(loadings)

# -----------------------------------------------------------------------------
# VARIANCE EXPLAINED
# -----------------------------------------------------------------------------

var_explained <- summary(pca)$importance

var_df <- data.frame(
  PC         = paste0("PC", seq_len(ncol(var_explained))),
  Variance   = var_explained[2, ],
  Cumulative = var_explained[3, ]
)

print(var_df)
write.csv(var_df, out("PCA_variance_explained.csv"), row.names = FALSE)

var1 <- round(var_df$Variance[1] * 100, 1)
var2 <- round(var_df$Variance[2] * 100, 1)

# -----------------------------------------------------------------------------
# TOP LOADINGS PER PC
# -----------------------------------------------------------------------------

get_top_loadings <- function(loadings_df, pc, n = 5) {
  loadings_df |>
    mutate(abs_val = abs(.data[[pc]])) |>
    arrange(desc(abs_val)) |>
    select(var, all_of(pc)) |>
    head(n)
}

top_PC1 <- get_top_loadings(loadings, "PC1", 6)
top_PC2 <- get_top_loadings(loadings, "PC2", 6)

print(top_PC1)
print(top_PC2)

write.csv(top_PC1, out("PCA_top_PC1.csv"), row.names = FALSE)
write.csv(top_PC2, out("PCA_top_PC2.csv"), row.names = FALSE)

# -----------------------------------------------------------------------------
# VARIABLE CONTRIBUTIONS (%)
# -----------------------------------------------------------------------------

contrib <- as.data.frame(pca$rotation^2)
contrib$var <- rownames(contrib)

contrib <- contrib |>
  mutate(
    PC1_contrib = PC1 / sum(PC1) * 100,
    PC2_contrib = PC2 / sum(PC2) * 100
  )

write.csv(contrib, out("PCA_variable_contributions.csv"), row.names = FALSE)

# Full loadings table
loadings_table        <- as.data.frame(pca$rotation)
loadings_table$Variable <- rownames(loadings_table)
write.csv(loadings_table, out("PCA_Loadings_Table.csv"), row.names = FALSE)

# -----------------------------------------------------------------------------
# STATISTICS
# -----------------------------------------------------------------------------

# MANOVA — group separation
manova_res <- manova(cbind(PC1, PC2) ~ Sequence, data = scores)
print(summary(manova_res))

# Multivariate dispersion — cluster spread
dist_mat <- dist(scores[, c("PC1", "PC2")])
disp     <- betadisper(dist_mat, scores$Sequence)
print(anova(disp))

# -----------------------------------------------------------------------------
# CLEAN VARIABLE LABELS (for plots)
# -----------------------------------------------------------------------------

loadings$var <- case_match(
  loadings$var,
  "Mean_dist_from_bottom_cm_NTT_5min" ~ "NTT bottom distance",
  "Distance_cm_NTT_5min"              ~ "NTT locomotion",   # adjust if needed
  "Dist_mirror_mean_MIA_5min"         ~ "MIA mirror distance",
  "Dynamic_aggression_MIA_5min"       ~ "MIA aggression",
  "Dist_stim_mean_SP_5min"            ~ "SP stimulus distance",
  "Time_stim_SP_5min"                 ~ "SP stimulus time",
  .default = loadings$var
)

# -----------------------------------------------------------------------------
# PLOTS
# -----------------------------------------------------------------------------

axis_labels <- list(
  x = paste0("PC1 (", var1, "%)"),
  y = paste0("PC2 (", var2, "%)")
)

# Panel A – by Sex
p1 <- ggplot(scores, aes(PC1, PC2, color = Sex)) +
  geom_point(size = 3, alpha = 0.8) +
  stat_ellipse(type = "t", level = 0.68) +
  theme_classic() +
  labs(title = "PCA by Sex", x = axis_labels$x, y = axis_labels$y)

# Panel B – by Sequence
sequence_colors <- c(
  "#1F77B4", "#FF7F0E", "#2CA02C",
  "#9467BD", "#E377C2", "#17BECF"
)

p2 <- ggplot(scores, aes(PC1, PC2, color = Sequence)) +
  geom_point(size = 3, alpha = 0.8) +
  stat_ellipse(type = "t", level = 0.68) +
  scale_color_manual(values = setNames(sequence_colors, sequence_labels)) +
  theme_classic() +
  labs(title = "PCA by Sequence", x = axis_labels$x, y = axis_labels$y)

# Panel C – Loadings biplot
scale_factor <- max(abs(scores$PC1), abs(scores$PC2))

p3 <- ggplot() +
  geom_segment(
    data = loadings,
    aes(x = 0, y = 0, xend = PC1 * scale_factor, yend = PC2 * scale_factor),
    arrow    = arrow(length = unit(0.3, "cm")),
    linewidth = 0.8                              # replaces deprecated `size`
  ) +
  geom_text_repel(
    data = loadings,
    aes(PC1 * scale_factor, PC2 * scale_factor, label = var),
    size = 4.5
  ) +
  geom_hline(yintercept = 0, linetype = 2, alpha = 0.4) +
  geom_vline(xintercept = 0, linetype = 2, alpha = 0.4) +
  theme_classic() +
  labs(title = "Behavioral loadings", x = axis_labels$x, y = axis_labels$y)

# Combined figure
final_plot <- (p1 | p2) / p3

# -----------------------------------------------------------------------------
# SAVE
# -----------------------------------------------------------------------------

# Combined figure
ggsave(out("PCA_behavior_structure.png"), final_plot, width = 10, height = 8, dpi = 300)
ggsave(out("PCA_behavior_structure.pdf"), final_plot, width = 10, height = 8)

# Individual panels
ggsave(out("PCA_Sex.png"),      p1, width = 5, height = 4, dpi = 300)
ggsave(out("PCA_Sex.pdf"),      p1, width = 5, height = 4)

ggsave(out("PCA_Sequence.png"), p2, width = 6, height = 4, dpi = 300)
ggsave(out("PCA_Sequence.pdf"), p2, width = 6, height = 4)

ggsave(out("PCA_Loadings.png"), p3, width = 6, height = 5, dpi = 300)
ggsave(out("PCA_Loadings.pdf"), p3, width = 6, height = 5)

print(final_plot)