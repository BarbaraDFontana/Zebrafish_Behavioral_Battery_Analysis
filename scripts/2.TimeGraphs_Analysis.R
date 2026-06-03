library(dplyr)
library(readr)
library(ggplot2)
library(tidyr)
library(lme4)
library(lmerTest)
library(emmeans)

#=============================
# OUTPUT
#=============================

out_dir <- "D:/Bateria/"

dir.create(out_dir, showWarnings = FALSE)
dir.create(paste0(out_dir,"/NTT"), showWarnings = FALSE)
dir.create(paste0(out_dir,"/MIA"), showWarnings = FALSE)
dir.create(paste0(out_dir,"/SP"), showWarnings = FALSE)

#=============================
# LOAD
#=============================

df <- read_csv("D:/Bateria/FINAL_30s.csv", show_col_types = FALSE)

df <- df %>%
  filter(
    bin_NTT_30s %in% 1:10,
    bin_MIA_30s %in% 1:10,
    bin_SP_30s %in% 1:10
  )

df <- df %>%
  mutate(
    bin_NTT_30s = factor(bin_NTT_30s, levels = 1:10),
    bin_MIA_30s = factor(bin_MIA_30s, levels = 1:10),
    bin_SP_30s  = factor(bin_SP_30s,  levels = 1:10)
  )

df <- df %>%
  mutate(
    Time_NTT = as.numeric(as.character(bin_NTT_30s)) * 30,
    Time_MIA = as.numeric(as.character(bin_MIA_30s)) * 30,
    Time_SP  = as.numeric(as.character(bin_SP_30s))  * 30
  )
#=============================
# ORDER (same logic as before)
#=============================

df <- df %>%
  mutate(
    Order_NTT = case_when(
      Group_NTT_30s %in% c("G1","G2") ~ "First",
      Group_NTT_30s %in% c("G3","G6") ~ "Second",
      Group_NTT_30s %in% c("G4","G5") ~ "Third"
    ),
    
    Order_MIA = case_when(
      Group_NTT_30s %in% c("G4","G3") ~ "First",
      Group_NTT_30s %in% c("G1","G5") ~ "Second",
      Group_NTT_30s %in% c("G2","G6") ~ "Third"
    ),
    
    Order_SP = case_when(
      Group_NTT_30s %in% c("G6","G5") ~ "First",
      Group_NTT_30s %in% c("G2","G4") ~ "Second",
      Group_NTT_30s %in% c("G1","G3") ~ "Third"
    )
  )

#=============================
# COLORS
#=============================

cols_order <- c(
  "First"  = "#A9D6E5",
  "Second" = "#FFD6A5",
  "Third"  = "#B8E0B8"
)


#####################  LABELS
label_map <- list(
  
  # NTT
  Distance_cm_NTT_30s = list(
    title = "NTT Distance Traveled",
    y = "Distance (cm)"
  ),
  
  Mean_speed_cm_s_NTT_30s = list(
    title = "NTT Mean Speed",
    y = "Speed (cm/s)"
  ),
  
  Top_time_s_NTT_30s = list(
    title = "NTT Time Spent in the Top Zone",
    y = "Time (s)"
  ),
  
  Mean_dist_from_bottom_cm_NTT_30s = list(
    title = "NTT Distance from Bottom",
    y = "Distance (cm)"
  ),
  
  # MIA
  Distance_cm_MIA_30s = list(
    title = "MIA Distance Traveled",
    y = "Distance (cm)"
  ),
  
  Mean_speed_MIA_30s = list(
    title = "MIA Mean Speed",
    y = "Speed (cm/s)"
  ),
  
  Dist_mirror_mean_MIA_30s = list(
    title = "MIA Distance from Mirror",
    y = "Distance (cm)"
  ),
  
  Dynamic_aggression_MIA_30s = list(
    title = "MIA Dynamic Distance from the Mirror",
    y = "Dynamic Index"
  ),
  
  # SP
  Distance_cm_SP_30s = list(
    title = "SP Distance Traveled",
    y = "Distance (cm)"
  ),
  
  Mean_speed_SP_30s = list(
    title = "SP Mean Speed",
    y = "Speed (cm/s)"
  ),
  
  Dist_stim_mean_SP_30s = list(
    title = "SP Distance from Conspecific",
    y = "Distance (cm)"
  ),
  
  Time_stim_SP_30s = list(
    title = "SP Time Spent in the Conspecific Zone",
    y = "Time (s)"
  )
  
)
#=============================
# LINE PLOT FUNCTION
#=============================

plot_timecourse <- function(data, var, time, order){
  
  lab <- label_map[[var]]
  
  p <- ggplot(data,
              aes_string(
                x = time,
                y = var,
                color = order,
                group = order
              )) +
    
    stat_summary(fun.data = mean_se, geom = "errorbar", width = 5) +
    
    stat_summary(
      fun = mean,
      geom = "line",
      linewidth = 1.0
    ) +
    
    stat_summary(
      fun = mean,
      geom = "point",
      size = 3
    ) +
    
    scale_color_manual(values = cols_order) +
    
    scale_x_continuous(
      breaks = seq(30,300,30)
    ) +
    
    theme_classic() +
    labs(
      x = "Time (s)",
      y = lab$y,
      title = lab$title
    )
  
  #================================
  # FIXED Y SCALES
  #================================
  #================================
  # FIXED Y SCALES (SAFE)
  #================================
  
  # distance traveled
  if(var %in% c(
    "Distance_cm_NTT_30s",
    "Distance_cm_MIA_30s",
    "Distance_cm_SP_30s"
  )){
    p <- p + 
      coord_cartesian(ylim = c(0,200)) +
      scale_y_continuous(breaks = seq(0,200,50))
  }
  
  # spatial distances
  if(var %in% c(
    "Mean_dist_from_bottom_cm_NTT_30s",
    "Dist_mirror_mean_MIA_30s",
    "Dist_stim_mean_SP_30s"
  )){
    p <- p + 
      coord_cartesian(ylim = c(0,5)) +
      scale_y_continuous(breaks = seq(0,5,1))
  }
  
  return(p)
}
#=============================
# MIXED MODEL FUNCTION
#=============================

run_rm <- function(data, var, time, order){
  
  d <- data %>%
    select(ID, all_of(order), all_of(time), all_of(var)) %>%
    rename(
      Order = all_of(order),
      Time  = all_of(time),
      Value = all_of(var)
    ) %>%
    filter(!is.na(Value)) %>%
    mutate(
      ID    = factor(ID),
      Order = factor(Order),
      Time  = factor(Time)
    )
  
  model <- lmer(
    Value ~ Order * Time + (1|ID),
    data = d
  )
  
  anova_res <- anova(model)
  
  posthoc <- emmeans(model, pairwise ~ Order | Time)
  posthoc <- as.data.frame(posthoc$contrasts)
  
  list(
    model = model,
    anova = anova_res,
    posthoc = posthoc
  )
}
#========================================================
# NTT VARIABLES
#========================================================

NTT_vars <- c(
  "Distance_cm_NTT_30s",
  "Mean_speed_cm_s_NTT_30s",
  "Top_time_s_NTT_30s",
  "Mean_dist_from_bottom_cm_NTT_30s"
)

pdf(paste0(out_dir,"/NTT_timecourse.pdf"),8,6)

ntt_stats <- list()

for(v in NTT_vars){
  
  p <- plot_timecourse(
    df,
    v,
    "Time_NTT",
    "Order_NTT"
  )
  
  print(p)
  
  ggsave(
    paste0(out_dir,"/NTT/",v,".png"),
    p,
    width=8,
    height=6
  )
  
  res <- run_rm(
    df,
    v,
    "Time_NTT",
    "Order_NTT"
  )
  
  ntt_stats[[v]] <- res
}

dev.off()

#========================================================
# MIA VARIABLES
#========================================================

MIA_vars <- c(
  "Distance_cm_MIA_30s",
  "Mean_speed_MIA_30s",
  "Dist_mirror_mean_MIA_30s",
  "Dynamic_aggression_MIA_30s"
)

pdf(paste0(out_dir,"/MIA_timecourse.pdf"),8,6)

mia_stats <- list()

for(v in MIA_vars){
  
  p <- plot_timecourse(
    df,
    v,
    "Time_NTT",
    "Order_MIA"
  )
  
  print(p)
  
  ggsave(
    paste0(out_dir,"/MIA/",v,".png"),
    p,
    width=8,
    height=6
  )
  
  res <- run_rm(
    df,
    v,
    "Time_NTT",
    "Order_MIA"
  )
  
  mia_stats[[v]] <- res
}

dev.off()

#========================================================
# SP VARIABLES
#========================================================

SP_vars <- c(
  "Distance_cm_SP_30s",
  "Mean_speed_SP_30s",
  "Dist_stim_mean_SP_30s",
  "Time_stim_SP_30s"
)

pdf(paste0(out_dir,"/SP_timecourse.pdf"),8,6)

sp_stats <- list()

for(v in SP_vars){
  
  p <- plot_timecourse(
    df,
    v,
    "Time_SP",
    "Order_SP"
  )
  
  print(p)
  
  ggsave(
    paste0(out_dir,"/SP/",v,".png"),
    p,
    width=8,
    height=6
  )
  
  res <- run_rm(
    df,
    v,
    "Time_SP",
    "Order_SP"
  )
  
  sp_stats[[v]] <- res
}

dev.off()

#=============================
# SAVE STATS
#=============================

saveRDS(ntt_stats, paste0(out_dir,"/NTT_stats.rds"))
saveRDS(mia_stats, paste0(out_dir,"/MIA_stats.rds"))
saveRDS(sp_stats, paste0(out_dir,"/SP_stats.rds"))