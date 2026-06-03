library(dplyr)
library(readr)
library(ggplot2)
library(ggpubr)
library(tidyr)
library(broom)

#-----------------------------
# OUTPUT
#-----------------------------
out_dir <- "D:/Bateria/"

dir.create(out_dir, showWarnings = FALSE)
dir.create(paste0(out_dir,"/Order_Before"), showWarnings = FALSE)
dir.create(paste0(out_dir,"/Sex_Order"), showWarnings = FALSE)
dir.create(paste0(out_dir,"/Order_Only"), showWarnings = FALSE)

#-----------------------------
# LOAD
#-----------------------------
df <- read_csv("D:/Bateria/FINAL_5min.csv", show_col_types = FALSE)

df <- df %>%
  mutate(
    Sex   = Sex_NTT_5min,
    Group = Group_NTT_5min
  )

#-----------------------------
# ORDER
#-----------------------------
df <- df %>%
  mutate(
    Order_NTT = case_when(
      Group %in% c("G1","G2") ~ "First",
      Group %in% c("G3","G6") ~ "Second",
      Group %in% c("G4","G5") ~ "Third"
    ),
    
    Order_MIA = case_when(
      Group %in% c("G4","G3") ~ "First",
      Group %in% c("G1","G5") ~ "Second",
      Group %in% c("G2","G6") ~ "Third"
    ),
    
    Order_SP = case_when(
      Group %in% c("G6","G5") ~ "First",
      Group %in% c("G2","G4") ~ "Second",
      Group %in% c("G1","G3") ~ "Third"
    )
  )

#-----------------------------
# BEFORE
#-----------------------------
df <- df %>%
  mutate(
    Before_NTT = case_when(
      Group %in% c("G1","G2") ~ "None",
      Group %in% c("G3","G5") ~ "MIA_before",
      Group %in% c("G4","G6") ~ "SP_before"
    ),
    
    Before_MIA = case_when(
      Group %in% c("G3","G4") ~ "None",
      Group %in% c("G1","G5") ~ "NTT_before",
      Group %in% c("G2","G6") ~ "SP_before"
    ),
    
    Before_SP = case_when(
      Group %in% c("G5","G6") ~ "None",
      Group %in% c("G1","G3") ~ "MIA_before",
      Group %in% c("G2","G4") ~ "NTT_before"
    )
  )

#=============================
# VARIABLES
#=============================

NTT_vars <- c(
  "Distance_cm_NTT_5min",
  "Mean_speed_cm_s_NTT_5min",
  "Top_time_s_NTT_5min",
  "Mean_dist_from_bottom_cm_NTT_5min",
  "Boldness_index_NTT_5min"
)

MIA_vars <- c(
  "Distance_cm_MIA_5min",
  "Mean_speed_MIA_5min",
  "Dist_mirror_mean_MIA_5min",
  "Dynamic_aggression_MIA_5min"
)

SP_vars <- c(
  "Distance_cm_SP_5min",
  "Mean_speed_SP_5min",
  "Dist_stim_mean_SP_5min",
  "Time_stim_SP_5min"
)

#=============================
# COLORS
#=============================

cols_before <- c(
  "None"        = "#bdbdbd",
  "NTT_before"  = "#A9D6E5",
  "MIA_before"  = "#FFD6A5",
  "SP_before"   = "#B8E0B8"
)

cols_sex <- c(
  "F" = "#CDB4DB",
  "M" = "#BDE0FE"
)

cols_order <- c(
  "First"  = "#A9D6E5",
  "Second" = "#FFD6A5",
  "Third"  = "#B8E0B8"
)

#=============================
# MEAN SEM
#=============================

plot_mean_sem <- function(data, var, x, fill, title){
  
  ggplot(data, aes_string(x, var, fill=fill)) +
    
    stat_summary(
      fun=mean,
      geom="bar",
      position=position_dodge(.75),
      width=.65
    ) +
    
    stat_summary(
      fun.data=mean_se,
      geom="errorbar",
      position=position_dodge(.75),
      width=.2
    ) +
    
    geom_jitter(
      position=position_jitterdodge(.4,.75),
      size=1.2,
      alpha=.6
    ) +
    
    scale_fill_manual(values=get(paste0("cols_",tolower(fill)))) +
    theme_classic() +
    ggtitle(title)
  
}

#=============================
# ONE WAY ORDER PLOT
#=============================

plot_order_only <- function(data, var, order){
  
  ggplot(data, aes_string(order, var, fill=order)) +
    
    stat_summary(
      fun=mean,
      geom="bar",
      width=.65
    ) +
    
    stat_summary(
      fun.data=mean_se,
      geom="errorbar",
      width=.2
    ) +
    
    geom_jitter(
      width=.15,
      size=1.2,
      alpha=.6
    ) +
    
    scale_fill_manual(values=cols_order) +
    theme_classic() +
    ggtitle(paste("Order:",var))
  
}

#=============================
# STATS
#=============================

anova_all <- data.frame()
tukey_all <- data.frame()
anova_order <- data.frame()
tukey_order <- data.frame()

run_two_way <- function(data, var, order, before, test){
  
  model <- aov(
    as.formula(paste(var,"~",order,"*",before)),
    data=data
  )
  
  anova_tab <- broom::tidy(model)
  anova_tab$Variable <- var
  anova_tab$Test <- test
  
  tk <- TukeyHSD(model)
  tk <- broom::tidy(tk)
  
  tk$Variable <- var
  tk$Test <- test
  
  return(list(anova=anova_tab,tukey=tk))
}

run_oneway <- function(data, var, order, test){
  
  model <- aov(
    as.formula(paste(var,"~",order)),
    data=data
  )
  
  anova_tab <- broom::tidy(model)
  anova_tab$Variable <- var
  anova_tab$Test <- test
  
  tk <- TukeyHSD(model)
  tk <- broom::tidy(tk)
  
  tk$Variable <- var
  tk$Test <- test
  
  return(list(anova=anova_tab,tukey=tk))
}

#=============================
# PDF ORDER ONLY
#=============================

pdf(paste0(out_dir,"/Order_only.pdf"),7,5)

for(v in NTT_vars){
  
  p <- plot_order_only(df,v,"Order_NTT")
  print(p)
  
  ggsave(
    paste0(out_dir,"/Order_Only/NTT_",v,".png"),
    p,width=7,height=5
  )
  
  res <- run_oneway(df,v,"Order_NTT","NTT")
  anova_order <- rbind(anova_order,res$anova)
  tukey_order <- rbind(tukey_order,res$tukey)
  
}

for(v in MIA_vars){
  
  p <- plot_order_only(df,v,"Order_MIA")
  print(p)
  
  ggsave(
    paste0(out_dir,"/Order_Only/MIA_",v,".png"),
    p,width=7,height=5
  )
  
  res <- run_oneway(df,v,"Order_MIA","MIA")
  anova_order <- rbind(anova_order,res$anova)
  tukey_order <- rbind(tukey_order,res$tukey)
  
}

for(v in SP_vars){
  
  p <- plot_order_only(df,v,"Order_SP")
  print(p)
  
  ggsave(
    paste0(out_dir,"/Order_Only/SP_",v,".png"),
    p,width=7,height=5
  )
  
  res <- run_oneway(df,v,"Order_SP","SP")
  anova_order <- rbind(anova_order,res$anova)
  tukey_order <- rbind(tukey_order,res$tukey)
  
}

dev.off()

#=============================
# SAVE
#=============================

write.csv(
  anova_order,
  paste0(out_dir,"/Order_only_ANOVA.csv"),
  row.names=FALSE
)

write.csv(
  tukey_order,
  paste0(out_dir,"/Order_only_Tukey.csv"),
  row.names=FALSE
)