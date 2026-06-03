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
# ORDER (TRUE POSITION)
df <- df %>%
  mutate(
    
    # ----------------
    # ORDER
    # ----------------
    
    Order_NTT = case_when(
      Group %in% c("G1","G2") ~ "First",
      Group %in% c("G3","G6") ~ "Second",
      Group %in% c("G4","G5") ~ "Third"
    ),
    
    Order_MIA = case_when(
      Group %in% c("G3","G4") ~ "First",
      Group %in% c("G1","G5") ~ "Second",
      Group %in% c("G2","G6") ~ "Third"
    ),
    
    Order_SP = case_when(
      Group %in% c("G5","G6") ~ "First",
      Group %in% c("G2","G4") ~ "Second",
      Group %in% c("G1","G3") ~ "Third"
    ),
    
    # ----------------
    # BEFORE
    # ----------------
    
    Before_NTT = case_when(
      Group %in% c("G1","G2") ~ "None",
      Group %in% c("G3") ~ "MIA_before",
      Group %in% c("G6") ~ "SP_before",
      Group %in% c("G4") ~ "SP_before",
      Group %in% c("G5") ~ "MIA_before"
    ),
    
    Before_MIA = case_when(
      Group %in% c("G3","G4") ~ "None",
      Group %in% c("G1") ~ "NTT_before",
      Group %in% c("G6") ~ "NTT_before",
      Group %in% c("G2") ~ "SP_before",
      Group %in% c("G5") ~ "SP_before"
    ),
    
    Before_SP = case_when(
      Group %in% c("G5","G6") ~ "None",
      Group %in% c("G1","G4") ~ "MIA_before",
      Group %in% c("G2","G3") ~ "NTT_before"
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
  "F" = "#CDB4DB",   # pastel purple
  "M" = "#BDE0FE"    # pastel soft blue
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
      position = position_jitterdodge(
        jitter.width = .4,
        dodge.width = .75,
        jitter.height = 0
      ),
      size = 1.2,
      alpha = .6
    ) +
    
    scale_fill_manual(values=cols_before) +
    theme_classic() +
    ggtitle(title)
  
}

#=============================
# SEX x ORDER
#=============================

plot_sex_order <- function(data, var, order){
  
  ggplot(data, aes_string(order, var, fill="Sex")) +
    
    stat_summary(
      fun=mean,
      geom="bar",
      position=position_dodge(.75),
      width=.65
    ) +
    
    stat_summary(
      fun.data = function(x){
        
        m  <- mean(x, na.rm=TRUE)
        se <- sd(x, na.rm=TRUE)/sqrt(sum(!is.na(x)))
        
        data.frame(
          y    = m,
          ymin = max(0, m - se),
          ymax = m + se
        )
        
      },
      geom="errorbar",
      position=position_dodge(.75),
      width=.2
    ) +
    
    geom_jitter(
      position=position_jitterdodge(.4,.75),
      size=1.2,
      alpha=.6
    ) +
    
    scale_fill_manual(values=cols_sex) +
    theme_classic() +
    ggtitle(paste("Sex x order -",var))
  
}

#=============================
# STATS
#=============================

anova_all <- data.frame()
tukey_all <- data.frame()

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

run_sex_order <- function(data, var, order, test){
  
  model <- aov(
    as.formula(paste(var,"~ Sex *",order)),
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

anova_sex <- data.frame()
tukey_sex <- data.frame()

#=============================
# PDF 1 ORDER x BEFORE
#=============================

pdf(paste0(out_dir,"/Order_x_Before.pdf"),7,5)

# NTT
for(v in NTT_vars){
  
  p <- plot_mean_sem(df,v,"Order_NTT","Before_NTT",
                     paste("NTT:",v))
  print(p)
  
  ggsave(
    filename = paste0(out_dir,"/Order_Before/NTT_",v,".png"),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
  
  res <- run_two_way(df,v,"Order_NTT","Before_NTT","NTT")
  anova_all <- rbind(anova_all,res$anova)
  tukey_all <- rbind(tukey_all,res$tukey)
  
}


# MIA
for(v in MIA_vars){
  
  p <- plot_mean_sem(df,v,"Order_MIA","Before_MIA",
                     paste("MIA:",v))
  print(p)
  
  ggsave(
    filename = paste0(out_dir,"/Order_Before/MIA_",v,".png"),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
  
  res <- run_two_way(df,v,"Order_MIA","Before_MIA","MIA")
  anova_all <- rbind(anova_all,res$anova)
  tukey_all <- rbind(tukey_all,res$tukey)
  
}

# SP
for(v in SP_vars){
  
  p <- plot_mean_sem(df,v,"Order_SP","Before_SP",
                     paste("SP:",v))
  print(p)
  
  ggsave(
    filename = paste0(out_dir,"/Order_Before/SP_",v,".png"),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
  
  res <- run_two_way(df,v,"Order_SP","Before_SP","SP")
  anova_all <- rbind(anova_all,res$anova)
  tukey_all <- rbind(tukey_all,res$tukey)
  
}

dev.off()

#=============================
# PDF 2 SEX x ORDER
#=============================

pdf(paste0(out_dir,"/Sex_x_Order.pdf"),7,5)

for(v in NTT_vars){
  
  p <- plot_sex_order(df,v,"Order_NTT")
  print(p)
  
  ggsave(
    filename = paste0(out_dir,"/Sex_Order/NTT_",v,".png"),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
  
  res <- run_sex_order(df,v,"Order_NTT","NTT")
  anova_sex <- rbind(anova_sex,res$anova)
  tukey_sex <- rbind(tukey_sex,res$tukey)
  
}

for(v in MIA_vars){
  
  p <- plot_sex_order(df,v,"Order_MIA")
  print(p)
  
  ggsave(
    filename = paste0(out_dir,"/Sex_Order/MIA_",v,".png"),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
  
  res <- run_sex_order(df,v,"Order_MIA","MIA")
  anova_sex <- rbind(anova_sex,res$anova)
  tukey_sex <- rbind(tukey_sex,res$tukey)
  
}

for(v in SP_vars){
  
  p <- plot_sex_order(df,v,"Order_SP")
  print(p)
  
  ggsave(
    filename = paste0(out_dir,"/Sex_Order/SP_",v,".png"),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
  
  res <- run_sex_order(df,v,"Order_SP","SP")
  anova_sex <- rbind(anova_sex,res$anova)
  tukey_sex <- rbind(tukey_sex,res$tukey)
  
}

dev.off()

#=============================
# SAVE STATS
#=============================

write.csv(
  anova_all,
  paste0(out_dir,"/TwoWay_ANOVA.csv"),
  row.names=FALSE
)

write.csv(
  tukey_all,
  paste0(out_dir,"/TwoWay_Tukey.csv"),
  row.names=FALSE
)

write.csv(
  anova_sex,
  paste0(out_dir,"/Sex_Order_ANOVA.csv"),
  row.names=FALSE
)

write.csv(
  tukey_sex,
  paste0(out_dir,"/Sex_Order_Tukey.csv"),
  row.names=FALSE
)