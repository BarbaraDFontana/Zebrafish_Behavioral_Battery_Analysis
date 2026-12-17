#==============================================================
# 5.TimeOfDay_Analysis.R
# Time of testing (testing slot within each morning batch) as a
# covariate of test-order effects (Reviewer 3, Comment 4 - LabAnimal R1)
#
# Assumptions:
#  - IDs were assigned in testing order
#  - 4 batches of consecutive IDs (1-24, 25-48, 49-72, 73-96), each
#    tested in one morning session (09:00-12:00); only the 84 tested
#    animals are in FINAL_5min.csv, so slot = rank of ID within batch
#==============================================================

library(tidyverse)
library(car)   # Anova(), Type II sums of squares

df <- read_csv("D:/Bateria/FINAL_5min.csv", show_col_types = FALSE) %>%
  mutate(
    Group = Group_NTT_5min,
    Batch = ((ID - 1) %/% 24) + 1,
    Order_NTT = case_when(Group %in% c("G1","G2") ~ "First",
                          Group %in% c("G3","G6") ~ "Second",
                          Group %in% c("G4","G5") ~ "Third"),
    Order_MIA = case_when(Group %in% c("G3","G4") ~ "First",
                          Group %in% c("G1","G5") ~ "Second",
                          Group %in% c("G2","G6") ~ "Third"),
    Order_SP  = case_when(Group %in% c("G5","G6") ~ "First",
                          Group %in% c("G2","G4") ~ "Second",
                          Group %in% c("G1","G3") ~ "Third")
  ) %>%
  group_by(Batch) %>%
  mutate(Slot = rank(ID)) %>%      # testing slot among animals tested in the batch
  ungroup()

# 1) Is testing slot balanced across test sequences?
print(anova(lm(Slot ~ Group, data = df)))

# 2) ANCOVA: endpoint ~ test position + testing slot
endpoints <- tribble(
  ~Test, ~Variable,
  "NTT", "Distance_cm_NTT_5min",
  "NTT", "Mean_speed_cm_s_NTT_5min",
  "NTT", "Top_time_s_NTT_5min",
  "NTT", "Mean_dist_from_bottom_cm_NTT_5min",
  "MIA", "Distance_cm_MIA_5min",
  "MIA", "Mean_speed_MIA_5min",
  "MIA", "Dist_mirror_mean_MIA_5min",
  "MIA", "Dynamic_aggression_MIA_5min",
  "SP",  "Distance_cm_SP_5min",
  "SP",  "Mean_speed_SP_5min",
  "SP",  "Dist_stim_mean_SP_5min",
  "SP",  "Time_stim_SP_5min"
)

res <- pmap_dfr(endpoints, function(Test, Variable) {
  f   <- as.formula(paste(Variable, "~", paste0("Order_", Test), "+ Slot"))
  tab <- Anova(lm(f, data = df), type = 2)
  r   <- cor.test(df$Slot, df[[Variable]])
  tibble(Test, Variable,
         F_slot = tab["Slot", "F value"], p_slot = tab["Slot", "Pr(>F)"],
         F_order = tab[1, "F value"],      p_order = tab[1, "Pr(>F)"],
         r_slot = unname(r$estimate),      p_r = r$p.value)
})

print(res, width = Inf)
write_csv(res, "D:/Bateria/TimeOfDay_ANCOVA.csv")
