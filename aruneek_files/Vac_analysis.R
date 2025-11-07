# Check and install required packages if not installed
if (!require("readxl")) install.packages("readxl")
if (!require("dplyr")) install.packages("dplyr")
if (!require("broom")) install.packages("broom")
if (!require("readxl")) install.packages("readxl")
library(readxl)

vax_data<-read_excel("final_merged_final.xlsx")
vax_data <- vax_data %>% filter(vaccinecovidsequenceupd != 1)

vax_data$vaccinecovidsequenceupd = as.numeric(vax_data$vaccinecovidsequenceupd)
vax_data$age = as.numeric(vax_data$age)

# Specify the column names explicitly
variables <- c("STROOP_accuracy", "STROOP_avgRT", "STROOP_base_accuracy", 
               "STROOP_base_avgRT", "STROOP_main_accuracy", "STROOP_main_avgRT", 
               "STROOP_cong_accuracy", "STROOP_cong_avgRT", "STROOP_incong_accuracy", 
               "STROOP_incong_avgRT", "STROOP_IE_RT", "STROOP_rAEI_RT", 
               "STROOP_IE_err", "STROOP_rAEI_err", "STROOP_IE_acc", 
               "ZEROBACK_score", "ZEROBACK_matchRate", "ZEROBACK_missRate", 
               "ZEROBACK_falseAlarms", "ZEROBACK_avgRT", "ZEROBACK_dPrime", 
               "ONEBACK_score", "ONEBACK_matchRate", "ONEBACK_missRate", 
               "ONEBACK_falseAlarms", "ONEBACK_avgRT", "ONEBACK_dPrime", 
               "TWOBACK_score", "TWOBACK_matchRate", "TWOBACK_missRate", 
               "TWOBACK_falseAlarms", "TWOBACK_avgRT", "TWOBACK_dPrime", 
               "zero_one_dPrime", "one_two_dPrime", "zero_two_dPrime", 
               "zero_one_avgRT", "one_two_avgRT", "zero_two_avgRT", 
               "MST_testing_accuracy", "MST_old_accuracy", "MST_sim_accuracy", 
               "MST_new_accuracy", "MST_testing_avgRT", "MST_old_avgRT", 
               "MST_sim_avgRT", "MST_new_avgRT", "MST_LDI", "MST_trad", 
               "MST_REC", "MST_perf_old", "MST_perf_sim1", "MST_perf_sim2", 
               "MST_perf_sim3", "MST_perf_sim4", "MST_perf_sim5", "MST_perf_new")

results_list <- list()

i = 0
for (variable in variables) {
  
  i = i +1
  
  vax_data[[variable]] = as.numeric(vax_data[[variable]])
  
  ancova_out <- aov(vax_data[[variable]] ~ vax_data$vaccinecovidsequenceupd + 
                      vax_data$age + vax_data$gender + vax_data$region + vax_data$education + vax_data$timesince_infLatest)
  
  ancova_summary <- summary(ancova_out)
  
  p_value_vaccinecovidsequenceupd <- ancova_summary[[1]]$`Pr(>F)`[1]
  
  table_data <- data.frame(Parameter = variable,
                           P_value = p_value_vaccinecovidsequenceupd)
  
  results_list[[i]] <- table_data
}

all_results <- do.call(rbind, results_list)
filtered_results <- all_results[all_results$P_value < 0.05, ]

variables_of_interest <- filtered_results$Parameter

emmeans_results <- list()

vax_data_n <- as.data.frame(vax_data)
library(dplyr)
library(broom)

for (variable in variables_of_interest) {
  
  lm_model <- lm(as.formula(paste(variable, "~ vaccinecovidsequenceupd + age + gender + region + education")), data = vax_data_n)
  
  emmeans_result <- tidy(emmeans::emmeans(lm_model, ~ vaccinecovidsequenceupd))
  
  emmeans_results[[variable]] <- emmeans_result
}

print(emmeans_results)