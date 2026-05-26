
library(jsonlite)
library(tidyverse)
library(readxl)
library(lubridate)
library(tidyjson)
library(zoo)
library(DT)
library(shiny)
library(devtools)
library(dplyr)
library(tidyr)
library(ggplot2)
library(MVQuickGraphs)
library(gridExtra)
library(hms)
library(multcomp)
library(multcompView)
library(emmeans)
library(broom)
library(rstatix) 
library(rcompanion)
library(writexl)
library(car)
library(FSA)

daily_health_log <- read_excel("C:/Users/HallL/OneDrive - DairyNZ Limited/Documents - New Workplace Design/2024_25 1C Productivity/1 Workplace productivity case study farms/Watches/R data/Anonymised 2025 Data set D 250504 Intraday and health log.xlsx")
Watch_particpants <- read_excel("C:/Users/HallL/OneDrive - DairyNZ Limited/Documents - New Workplace Design/2024_25 1C Productivity/1 Workplace productivity case study farms/Watches/R data/Watch particpants.xlsx")


# Daily data --------------------------------------------------------------

daily_health_log_NG <- daily_health_log %>% filter(User_Id != "66973a6696e2dc3a34cdc8ed")
daily_health_log_NG <- daily_health_log_NG %>% mutate(across(c(13,14,15,20,21,22, 23, 28,32,33,34,35,36,37, 39, 40, 41), ~ as.numeric(.)))
daily_health_log_NG <- daily_health_log_NG %>% mutate(total_sleep = Light_Sleep_Duration_s + Deep_Sleep_Duration_s + Rem_Sleep_Duration_s)

daily_health_log_NG <- daily_health_log_NG %>%  rename(participant_uid = User_Id)

daily_health_log_NG <- daily_health_log_NG %>%
  left_join(Watch_particpants %>% dplyr::select(participant_uid, Farm, Role, Location, Milking_frequency, Planned_start_of_calving), by = "participant_uid")



daily_health_log_NG_filtered <- daily_health_log_NG %>% filter(`Wearing_Time_%` >98)


participant_contributions_daily <- daily_health_log_NG_filtered %>%
  group_by(participant_uid) %>%
  summarise(row_count = n()) %>%
  arrange(desc(row_count))

daily_health_log_NG_filtered$Calendar_Date_Local <- as.Date(daily_health_log_NG_filtered$Calendar_Date_Local)


daily_health_log_NG_filtered <- daily_health_log_NG_filtered %>%
  mutate(day_past_before = as.numeric(difftime(Calendar_Date_Local, Planned_start_of_calving, units = "days")))

daily_health_log_NG_filtered <- daily_health_log_NG_filtered %>%
  mutate(Met_minutes_no_base = MET_Minutes_mins - 1440) 

MET_minutes_less_0 <- daily_health_log_NG_filtered %>% filter(Met_minutes_no_base <50)


unique(daily_health_log_NG$participant_uid)
columns_to_plot_daily <- c(14,15,20,21,22, 23,28,32,33,34,35,36,37,68)

daily_health_log_NG_filtered$Farm <- as.factor(daily_health_log_NG_filtered$Farm)



days_per_participant <- daily_health_log_NG_filtered %>%
  distinct(participant_uid, Calendar_Date_Local) %>%   # one row per participant per day
  count(participant_uid, name = "n_days")     # number of days per participant

# 2) Average number of days (data points) across participants
avg_days_per_participant <- days_per_participant %>%
  summarise(avg_days = mean(n_days)) %>%
  pull(avg_days)

avg_days_per_participant

farm1_dd <- daily_health_log_NG %>% filter(Farm == 1)
farm2_dd <- daily_health_log_NG %>% filter(Farm == 2)
farm3_dd <- daily_health_log_NG %>% filter(Farm == 1)
farm5_dd <- daily_health_log_NG %>% filter(Farm == 5)

# Daily plots -------------------------------------------------------------


# Loop through each column index
for (col_index in columns_to_plot_daily) {
  col_name <- names(daily_health_log_NG_filtered)[col_index]
  
  # Create plot with lines for each participant_uid
  daily_plots <- ggplot(daily_health_log_NG_filtered, aes_string(x = "Calendar_Date_Local", y = col_name, group = "participant_uid", color = "participant_uid")) +
    geom_line() +
    labs(title = paste("calendar_date_local vs", col_name), x = "Calendar_Date_Local", y = col_name) +
    theme_minimal()
  
  print(daily_plots)
}

##smoothed by participant, coloured by farm

for (col_index in columns_to_plot_daily) {
  col_name <- names(daily_health_log_NG_filtered)[col_index]
  
  # Create plot with lines for each participant_uid
  daily_plots <- ggplot(daily_health_log_NG_filtered, aes_string(x = "Calendar_Date_Local", y = col_name, group = "participant_uid", color = "participant_uid")) +
    geom_smooth() +
    labs(title = paste("calendar_date_local vs", col_name), x = "Calendar_Date_Local", y = col_name) +
    theme_minimal()
  
  print(daily_plots)
}

#coloured by farm


for (col_index in columns_to_plot_daily) {
  col_name <- names(daily_health_log_NG_filtered)[col_index]
  

daily_plots <- ggplot(daily_health_log_NG_filtered, aes_string(x = "Calendar_Date_Local", y = col_name, group = "Farm", color = "Farm")) +
  geom_line() +
  labs(title = paste("calendar_date_local vs", col_name), x = "Calendar_Date_Local", y = col_name) +
  theme_minimal()

print(daily_plots)
}

##smoothed by farm

for (col_index in columns_to_plot_daily) {
  col_name <- names(daily_health_log_NG_filtered)[col_index]
  
  
  daily_plots <- ggplot(daily_health_log_NG_filtered, aes_string(x = "Calendar_Date_Local", y = col_name, group = "Farm", color = "Farm")) +
    geom_smooth() +
    labs(title = paste("calendar_date_local vs", col_name), x = "Calendar_Date_Local", y = col_name) +
    theme_minimal()+
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    scale_x_date(breaks = seq(min(daily_health_log_NG_filtered$Calendar_Date_Local), max(daily_health_log_NG_filtered$Calendar_Date_Local), by = "7 days"))
  
  
  print(daily_plots)
}


##smmothed by farm and date relative to planned start of calving

for (col_index in columns_to_plot_daily) {
  col_name <- names(daily_health_log_NG_filtered)[col_index]
  
  
  daily_plots_psoc <- ggplot(daily_health_log_NG_filtered, aes_string(x = "day_past_before", y = col_name, group = "Farm", color = "Farm")) +
    geom_smooth() +
    labs(title = paste("Days from planned start of calving vs", col_name), x = "Days from planned start of calving", y = col_name) +
    theme_minimal()+
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
   
  
  
  print(daily_plots_psoc)
}


# Summary stats for daily data --------------------------------------------

median(daily_health_log_NG_filtered$MVPA_mins)
mean(daily_health_log_NG_filtered$MVPA_mins)
sd(daily_health_log_NG_filtered$MVPA_mins)

summary_Farm <- daily_health_log_NG_filtered %>%
  group_by(Farm) %>%
  summarise(
    across(
      c(MET_avg, MVPA_mins, Stress_avg),
      list(
        median = ~ median(.x, na.rm = TRUE),
        IQR    = ~ IQR(.x, na.rm = TRUE)
      ),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )

summary_Farm

#write_xlsx(summary_Farm, "summary_Farm.xlsx")

summary_location <- daily_health_log_NG_filtered %>%
  group_by(Location) %>%
  summarise(
    across(
      c(MET_avg, MVPA_mins, Stress_avg),
      list(
        median = ~ median(.x, na.rm = TRUE),
        IQR    = ~ IQR(.x, na.rm = TRUE)
      ),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )

summary_location

#write_xlsx(summary_location, "summary_location.xlsx")

summary_MF <- daily_health_log_NG_filtered %>%
  group_by(Milking_frequency) %>%
  summarise(
    across(
      c(MET_avg, MVPA_mins, Stress_avg),
      list(
        median = ~ median(.x, na.rm = TRUE),
        IQR    = ~ IQR(.x, na.rm = TRUE)
      ),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )

summary_MF

#write_xlsx(summary_MF, "summary_MF.xlsx")


# ANOVAs for farm factors and daily watch variables -----------------------

## Farm, stress score

daily_health_log_NG_filtered <- daily_health_log_NG_filtered %>% filter(Stress_avg !=0)

ggplot(daily_health_log_NG_filtered, aes(Farm, Stress_avg)) + geom_boxplot() + geom_jitter(width=0.1, alpha=0.4)

m <- lm(Stress_avg ~ Farm, data=daily_health_log_NG_filtered)
par(mfrow=c(1,2)); plot(m, which=1); plot(m, which=2)  # Residual vs fitted; QQ
leveneTest(Stress_avg ~ Farm, data = daily_health_log_NG_filtered)



daily_health_log_NG_filtered %>%
  group_by(Farm) %>%
  shapiro_test(Stress_avg)
##data for farms 3,4,5 not normally distributed p<0.05)

#log transformation

daily_health_log_NG_filtered <- daily_health_log_NG_filtered %>% mutate(log_Stress_avg = log(Stress_avg))
m <- lm(log_Stress_avg ~ Farm, data=daily_health_log_NG_filtered)
par(mfrow=c(1,2)); plot(m, which=1); plot(m, which=2)
leveneTest(log_Stress_avg ~ Farm, data = daily_health_log_NG_filtered)
#levene test still significant so group variences still different - unbalances

#WElches ANOVA

oneway.test(log_Stress_avg ~ Farm, data = daily_health_log_NG_filtered, var.equal = FALSE)
gh_stress_avg_Farm <- games_howell_test(daily_health_log_NG_filtered, log_Stress_avg ~ Farm)


pvec <- gh_stress_avg_Farm %>%
  mutate(comp = paste(group1, group2, sep = "-")) %>%
  select(comp, p.adj) %>%
  deframe()
letters <- multcompLetters(pvec, compare = "<=", threshold = 0.05)
letters$Letters


#krushal-Wallis test

kruskal.test(Stress_avg ~ Farm, data = daily_health_log_NG_filtered)

# Non-parametric post-hoc with Dunn test + Holm correction

Stress_Farm_results <- dunnTest(Stress_avg ~ Farm, data = daily_health_log_NG_filtered, method = "holm")
Stress_Farm_results
## farm 1 not different from farm 3 or 5

dt_res <- Stress_Farm_results$res %>%
  transmute(
    comp = gsub(" - ", "-", Comparison),  # "1 - 2" -> "1-2"
    p    = P.adj                          # Holm-adjusted p-values
  )

# 2) Turn into a named numeric vector required by multcompView
pvec <- dt_res$p
names(pvec) <- dt_res$comp               # e.g., names like "1-2", "1-3", ...

# 3) Compute CLD (threshold = alpha)
cld_out <- multcompLetters(pvec, threshold = 0.05)

# 4) Tidy into a data frame
cld_tbl <- data.frame(
  Farm    = names(cld_out$Letters),
  Letters = unname(cld_out$Letters),
  row.names = NULL
)

cld_tbl

 #Farm, MET score

daily_health_log_NG_filtered %>%
  group_by(Farm) %>%
  shapiro_test(MET_avg)
##farms 3 and 4 not normally distributed

m <- lm(MET_avg ~ Farm, data=daily_health_log_NG_filtered)
par(mfrow=c(1,2)); plot(m, which=1); plot(m, which=2)  # Residual vs fitted; QQ

kruskal.test(MET_avg ~ Farm, data = daily_health_log_NG_filtered)

# Non-parametric post-hoc with Dunn test + Holm correction

MET_Farm_results <- dunnTest(MET_avg ~ Farm, data = daily_health_log_NG_filtered, method = "holm")
MET_Farm_results

dt_res_MET <- MET_Farm_results$res %>%
  transmute(
    comp = gsub(" - ", "-", Comparison),  # "1 - 2" -> "1-2"
    p    = P.adj                          # Holm-adjusted p-values
  )

pvec <- dt_res_MET$p
names(pvec) <- dt_res$comp  

cld_out <- multcompLetters(pvec, threshold = 0.05)

cld_tbl_MET <- data.frame(
  Farm    = names(cld_out$Letters),
  Letters = unname(cld_out$Letters),
  row.names = NULL
)

cld_tbl_MET

##MVPA Farm

daily_health_log_NG_filtered %>%
  group_by(Farm) %>%
  shapiro_test(MVPA_mins)
##farms 2,3,4,5 not normally distributed

m <- lm(MVPA_mins ~ Farm, data=daily_health_log_NG_filtered)
par(mfrow=c(1,2)); plot(m, which=1); plot(m, which=2)

kruskal.test(MVPA_mins ~ Farm, data = daily_health_log_NG_filtered)

MVPA_Farm_results <- dunnTest(MVPA_mins ~ Farm, data = daily_health_log_NG_filtered, method = "holm")
MVPA_Farm_results

dt_res_MVPA <- MVPA_Farm_results$res %>%
  transmute(
    comp = gsub(" - ", "-", Comparison),  # "1 - 2" -> "1-2"
    p    = P.adj                          # Holm-adjusted p-values
  )

pvec <- dt_res_MVPA$p
names(pvec) <- dt_res$comp  

cld_out <- multcompLetters(pvec, threshold = 0.05)

cld_tbl_MVPA <- data.frame(
  Farm    = names(cld_out$Letters),
  Letters = unname(cld_out$Letters),
  row.names = NULL
)

cld_tbl_MVPA

## Location KW tests

kruskal.test(MVPA_mins ~ Location, data = daily_health_log_NG_filtered)

kruskal.test(Stress_avg ~ Location, data = daily_health_log_NG_filtered)

kruskal.test(MET_avg ~ Location, data = daily_health_log_NG_filtered)

## MF KW tests
kruskal.test(MVPA_mins ~ Milking_frequency, data = daily_health_log_NG_filtered)
MVPA_MF_results <- dunnTest(MVPA_mins ~ Milking_frequency, data = daily_health_log_NG_filtered, method = "holm")
MVPA_MF_results

kruskal.test(Stress_avg ~ Milking_frequency, data = daily_health_log_NG_filtered)
Stress_MF_results <- dunnTest(Stress_avg ~ Milking_frequency, data = daily_health_log_NG_filtered, method = "holm")
Stress_MF_results

kruskal.test(MET_avg ~ Milking_frequency, data = daily_health_log_NG_filtered)
MET_MF_results <- dunnTest(MET_avg ~ Milking_frequency, data = daily_health_log_NG_filtered, method = "holm")
MET_MF_results

# Graphs for presentation  ------------------------------------------------


MVPA_calving_date_by_farm <- ggplot(daily_health_log_NG_filtered, aes(x = day_past_before, y = MVPA_mins, group = Farm, color = Farm)) +
  geom_smooth() +
  labs(x = "Days from planned start of calving", y = "Minutes of moderate and vigourous activity per day") +
  theme_minimal()+
  geom_vline(xintercept = 0, color = "black", linetype = "dashed", size = 1)+
  theme(text = element_text(size = 16))
 
print(MVPA_calving_date_by_farm)

MVPA_calving_date_by_farm_no_SE <- ggplot(daily_health_log_NG_filtered, aes(x = day_past_before, y = MVPA_mins, group = Farm, color = Farm)) +
  geom_smooth(se = FALSE) +
  labs(x = "Days from planned start of calving", y = "Minutes of moderate and vigourous activity per day") +
  theme_minimal() +
  geom_vline(xintercept = 0, color = "black", linetype = "dashed", size = 1) +
  theme(text = element_text(size = 16))

print(MVPA_calving_date_by_farm_no_SE)

##Sterss score

Stress_score_calving_date_by_farm <- ggplot(daily_health_log_NG_filtered, aes(x = day_past_before, y = Stress_avg, group = Farm, color = Farm)) +
  geom_smooth() +
  labs(x = "Days from planned start of calving", y = "Average stress score each day") +
  theme_minimal()+
  geom_vline(xintercept = 0, color = "black", linetype = "dashed", size = 1)+
  theme(text = element_text(size = 16))

print(Stress_score_calving_date_by_farm)

MVPA_calving_date_by_farm_no_SE <- ggplot(daily_health_log_NG_filtered, aes(x = day_past_before, y = MVPA_mins, group = Farm, color = Farm)) +
  geom_smooth(se = FALSE) +
  labs(x = "Days from planned start of calving", y = "Minutes of moderate and vigourous activity per day") +
  theme_minimal() +
  geom_vline(xintercept = 0, color = "black", linetype = "dashed", size = 1) +
  theme(text = element_text(size = 16))

print(MVPA_calving_date_by_farm_no_SE)


# Interactions between variables ------------------------------------------

#MET minutes vs stress score

MET_v_stress_score <- ggplot(daily_health_log_NG_filtered, aes(Stress_avg, MET_Minutes_mins, colour = "Farm")) +
  geom_point()

print(MET_v_stress_score)

#no relationship - those that are expending more energy are not necessarily more stressed

#body battery and stress

bb_v_stress_score <- ggplot(daily_health_log_NG_filtered, aes(Stress_avg, Body_Battery_avg, group= "Farm", colour = "Farm")) +
  geom_point()

print(bb_v_stress_score)
#those with a higher body battery are less stressed

#sleep and stress score average
TST_v_stress_score <- ggplot(daily_health_log_NG_filtered, aes(total_sleep, Stress_avg, group= "Farm", colour = "Farm")) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, color = "blue")

print(TST_v_stress_score)
#those that are more stressed are not necessarily sleeping more or less

# Task analysis -----------------------------------------------------------

Coded_tasks_for_watch_analysis <- read_excel("C:/Users/HallL/OneDrive - DairyNZ Limited/Documents - New Workplace Design/2024_25 1C Productivity/1 Workplace productivity case study farms/Watches/R data/Coded tasks for watch analysis.xlsx")

Anonymised_2025_Data_set_F_250504_Detailed_health_log <- read_excel("C:/Users/HallL/OneDrive - DairyNZ Limited/Documents - New Workplace Design/2024_25 1C Productivity/1 Workplace productivity case study farms/Watches/R data/Anonymised 2025 Data set F 250504 Detailed health log.xlsx")

Detailed_data <- Anonymised_2025_Data_set_F_250504_Detailed_health_log #every 5 minutes

unique(Detailed_data$participant_uid)

Detailed_data <- Detailed_data %>% rename(participant_uid = User_Id)

Detailed_data$Start_Time_Local <- as.POSIXct(gsub("T", " ", Detailed_data$Start_Time_Local), format = "%Y-%m-%d %H:%M:%S", tz = "Pacific/Auckland")
Detailed_data$End_Time_Local <- as.POSIXct(gsub("T", " ", Detailed_data$End_Time_Local), format = "%Y-%m-%d %H:%M:%S", tz = "Pacific/Auckland")

Detailed_data <- Detailed_data %>% mutate(across(c(13,14,15,20,21,22,23, 28,32,33,34,35,36,37, 39, 40, 41), ~ as.numeric(.)))


Detailed_data <- Detailed_data %>%
  mutate(across(
    .cols = c(23, 27, 28, 29, 31, 32, 33, 34),
    .fns = ~ if_else(Stress_Qualifier == "NOT_AVAILABLE" & . == 0, NA, .)
  ))


Detailed_data$S_time <- format(Detailed_data$Start_Time_Local, format = "%H:%M:%S")
Detailed_data$E_time <- format(Detailed_data$End_Time_Local, format = "%H:%M:%S")

Detailed_data$S_time <- as_hms(Detailed_data$S_time)
Detailed_data$E_time <- as_hms(Detailed_data$E_time)


Coded_tasks_for_watch_analysis$Start_time <- format(Coded_tasks_for_watch_analysis$Start_time, format = "%H:%M:%S")
Coded_tasks_for_watch_analysis$End_time <- format(Coded_tasks_for_watch_analysis$End_time, format = "%H:%M:%S")

Coded_tasks_for_watch_analysis$Start_time <- as_hms(Coded_tasks_for_watch_analysis$Start_time)
Coded_tasks_for_watch_analysis$End_time <- as_hms(Coded_tasks_for_watch_analysis$End_time)

Coded_tasks_for_watch_analysis$Date_Start_time <- force_tz(Coded_tasks_for_watch_analysis$Date_Start_time, tzone = "Pacific/Auckland")
Coded_tasks_for_watch_analysis$Date_End_time <- force_tz(Coded_tasks_for_watch_analysis$Date_End_time, tzone = "Pacific/Auckland")


Milking_tasks <- Coded_tasks_for_watch_analysis %>% filter(Task == "Milking")
Animal_tasks <- Coded_tasks_for_watch_analysis %>% filter(Task == "Animals")
Breaks_task <- Coded_tasks_for_watch_analysis %>% filter(Task == "Break")
Farm_equip_tasks <- Coded_tasks_for_watch_analysis %>% filter(Task == "Farm_and_equip")
Feed_task <- Coded_tasks_for_watch_analysis %>% filter(Task == "Feed")
Office_tasks <- Coded_tasks_for_watch_analysis %>% filter(Task == "Office")
People_tasks <- Coded_tasks_for_watch_analysis %>% filter(Task == "People")
Tractor_tasks <- Coded_tasks_for_watch_analysis %>% filter(Task == "Tractor")

class(Detailed_data$Start_Time_Local)
class(Milking_tasks$Date_Start_time)
attr(Milking_tasks$Date_Start_time, "tzone") 
attr(Milking_tasks$Date_End_time, "tzone")
attr(Detailed_data$Start_Time_Local, "tzone")


# Function to filter df1 based on one row of df2
filter_task <- function(row) {
  Detailed_data %>%
    filter(
      participant_uid == row$participant_uid,
      Start_Time_Local >= row$Date_Start_time,
      Start_Time_Local <= row$Date_End_time, 
      End_Time_Local <= row$Date_End_time
    )
}

# Apply filtering for each row in df2 and combine results
filtered_df_Milking <- map_dfr(1:nrow(Milking_tasks), ~filter_task(Milking_tasks[.x, ]))

filtered_df_Animals <- map_dfr(1:nrow(Animal_tasks), ~filter_task(Animal_tasks[.x, ]))

filtered_df_Breaks <- map_dfr(1:nrow(Breaks_task), ~filter_task(Breaks_task[.x, ]))

filtered_df_Farm_equip <- map_dfr(1:nrow(Farm_equip_tasks), ~filter_task(Farm_equip_tasks[.x, ]))

filtered_df_Feed <- map_dfr(1:nrow(Feed_task), ~filter_task(Feed_task[.x, ]))

filtered_df_Office <- map_dfr(1:nrow(Office_tasks), ~filter_task(Office_tasks[.x, ]))

filtered_df_People <- map_dfr(1:nrow(People_tasks), ~filter_task(People_tasks[.x, ]))

filtered_df_Tractor <- map_dfr(1:nrow(Tractor_tasks), ~filter_task(Tractor_tasks[.x, ]))

filtered_df_Milking <- filtered_df_Milking %>% mutate(Task = "Milking")
filtered_df_Animals <- filtered_df_Animals %>% mutate(Task = "Animals")
filtered_df_Breaks <- filtered_df_Breaks %>% mutate(Task = "Break")
filtered_df_Farm_equip <- filtered_df_Farm_equip %>% mutate(Task = "General")
filtered_df_Feed <- filtered_df_Feed %>%  mutate(Task = "Feed")
filtered_df_Office <- filtered_df_Office %>%  mutate(Task = "Office")
filtered_df_People <- filtered_df_People %>%  mutate(Task = "People")
filtered_df_Tractor <- filtered_df_Tractor %>% mutate(Task = "Tractor")

# List of dataframes with task names
data_list <- list(
  milking = filtered_df_Milking,
  feed = filtered_df_Feed,
  animals = filtered_df_Animals,
  breaks = filtered_df_Breaks,
  general = filtered_df_Farm_equip,
  office = filtered_df_Office,
  people = filtered_df_People,
  tractor = filtered_df_Tractor
)

# Function to summarise each dataframe for key variables 
summarise_df <- function(df, task_name) {
  df %>%
    summarise(
      mean_MET_avg = mean(MET_avg, na.rm = TRUE),
      sd_MET_avg = sd(MET_avg, na.rm = TRUE),
      mean_MET_max = mean(MET_max, na.rm = TRUE),
      sd_MET_max = sd(MET_max, na.rm = TRUE),
      mean_stress_score = mean(Stress_avg, na.rm = TRUE),
      sd_stress_score = sd(Stress_avg, na.rm = TRUE),
      sum_MVPA = sum(MVPA_mins, na.rm = TRUE)
    ) %>%
    mutate(task = task_name)
}

# Apply function to each dataframe and combine results
summary_df <- imap_dfr(data_list, summarise_df)

# View result
print(summary_df)

##Sumarised by date and particiapnt for ANOVA

task_df_list <- list(filtered_df_Animals, filtered_df_Breaks, filtered_df_Farm_equip, filtered_df_Feed, filtered_df_Milking, filtered_df_Office, filtered_df_People, filtered_df_Tractor)


task_summarised_list <- map(task_df_list, ~ .x %>%
                         group_by(participant_uid, Calendar_Date_Local, Task) %>%
                         summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE)), .groups = "drop"))

task_combined_df <- bind_rows(task_summarised_list)


task_combined_df$Task <- as.factor(task_combined_df$Task)
task_combined_df$participant_uid <- as.factor(task_combined_df$participant_uid)
task_combined_df$Calendar_Date_Local <- as.factor(task_combined_df$Calendar_Date_Local)


task_combined_df <- task_combined_df %>%
  left_join(Watch_particpants %>% dplyr::select(participant_uid, Farm), by = "participant_uid")

## data summarised by task and farm for MVPA minutes

task_summarised_list_sum <- map(task_df_list, ~ .x %>%
                              group_by(participant_uid, Calendar_Date_Local, Task) %>%
                              summarise(across(where(is.numeric), ~ sum(.x, na.rm = TRUE)), .groups = "drop"))

task_combined_df_sum <- bind_rows(task_summarised_list_sum)


task_combined_df_sum$Task <- as.factor(task_combined_df_sum$Task)
task_combined_df_sum$participant_uid <- as.factor(task_combined_df_sum$participant_uid)
task_combined_df_sum$Calendar_Date_Local <- as.factor(task_combined_df_sum$Calendar_Date_Local)


task_combined_df_sum <- task_combined_df_sum %>%
  left_join(Watch_particpants %>% dplyr::select(participant_uid, Farm), by = "participant_uid")

task_daily_sum_summarised_by_farm <- task_combined_df_sum %>%  group_by(Farm, Task) %>% summarise(MVPA_mins_avg = mean(MVPA_mins))

task_daily_sum_summarised_by_farm$Task <- factor(task_daily_sum_summarised_by_farm$Task, levels = c("People", "Milking", "Feed", "Tractor", "Animals", "Office", "Break", "General"))


ggplot(task_daily_sum_summarised_by_farm, aes(x = Farm, y = MVPA_mins_avg, fill = Task)) +
  geom_col(width = 0.9) +
  labs(
    x = "Farm",
    y = "MVPA minutes",
    fill = "Task"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(hjust = 1)
    
  )



# Task plots --------------------------------------------------------------


summary_df$task <- factor(summary_df$task, levels = summary_df$task[order(-summary_df$mean_MET_avg)])


ggplot(summary_df, aes(x = task, y = mean_stress_score, fill = task)) +
  geom_bar(stat = "identity") +
  geom_errorbar(aes(ymin = mean_stress_score - sd_stress_score, ymax = mean_stress_score + sd_stress_score), width = 0.3) +
  theme_minimal() +
  labs(y = "average stress score") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 

ggplot(summary_df, aes(x = task, y = mean_MET_avg, fill = task)) +
  geom_bar(stat = "identity") +
  geom_errorbar(aes(ymin = mean_MET_avg - sd_MET_avg, ymax = mean_MET_avg + sd_MET_avg ), width = 0.3) +
  theme_minimal() +
  labs(y = "average MET score", x = "task") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  scale_x_discrete(labels = c("farmequip" = "general"))


# Task proportion of day by farm ------------------------------------------


Watch_participants_clean <- Watch_particpants %>%
  distinct(participant_uid, .keep_all = TRUE) %>%  # avoid duplicates on the key
  dplyr::select(participant_uid, Farm)   


dfs_with_farm <- map(
  data_list,
  ~ .x %>%
    left_join(Watch_participants_clean, by = "participant_uid")
)

tasks_with_farm <- bind_rows(dfs_with_farm)

tasks_with_farm$Duration_s <- as.numeric(tasks_with_farm$Duration_s)

tasks_summarised_by_duration_farm <- tasks_with_farm %>% group_by(Farm, Task) %>% 
  summarise(daily_duration = sum(Duration_s))

day_length <- tasks_summarised_by_duration_farm %>% group_by(Farm) %>% 
  summarise(day_length = sum(daily_duration)) %>% mutate(day_length_hours = (day_length/60)/60)

tasks_summarised_by_duration_farm <- tasks_summarised_by_duration_farm %>% left_join(day_length, by = c("Farm")) 

tasks_summarised_by_duration_farm <- tasks_summarised_by_duration_farm %>% mutate(task_percentage__of_day = (daily_duration/day_length)*100)

##stacked bar graph

tasks_summarised_by_duration_farm$Task <- factor(tasks_summarised_by_duration_farm$Task, levels = c("People", "Milking", "Feed", "Tractor", "Animals", "Office", "Break", "General"))

#plot_df2 <- tasks_summarised_by_duration_farm %>%
  #mutate(FarmDate = interaction(Farm, Calendar_Date_Local, drop = TRUE))  # "Farm.Date" labels

ggplot(tasks_summarised_by_duration_farm, aes(x = Farm, y = task_percentage__of_day, fill = Task)) +
  geom_col(width = 0.9) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 100)) +
  labs(
    x = "Farm",
    y = "Percentage of time",
    fill = "Task"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(hjust = 1)
    
  )


# ANOVA models for task and participant ------------------------------------

#calories

anova_model_calories <- aov(Calories_kcal ~ participant_uid + Task + Calendar_Date_Local, data = task_combined_df)
summary(anova_model_calories)
task_emmeans <- emmeans(anova_model_calories, ~ Task)


# Perform pairwise comparisons
task_pairs <- pairs(task_emmeans)

# Extract p-values
task_pvals <- summary(task_pairs)$p.value

# Create a named vector of p-values

task_summary <- summary(task_pairs)
task_pvals <- setNames(task_summary$p.value, task_summary$contrast)

# Generate compact letter display
task_cld_letters <- multcompView::multcompLetters(task_pvals)

# View results
print(task_cld_letters$Letters)


##LOOP anova 

# Define dependent variables (by column index or name)
dependent_vars <- names(task_combined_df)[5:13]  # or c("stress_score", "calories", "heart_rate")

# Loop through each dependent variable

cld_results <- map_dfr(dependent_vars, function(dv) {
  formula <- as.formula(paste(dv, "~ participant_uid + Task + Calendar_Date_Local"))
  
  
  # Fit ANOVA model
  model <- aov(formula, data = task_combined_df)
  
  # Tidy ANOVA results
  #anova_table <- broom::tidy(model)
  
  # Tukey HSD for Task
  tukey <- emmeans(model, ~ Task)
  tukey_pairs <- pairs(tukey)
  tukey_summary <- summary(tukey_pairs)
  
  
  # Extract p-values and contrast labels
  pvals <- setNames(tukey_summary$p.value, tukey_summary$contrast)
  
  # Generate CLD
  cld_letters <- multcompView::multcompLetters(pvals)$Letters
  
  # Convert to data frame
  tibble(
    variable = dv,
    Task = names(cld_letters),
    CLD = cld_letters)
  })

  # Return results
  #list(
    #variable = var,
    #anova = anova_table,
    #tukey = tukey_summary



# View the combined CLD results
print(cld_results)


# Example: print results for first variable
#print(results_list[[1]]$anova)
#print(results_list[[1]]$tukey)


# Hourly plots ------------------------------------------------------------

Hourly_data <- read_excel("C:/Users/HallL/OneDrive - DairyNZ Limited/Documents - New Workplace Design/2024_25 1C Productivity/1 Workplace productivity case study farms/Watches/R data/Anonymised 2025 Data set C 250504 HOURLY health log.xlsx", 
                                                                  sheet = "Hour Health Log")
Hourly_data_NG <- Hourly_data %>% filter(User_Id != "66973a6696e2dc3a34cdc8ed")

Hourly_data_NG <- Hourly_data_NG %>% rename(participant_uid = User_Id)

Hourly_data_NG$Start_Time_Local <- as.POSIXct(gsub("T", " ", Hourly_data_NG$Start_Time_Local), format = "%Y-%m-%d %H:%M:%S", tz = "Pacific/Auckland")
Hourly_data_NG$End_Time_Local <- as.POSIXct(gsub("T", " ", Hourly_data_NG$End_Time_Local), format = "%Y-%m-%d %H:%M:%S", tz = "Pacific/Auckland")

Hourly_data_NG <- Hourly_data_NG %>% mutate(across(c(13,14,15,20,21,22,28,32,33,34,35,36,37, 39, 40, 41), ~ as.numeric(.)))

Hourly_data_NG$S_time <- format(Hourly_data_NG$Start_Time_Local, format = "%H:%M:%S")
Hourly_data_NG$E_time <- format(Hourly_data_NG$End_Time_Local, format = "%H:%M:%S")

Hourly_data_NG$S_time <- as_hms(Hourly_data_NG$S_time)
Hourly_data_NG$E_time <- as_hms(Hourly_data_NG$E_time)

#Coded_tasks_for_watch_analysis$Date_Start_time <- force_tz(Coded_tasks_for_watch_analysis$Date_Start_time, tzone = "Pacific/Auckland")
#Coded_tasks_for_watch_analysis$Date_End_time <- force_tz(Coded_tasks_for_watch_analysis$Date_End_time, tzone = "Pacific/Auckland")

class(Hourly_data_NG$S_time)
fiveam_to_fivepm <- Hourly_data_NG %>% dplyr::filter(!is.na(S_time)) %>% 
  filter(S_time >= hms::as_hms("05:00:00") & S_time <= hms::as_hms("16:00:00"))

fiveam_to_fivepm <- fiveam_to_fivepm %>% 
left_join(Watch_particpants %>% dplyr::select(participant_uid, Farm, Planned_start_of_calving), by = "participant_uid")

fiveam_to_fivepm_filtered <- fiveam_to_fivepm %>%  filter(`Wearing_Time_%` > 95)


required_hours <- 5:16

# 1) Identify participant-days with *complete* hourly coverage
complete_days <- fiveam_to_fivepm_filtered %>%
  mutate(hour = lubridate::hour(S_time)) %>%
  group_by(participant_uid, Calendar_Date_Local) %>%
  summarise(
    has_all_hours = all(required_hours %in% unique(hour)),
    .groups = "drop"
  ) %>%
  filter(has_all_hours) %>%
  select(participant_uid, Calendar_Date_Local)

# 2) Keep only complete participant-days and summarise means
#    (columns 23, 24, 25, and 27)
mean_target_idx  <- c(19,20,21,27,28,29)
target_cols <- names(fiveam_to_fivepm_filtered)[mean_target_idx]

mean_summary_by_participant_day <- fiveam_to_fivepm_filtered %>%
  filter(is.na(Awake_Duration_s)) %>% 
  inner_join(complete_days, by = c("participant_uid", "Calendar_Date_Local")) %>%
  group_by(participant_uid, Calendar_Date_Local) %>%
  summarise(
    across(all_of(target_cols), ~ mean(.x, na.rm = TRUE), .names = "mean_{.col}"),
    .groups = "drop"
  )

mean_summary_by_participant_day <- mean_summary_by_participant_day %>% left_join(Watch_particpants %>% dplyr::select(participant_uid, Farm, Planned_start_of_calving), by = "participant_uid")

mean_summary_by_participant_day <- mean_summary_by_participant_day %>% 
  mutate(day_past_before = as.numeric(difftime(Calendar_Date_Local, Planned_start_of_calving, units = "days")))

mean_summary_by_farm_day <- mean_summary_by_participant_day %>% group_by(Calendar_Date_Local, Farm) %>% summarise_all(mean)

mean_summary_by_farm_day$Farm <- as.factor(mean_summary_by_farm_day$Farm)

##Plot average stress score
ggplot(mean_summary_by_farm_day, aes(x = day_past_before, y = mean_Stress_avg, group = Farm, color = Farm)) +
  geom_smooth() +
  labs(x = "Days from planned start of calving", y = "Mean per person daily stress score") +
  theme_minimal()+
  geom_vline(xintercept = 0, color = "black", linetype = "dashed", size = 1)+
  theme(text = element_text(size = 16))

##sum average collumns

fiveam_to_fivepm_filtered <- fiveam_to_fivepm_filtered %>% mutate(across(c(23,24,25,26,27), ~ as.numeric(.)))

summed_target_idx  <- c(23,24,25,26,27)
target_cols <- names(fiveam_to_fivepm_filtered)[summed_target_idx]

summed_summary_by_participant_day <- fiveam_to_fivepm_filtered %>%
  filter(is.na(Awake_Duration_s)) %>% 
  inner_join(complete_days, by = c("participant_uid", "Calendar_Date_Local")) %>%
  group_by(participant_uid, Calendar_Date_Local) %>%
  summarise(
    across(all_of(target_cols), ~ sum(.x, na.rm = TRUE), .names = "daily_sum_{.col}"),
    .groups = "drop"
  )

summed_summary_by_participant_day <- summed_summary_by_participant_day %>% left_join(Watch_particpants %>% dplyr::select(participant_uid, Farm, Planned_start_of_calving), by = "participant_uid")

summed_summary_by_participant_day <- summed_summary_by_participant_day %>% 
  mutate(day_past_before = as.numeric(difftime(Calendar_Date_Local, Planned_start_of_calving, units = "days")))

summed_summary_by_farm_day <- summed_summary_by_participant_day %>% group_by(Calendar_Date_Local, Farm) %>% summarise_all(mean)

summed_summary_by_farm_day$Farm <- as.factor(summed_summary_by_farm_day$Farm)

##Plot average MVPA minutes per person per farm 
ggplot(summed_summary_by_farm_day, aes(x = day_past_before, y = daily_sum_MVPA_mins, group = Farm, color = Farm)) +
  geom_smooth() +
  labs(x = "Days from planned start of calving", y = "Mean per person daily MVPA minutes") +
  theme_minimal()+
  geom_vline(xintercept = 0, color = "black", linetype = "dashed", size = 1)+
  theme(text = element_text(size = 16))








  