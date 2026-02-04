install.packages("tidyverse")
library(tidyverse)
# setting working director to the location of dataset 
setwd("D:/R_and_Rstudio/Datasets")
install.packages("readxl") # library to open excel file
library(readxl)
DB <- read_excel("DB RO PAX FINE SETTEMBRE 25.xlsx")
str(DB) # structure of dataset
ncol(DB) # number of observations (rows)
nrow(DB) # number of features (columns)
library(dplyr)
glimpse(DB)
summary(DB)

# (1) Data pre-processing & quality assurance
# (A) COLUMNS SELECTION
DB_pre <- DB %>% # Useless columns (105 col)
  select(-c(`1st ENGINEER NAME`, (`REMARKS WEATHER CONDITION DURING STOP IN PORT`:LONGITUDE), 
            (`START UNLOADING OPERATION (LT)`:`COMMERCIAL OPERATION MODE`), 
            (`SHIFTING FROM QUAY`:`LOCK NAME 3 ARR`), (`MANOEUVRING HRS`:`DRIFTING VLSFO DG`), 
            (`ANCHORAGE/DRIFTING HRS DURING MANOEUVRING`:`REMARKS FUEL CONSUMPTION ANCHORAGE/DRIFTING`)
            ))

# Dealing with empty columns
empty_cols <- colnames(DB_pre)[colSums(is.na(DB_pre)) == nrow(DB_pre)] 
print(empty_cols) # Empty columns (18 col)
DB_pre <- DB_pre %>% 
  select(-c(`check data`, OTHER,`BUNKER SURVEY REPORT`,`FRESH WATER RECEIVED DEP`,
             `START TIME OF BATTERY DISCHARGE`, `TOTAL DISCHARGE ENERGY BATTERY AT START`,
             `END TIME OF BATTERY DISCHARGE`, `TOTAL DISCHARGE ENERGY BATTERY AT END`, 
             `REMARKS BATTERY STATUS`, `No. TUGS SHIFTING DEP`, `TUG SERVICE START TIME RIVER AT DEPARTURE`,
             `No. TUGS USED RIVER DEP`, `TUG SERVICE END TIME RIVER AT DEPARTURE`, `No. TUGS USED RIVER ARR`, 
             `DISPOSAL REMARKS`, `MT/DAY ME`, `MT/DAY dg`, `MT/DAY...318`
            ))

# Dealing with missing values (NA)
library(naniar)
library(gt)
library(gtExtras)
# Missing Data Tables
missing_summary <- DB_pre %>%
  miss_var_summary() %>% 
  gt() %>% 
  gt_theme_guardian() %>% 
  tab_header(title = "Data Completeness Report")
print(missing_summary)

# Pie Chart illustrating the complete vs missing(more than 90% or less than 90%)  
library(dplyr)
library(ggplot2)
library(tidyr)
col_missing_summary <- DB_pre %>%
  summarise(across(everything(), ~ mean(is.na(.)))) %>%
  pivot_longer(cols = everything(),
               names_to = "variable",
               values_to = "missing_pct") %>%
  mutate(missing_pct = missing_pct * 100)

summary_counts <- col_missing_summary %>%
  mutate(Category = case_when(
    missing_pct == 0 ~ "Complete Columns",
    missing_pct > 90 ~ "Missing > 90%",
    missing_pct < 90 ~ "Missing < 90%"
  )) %>%
  count(Category)
total_cols <- ncol(DB_pre)

ggplot(summary_counts, aes(x = "", y = n, fill = Category)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = paste0(Category, "\n", n)),
            position = position_stack(vjust = 0.5),
            size = 4) +
  labs(title = paste0("Column Missingness Distribution (Total Columns = ", total_cols, ")"),
       fill = "Legend") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

# Delete columns with missing data more than 90% (84 col)[Rows, Columns]
DB_pre <- DB_pre[ ,colMeans(is.na(DB_pre))<= 0.90]

# (B) Cross-feature validation & consistency audit
install.packages("janitor")
library(janitor)
DB_pre %>% # compression between navigation time & operation time 
  filter(DB_pre$`ORE NAV` != DB_pre$`TOTAL OPS TIME`) # High-consistency pairs
DB_pre %>% # compression between distance & navigation distance
  filter(DB_pre$DISTANCE != DB_pre$`DISTANCE NAV`) # High-consistency pairs
DB_pre %>% # compression between AVG SPEED...315 & AVG SPEED...40 
  filter(DB_pre$`AVG SPEED...315` != DB_pre$`AVG SPEED...40`)
# data discrepancies with 4543/18,420 means (24.66%)
DB_pre %>% # compression between SOMMA CONSUMI & FC NAV 
  filter(DB_pre$`SOMMA CONSUMI` != DB_pre$`FC NAV`)
# data discrepancies with 13,536/18,420 means (73.485%)

# Ensuring Data Integrity - Competition of total fuel consumption and speed 
DB_pre <- DB_pre %>% 
  mutate(
    cal_total_FC = round(
      (`FC HFO COME SOMMA`+`FC HVO COME SOMMA`+`FC MGO COME SOMMA`+`FC VLSFO COME SOMMA`),2),
    cal_speed = `DISTANCE NAV`/`ORE NAV`)

# Competition of Mean Squared Error (MSE) of speed 
mse_315 <- DB_pre %>% 
  filter(!is.na(`AVG SPEED...315`), !is.na(cal_speed)) %>% 
  summarise(mse_315 = mean((`AVG SPEED...315` - cal_speed)^2))
print(mse_315) # mse_315 = 0.00000958

mse_40 <- DB_pre %>%
  filter(!is.na(`AVG SPEED...40`), !is.na(cal_speed)) %>% 
  summarise(mse_40 = mean((`AVG SPEED...40` - cal_speed)^2))
print(mse_40) # mse_315 = 0.579

# Observe the difference within the columns having less MSE (AVG SPEED...315 and Cal_speed)
colnames(DB_pre)
DB_pre %>% 
  filter(DB_pre$`AVG SPEED...315` != DB_pre$`cal_speed`) %>%
  select(ReportType, VoyageId, SWELL, `ORE NAV`, `DISTANCE NAV`, `SHIP NAME`, cal_total_FC, `AVG SPEED...315`, cal_speed) %>% 
  View()

DB_pre %>% # compression between cal_total_FC & SOMMA CONSUMI
  filter(DB_pre$cal_total_FC != DB_pre$`SOMMA CONSUMI`)
# data discrepancies with 15,411/18,420 means (83.66%)

# Competition of Mean Squared Error (MSE) of fuel consumption
mse_somma <- DB_pre %>%
  filter(!is.na(`cal_total_FC`), !is.na(`SOMMA CONSUMI`)) %>% 
  summarise(
    mse_somma = mean((`cal_total_FC` - `SOMMA CONSUMI`)^2))
print(mse_somma) # mse_somma =  0.0000000699

mse_FC_NAV <- DB_pre %>%
  filter(!is.na(`cal_total_FC`), !is.na(`FC NAV`)) %>% 
  summarise(
    mse_FC_NAV = mean((`cal_total_FC` - `FC NAV`)^2))
print(mse_FC_NAV) # mse_FC_NAV =  11.4

# Observe the difference with less MSE (SOMMA CONSUMI)
DB_pre %>% 
  filter(cal_total_FC != `SOMMA CONSUMI`) %>% # They vary with 4885 out of 18420 observation. which are 26.52 % so we go ahead with cal_total_FC
  select(ReportType, VoyageId, SWELL, `ORE NAV`, `DISTANCE NAV`, `SHIP NAME`, cal_total_FC, `SOMMA CONSUMI`, `AVG SPEED...315`, cal_speed) %>%
  View()

# (C) Row-level Filtering (logical Validation)
# Sequence Validation (Departure, Navigation, Arrival and Final Berthing)
order_vec <- c(1, 2, 3, 4, NA)

clean_sequence <- function(order_vec){
  valid <- logical(length(order_vec))
  expected <- 1
  
  for(i in seq_along(order_vec)){
    o <- order_vec[i]
    if(is.na(0)){
      valid[i] <- FALSE
      expected <- 1
    }else if (o == expected){
      valid[i] <- TRUE
      expected <- expected + 1
      if(expected > 4) expected <- 1
    }else if (o == 1){
      valid[i] <- TRUE
      expected <- 2
    }else{
      valid[i] <- FALSE
      expected <- 1
    }
  }
  return(valid)
}

DB_pre <- DB_pre %>% 
  mutate(order = dplyr::recode(
    ReportType,
    "DEP_SWE_DEP" = 1L,
    "BOSP_FWE_DEP" = 2L,
    "EOSP_SWE_ARR" = 3L,
    "ARRIVAL_FWE_ARR" = 4L,
    .default = NA_integer_
  ))

# Weather Safety Envelope [rows, .columns]
DB_pre <- DB_pre[DB_pre$SWELL <= 4 & DB_pre$`WIND - TRUE FORCE`<= 4, ] # False Navigation 558 (558 row)
# The "Zero-value" Audit
DB_pre <- DB_pre[
  DB_pre$`DISTANCE NAV` > 0 &
  DB_pre$`ORE NAV`>0 &
  DB_pre$`SOMMA CONSUMI`>0, ]
# Simultaneous Na across the three core performance metrics=(14838 rows) mean 83.07%
DB_pre <-  DB_pre[!(is.na(DB_pre$`DISTANCE NAV`) &
                      is.na(DB_pre$`ORE NAV`) & 
                      is.na(DB_pre$`SOMMA CONSUMI`)), ]

# (2) Data visualization
install.packages("ggplot2")
# (A) Distance of navigation against fuel consumption
library(ggplot2)
mean_distance <- mean(DB_pre$`DISTANCE NAV`, na.rm = TRUE)
mean_fuel <- mean(DB_pre$cal_total_FC, na.rm = TRUE)

ggplot(DB_pre, aes(x = `DISTANCE NAV`, y = cal_total_FC)) +
  geom_point(color = "darkblue", alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "red", linewidth = 1) +
  geom_point(aes(x = mean_distance, y = mean_fuel),
             color = "green", size = 4) +
  geom_vline(xintercept = mean_distance,
             linetype = "dashed",
             color = "gray40") +
  geom_hline(yintercept = mean_fuel,
             linetype = "dashed",
             color = "gray40") +
  theme_bw(base_size = 13) +
  labs(x = "DISTANCE NAV (miles)",
       y = "Fuel Consumption (tons)",
       title = "Navigation Distance against Fuel Consumption")

# (B) Time of navigation against fuel consumption
library(ggplot2)
mean_time <- mean(DB_pre$`ORE NAV`, na.rm = TRUE)
mean_fuel <- mean(DB_pre$cal_total_FC, na.rm = TRUE)

ggplot(DB_pre, aes(x = `ORE NAV`, y = cal_total_FC)) +
  geom_point(color = "darkblue", alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "red", linewidth = 1) +
  geom_point(aes(x = mean_time, y = mean_fuel),
             color = "green", size = 4) +
  geom_vline(xintercept = mean_time,
             linetype = "dashed",
             color = "gray40") +
  geom_hline(yintercept = mean_fuel,
             linetype = "dashed",
             color = "gray40") +
  theme_bw(base_size = 13) +
  labs(x = "ORA NAV (hours)",
       y = "Fuel Consumption (tons)",
       title = "Navigation Time against Fuel Consumption")

# (C) Average Speed against fuel consumption
library(ggplot2)
mean_speed <- mean(DB_pre$cal_speed, na.rm = TRUE)
mean_fuel <- mean(DB_pre$cal_total_FC, na.rm = TRUE)

ggplot(DB_pre, aes(x = cal_speed, y = cal_total_FC)) +
  geom_point(color = "darkblue", alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "red", linewidth = 1) +
  geom_point(aes(x = mean_speed,
                 y = mean_fuel),
             color = "green",
             size = 4) +
  geom_vline(xintercept = mean_speed,
             linetype = "dashed",
             color = "gray40") +
  geom_hline(yintercept = mean_fuel,
             linetype = "dashed",
             color = "gray40") +
  theme_bw(base_size = 13) +
  labs(x = "cal_speed (Miles/hour)",
       y = "Fuel Consumption (tons)",
       title = "Navigation Speed against Fuel Consumption")

# (3) Define Key Performance Indicator (KPI)
install.packages("janitor")
library(tidyverse)
library(janitor)
library(dplyr)
library(gt)
DB_pre <- DB_pre %>% 
  mutate(
    fuel_per_day = ifelse(`ORE NAV` > 0, cal_total_FC / (`ORE NAV` / 24), NA)
    )
# This part needs correction (the plot is wrong)
library(ggplot2)
ggplot(DB_pre, aes(x = cal_total_FC, y = fuel_per_day)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "red", linewidth = 1) +
  geom_vline(
    xintercept = mean(DB_pre$cal_total_FC, na.rm = TRUE),
    linetype = "dashed",
    color = "gray40") +
  geom_hline(
    yintercept = mean(DB_pre$fuel_per_day, na.rm = TRUE),
    linetype = "dashed",
    color = "gray40") +
  theme_bw(base_size = 13) +
  labs(
    x = "Total Fuel Consumption",
    y = "Fuel Consumption Per Day",
    title = "This needs correction Fuel Consumption against Daily Fuel Rate")

# Tabular presentation of means (speed, distance, time and fuel consumption)
meanSpeed_315 <- mean(DB_pre$`AVG SPEED...315`, na.rm = TRUE)
mean_cal_speed <- mean(DB_pre$cal_speed, na.rm = TRUE)
mean_dis <- mean(DB_pre$`DISTANCE NAV`, na.rm = TRUE)
mean_ora <- mean(DB_pre$`ORE NAV`, na.rm = TRUE)   # (same variable as above)
mean_fc <- mean(DB_pre$cal_total_FC, na.rm = TRUE)
mean_table <- data.frame(
  Features = c(
    "Average Speed 315",
    "Calculated Speed",
    "Navigation Distance",
    "Navigation Hours",
    "Fuel Consumption"),
  Mean_Value = c(
    meanSpeed_315,
    mean_cal_speed,
    mean_dis,
    mean_ora,
    mean_fc))
mean_table_gt <- mean_table %>%
  gt() %>%
  tab_header(title = "Mean Values of Selected Variables") %>%
  fmt_number(
    columns = Mean_Value,
    decimals = 2)
print(mean_table_gt)

# (4) Data Standardization
# (A) unscaled (unstandardized data)
library(dplyr)
library(janitor)
library(tidyr)
library(ggplot2)
DB_long <- pivot_longer(DB_pre,
                        cols = c(cal_total_FC, cal_speed, `ORE NAV`, `DISTANCE NAV`),
                        names_to = "variable",
                        values_to = "value")

ggplot(DB_long, aes(x = variable, y = value, fill = variable)) +
  geom_boxplot(color = "darkred", alpha = 0.7, outlier.alpha = 0.4, 
               width = 0.6) +
  geom_jitter(color = "darkgray", width = 0.15, alpha = 0.25, size = 1) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        legend.position = "none",
        plot.title = element_text(face = "bold")) +
  labs(title = "Boxplot of Unstandarsed Data of Fuel Consumptions",
       x = " ", y = " ")

# scaled or standardized data
DB_numeric <- DB_pre %>% select(where(is.numeric)) # Removing not numeric values

DB_scaled <- scale(DB_numeric) %>% as.data.frame() # standardization 

DB_long <- pivot_longer(DB_scaled,
                        cols = c(cal_total_FC, cal_speed, `ORE NAV`, `DISTANCE NAV`),
                        names_to = "variable",
                        values_to = "value")

ggplot(DB_long, aes(x = variable, y = value, fill = variable)) +
  geom_boxplot(color = "darkred", alpha = 0.7, outlier.alpha = 0.4,
               width = 0.6) +
  geom_jitter(color = "darkgray", width = 0.15, alpha = 0.25, size = 1) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        legend.position = "none",
        plot.title = element_text(face = "bold")) +
  labs(title = "Boxplot of Standarsed Data of Fuel Consumptions",
       x = " ", y = " ")

# (5) Correlation Between Features (Scatter plot Matrix)
library(dplyr)
library(GGally)
library(ggplot2)
scatter_data <- DB_pre %>%
  select(cal_total_FC, cal_speed, `ORE NAV`, `DISTANCE NAV`,
         `AVG SPEED...315`) %>%
  drop_na()

ggpairs(scatter_data,
        upper = list(continuous = wrap("cor", method = "pearson", size = 4, 
                                       stars = FALSE)),
        lower = list(continuous = wrap("smooth", color = "darkgreen",
                                       alpha = 0.5, size = 0.6)),
        diag = list(continuous = wrap("densityDiag", fill = "lightgreen",
                            alpha = 0.4)))+
  theme_bw(base_size = 14)

# (6) Principal Components Analysis (PCA)
library(dplyr)
library(janitor)
DB_4vars <- DB_pre %>%
  select(
    cal_total_FC,
    cal_speed, 
    `ORE NAV`,
    `DISTANCE NAV`,
    `AVG SPEED...315`)

# Replace Infinite values by NA
DB_4vars <- DB_4vars %>%
  mutate(across(everything(), ~ replace(., is.infinite(.), NA)))
# Impute missing values with means
DB_4vars <- DB_4vars %>%
  mutate(across(everything(),
                ~ ifelse(is.na(.), mean(., na.rm = TRUE), .)))
# Remove Zero variance columns
DB_4vars <- DB_4vars %>%
  select(where(~ sd(.x) > 0))
DB_Bip <- scale(DB_4vars)
pca_result <- prcomp(DB_Bip, center = FALSE, scale. = FALSE) #PC calculation
sdev <- pca_result$sdev
variance_explained <- sdev^2 / sum(sdev^2)
cumulative_variance <- cumsum(variance_explained)
pca_summary <- data.frame(
  PC = paste0("PC", seq_along(sdev)),
  SD = round(sdev, 3),
  Variance_Explained = round(variance_explained * 100, 2),
  Cumulative_Variance = round(cumulative_variance * 100, 2))
print(pca_summary)

# (6) Bi-Plot 
# (A) score-plot
library(ggplot2)
scores <- as.data.frame(pca_result$x[, 1:2])
colnames(scores) <- c("PC1", "PC2")

ggplot(scores, aes(x = PC1, y = PC2)) +
  geom_point(color = "darkblue", size = 1.5, alpha = 0.8) +
  stat_ellipse(color = "red", level = 0.95, linewidth = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.8) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.8) +
  coord_equal() +
  labs(title = "PCA Score Plot (Ship Performance Distribution)",
       x = paste0("Dim1 (", round(pca_summary$Variance_Explained[1], 1), "%)"),
       y = paste0("Dim2 (", round(pca_summary$Variance_Explained[2], 1), "%)")) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# (B) loading plot
library(ggplot2)
library(grid)
library(ggrepel)
loadings <- as.data.frame(pca_result$rotation[, 1:2])
loadings$var <- rownames(loadings)
eig_vals <- pca_result$sdev[1:2]
loadings$PC1 <- loadings$PC1 * eig_vals[1]
loadings$PC2 <- loadings$PC2 * eig_vals[2]
scale_factor <- 1.5
loadings[,1:2] <- loadings[,1:2] * scale_factor
ggplot(loadings) +
  geom_segment(aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.3, "cm")), linewidth = 0.8,
               color = "red") +
  geom_text_repel(aes(PC1, PC2, label = var), size = 4, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", alpha = 0.4) +
  geom_vline(xintercept = 0,linetype = "dashed", alpha = 0.4) +
  coord_equal() +
  labs(title = "PCA Loading Plot (Core Ship Performance Parameters)",
    x = paste0("PC1 (", round(pca_summary$Variance_Explained[1], 2), "%)"),
    y = paste0("PC2 (", round(pca_summary$Variance_Explained[2], 2), "%)")) +
  theme_minimal(base_size = 14)

# (7) Model Development with 75% training and 25% testing 
library(dplyr)
library(janitor)
library(caret)
DB_model <- DB_pre %>%
  select(`MASTER NAME`, cal_total_FC, cal_speed,`DISTANCE NAV`) %>%
  drop_na()  # remove missing values
# logarithm transformation
DB_model <- DB_model %>%
  mutate(log_fc = log(cal_total_FC))  # log fuel consumption
# (A) Data splitting
set.seed(123)
train_index <- createDataPartition(DB_model$log_fc, p = 0.75, list = FALSE)

train_data <- DB_model[train_index, ]
test_data  <- DB_model[-train_index, ]

# (B) Multivariate linear Regression Model
# 'log(FC) ~ Speed + Distance + Master Name (categorical)'
model <- lm(log_fc ~ cal_speed + `DISTANCE NAV` + `MASTER NAME`, data = train_data)
summary(model)
test_data$pred_log_fc <- predict(model, newdata = test_data)
test_data$pred_fc <- exp(test_data$pred_log_fc)  # convert back to original scale
# (C) Ranking of Masters by predicted fuel consumption
ranking <- test_data %>%
  group_by(`MASTER NAME`) %>%
  summarise(mean_pred_fc = mean(pred_fc)) %>%
  arrange(mean_pred_fc)  # lowest predicted fuel = most efficient
ranking
# Bar chart Representing master's ranking
library(ggplot2)
library(dplyr)
master_avg <- test_data %>%
  group_by(`MASTER NAME`) %>%
  summarise(mean_pred_fc = mean(pred_fc)) %>%
  arrange(mean_pred_fc)  # lowest fuel first
ggplot(master_avg, aes(x = reorder(`MASTER NAME`, mean_pred_fc), y = mean_pred_fc)) +
  geom_col(fill = "skyblue", color = "black", alpha = 0.8) +
  geom_text(aes(label = round(mean_pred_fc, 1)), 
            hjust = -0.1, size = 3.5) +  # label fuel value on the bar
  coord_flip() +  # horizontal bars
  labs(
    title = "Average Predicted Fuel Consumption per Master",
    x = "Master Name",
    y = "Average Predicted Fuel (tons)") +
  theme_minimal(base_size = 14) +
  theme(axis.text.y = element_text(face = "bold"))  # make names bold

# (8) Model Evaluation
library(dplyr)
library(ggplot2)
library(caret)
test_data$pred_log_fc <- predict(model, newdata = test_data)
test_data$pred_fc <- exp(test_data$pred_log_fc)   # back-transform

# (A) RMSE (Root Mean Squared Error)
rmse <- sqrt(mean((test_data$cal_total_FC - test_data$pred_fc)^2))
# (B) MAE (Mean Absolute Error)
mae <- mean(abs(test_data$cal_total_FC - test_data$pred_fc))
# (C) R-squared
r2 <- cor(test_data$cal_total_FC, test_data$pred_fc)^2
# Print results
cat("MODEL PERFORMANCE (TEST SET)\n")
cat("----------------------------\n")
cat("RMSE:", round(rmse, 2), "\n")
cat("MAE :", round(mae, 2), "\n")
cat("R²  :", round(r2, 3), "\n")
evaluation_table <- data.frame(
  Metric = c("RMSE", "MAE", "R-squared"),
  Value = round(c(rmse, mae, r2), 3))
evaluation_table

# Observation vs. Predicted Consumption 
ggplot(test_data, aes(x = cal_total_FC, y = pred_fc)) +
  geom_point(color = "darkblue", alpha = 0.6, size = 2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  labs(
    title = "Observed vs Predicted Fuel Consumption",
    x = "Observed Fuel Consumption",
    y = "Predicted Fuel Consumption") +
  theme_minimal(base_size = 14)

# Prediction values against residual errors
test_data$residuals <- test_data$cal_total_FC - test_data$pred_fc

ggplot(test_data, aes(x = pred_fc, y = residuals)) +
  geom_point(color = "red", alpha = 0.6, size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Residuals vs Predicted Fuel Consumption",
       x = "Predicted Fuel Consumption",
       y = "Residual Errors") +
  theme_minimal(base_size = 14)

# Density plot of errors
ggplot(test_data, aes(x = residuals)) +
  geom_density(color = "red", linewidth = 1.2) +
  labs(title = "Distribution of Errors", x = "Residual Error", y = " ") +
  theme_minimal(base_size = 14)