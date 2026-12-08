# Group Project Part B: predicting late or cancelled NS trains

data_folder      <- "data/"   # run from the repository folder that contains data/
if (!dir.exists(data_folder)) {
  stop("Set the working directory to the repository folder (the one that contains data/)")
}
processed_folder <- paste0(data_folder, "processed/")
dir.create(processed_folder, showWarnings = FALSE)

months <- c(paste0("2025-", sprintf("%02d", 1:12)),
            paste0("2026-", sprintf("%02d", 1:10)))

rail_types <- c("Intercity", "Sprinter", "Intercity direct", "Sneltrein", "Stoptrein")

ns_blue   <- "#003082"
ns_yellow <- "#FFC917"


# Install only the packages that are missing, then load them
packages <- c("plyr", "ggplot2", "scales", "stargazer", "rpart", "ranger", "pROC")
missing_packages <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) install.packages(missing_packages)
library(plyr)
library(ggplot2)


### 1. Load the data ###

# Reduce each month from one row per stop to one row per train (cached in processed/ as .csv.gz;
# the raw monthly files are only needed if processed/ is empty, see README)
needed_columns <- c("Service:RDT-ID", "Service:Date", "Service:Type", "Service:Company",
                    "Service:Completely cancelled", "Stop:Station code",
                    "Stop:Station name", "Stop:Arrival time", "Stop:Arrival delay",
                    "Stop:Arrival cancelled", "Stop:Departure time")
needed_columns_r <- make.names(needed_columns)

for (m in months) {
  processed_file <- paste0(processed_folder, "services-", m, ".csv.gz")
  
  if (!file.exists(processed_file)) {
    stops <- read.csv(paste0(data_folder, "services-", m, ".csv"),
                      colClasses = "character", encoding = "UTF-8")
    stops <- stops[, needed_columns_r]
    colnames(stops) <- c("service_id", "service_date", "service_type", "company",
                         "completely_cancelled", "station_code", "station_name",
                         "arrival_time", "arrival_delay", "arrival_cancelled",
                         "departure_time")
    stops <- subset(stops, service_type %in% rail_types)
    
    service_info <- stops[!duplicated(stops$service_id),
                          c("service_id", "service_date", "service_type",
                            "company", "completely_cancelled")]
    
    origins <- stops[is.na(stops$arrival_time) | stops$arrival_time == "",
                     c("service_id", "station_name", "departure_time")]
    origins <- origins[!duplicated(origins$service_id), ]
    colnames(origins) <- c("service_id", "origin", "planned_departure")
    
    destinations <- stops[is.na(stops$departure_time) | stops$departure_time == "",
                          c("service_id", "station_name", "arrival_time",
                            "arrival_delay", "arrival_cancelled")]
    destinations <- destinations[!duplicated(destinations$service_id, fromLast = TRUE), ]
    colnames(destinations) <- c("service_id", "destination", "planned_arrival",
                                "final_arrival_delay", "final_arrival_cancelled")
    
    stop_counts <- as.data.frame(table(stops$service_id), stringsAsFactors = FALSE)
    colnames(stop_counts) <- c("service_id", "n_stops")
    
    services_month <- merge(service_info, stop_counts, by = "service_id")
    services_month <- merge(services_month, origins, by = "service_id")
    services_month <- merge(services_month, destinations, by = "service_id")
    
    write.csv(services_month, gzfile(processed_file), row.names = FALSE)
    rm(stops)
  }
}

service_list <- list()
for (m in months) {
  service_list[[m]] <- read.csv(paste0(processed_folder, "services-", m, ".csv.gz"),
                                colClasses = c(service_id = "character",
                                               planned_departure = "character",
                                               planned_arrival = "character"))
}
services <- do.call(rbind, service_list)
rm(service_list)

str(services)
colSums(is.na(services))



### 2. Cleaning and target variable ###

services$service_date <- as.Date(services$service_date)
services$year  <- as.numeric(format(services$service_date, "%Y"))
services$month <- as.numeric(format(services$service_date, "%m"))

services$departure_ts <- as.POSIXct(substr(services$planned_departure, 1, 19),
                                    format = "%Y-%m-%dT%H:%M:%S", tz = "Europe/Amsterdam")
services$arrival_ts   <- as.POSIXct(substr(services$planned_arrival, 1, 19),
                                    format = "%Y-%m-%dT%H:%M:%S", tz = "Europe/Amsterdam")
services$planned_duration_min <- as.numeric(difftime(services$arrival_ts,
                                                     services$departure_ts,
                                                     units = "mins"))

n_before <- nrow(services)
services <- subset(services, !is.na(planned_duration_min) &
                     planned_duration_min > 0 & planned_duration_min < 600 &
                     origin != destination)
n_before - nrow(services)

# Target: 5+ min late at the final stop, or cancelled
services$cancelled <- ifelse(toupper(services$completely_cancelled) %in% "TRUE" |
                               toupper(services$final_arrival_cancelled) %in% "TRUE", 1, 0)
services$late <- ifelse(services$cancelled == 0 &
                          !is.na(services$final_arrival_delay) &
                          services$final_arrival_delay >= 5, 1, 0)
services$delayed_or_cancelled <- ifelse(services$late == 1 | services$cancelled == 1, 1, 0)

ddply(services, .(year), summarise,
      services              = length(service_id),
      pct_late              = round(mean(late) * 100, 2),
      pct_cancelled         = round(mean(cancelled) * 100, 2),
      pct_late_or_cancelled = round(mean(delayed_or_cancelled) * 100, 2))



### 3. Timetable features (known before departure) ###

services$departure_hour <- as.numeric(format(services$departure_ts, "%H"))

services$weekday <- factor(format(services$service_date, "%u"),
                           levels = as.character(1:7),
                           labels = c("Monday", "Tuesday", "Wednesday", "Thursday",
                                      "Friday", "Saturday", "Sunday"))

services$rush_hour <- ifelse(services$departure_hour %in% c(7, 8, 16, 17, 18) &
                               !services$weekday %in% c("Saturday", "Sunday"), 1, 0)

public_holidays <- as.Date(c("2025-01-01", "2025-04-18", "2025-04-20", "2025-04-21",
                             "2025-04-26", "2025-05-05", "2025-05-29", "2025-06-08",
                             "2025-06-09", "2025-12-25", "2025-12-26",
                             "2026-01-01", "2026-04-03", "2026-04-05", "2026-04-06",
                             "2026-04-27", "2026-05-05", "2026-05-14", "2026-05-24",
                             "2026-05-25"))
services$public_holiday <- ifelse(services$service_date %in% public_holidays, 1, 0)

services$route <- paste(services$origin, "->", services$destination)
services$service_type <- factor(services$service_type, levels = rail_types)
services$one <- 1

services$hour_block <- cut(services$departure_hour, breaks = c(-1, 6, 9, 12, 15, 19, 23),
                           labels = c("00-06", "07-09", "10-12", "13-15", "16-19", "20-23"))



### 4. Descriptive analysis (2025, only what the report uses) ###

services_2025 <- subset(services, year == 2025)

ddply(services_2025, .(month), summarise,
      pct_late      = round(mean(late) * 100, 2),
      pct_cancelled = round(mean(cancelled) * 100, 2))

june_days <- ddply(subset(services_2025, month == 6), .(service_date), summarise,
                   pct_cancelled = round(mean(cancelled) * 100, 2))
head(june_days[order(-june_days$pct_cancelled), ], 5)

disruptions <- read.csv(paste0(data_folder, "disruptions-2025.csv"))
june_causes <- ddply(subset(disruptions, substr(start_time, 1, 7) == "2025-06"),
                     .(cause_group), summarise,
                     disruptions = length(rdt_id),
                     total_hours = round(sum(duration_minutes, na.rm = TRUE) / 60, 1))
june_causes[order(-june_causes$total_hours), ]

late_trains <- subset(services_2025, late == 1)
median(late_trains$final_arrival_delay)
round(mean(late_trains$final_arrival_delay >= 15) * 100, 2)

ddply(services_2025, .(service_type), summarise,
      services              = length(service_id),
      pct_late_or_cancelled = round(mean(delayed_or_cancelled) * 100, 2))

# Figure 2
weekday_hour <- ddply(subset(services_2025, departure_hour >= 5),
                      .(weekday, departure_hour), summarise,
                      late_or_cancelled = mean(delayed_or_cancelled))

figure_2 <- ggplot(weekday_hour, aes(x = departure_hour, y = weekday, fill = late_or_cancelled)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = ns_blue, labels = scales::percent) +
  labs(x = "Departure hour",
       y = "",
       fill = "Late or\ncancelled")
figure_2
ggsave(paste0(data_folder, "Figure_2_weekday_hour.png"), figure_2, width = 5, height = 4.33, dpi = 240)

# Figure 1
route_year <- aggregate(cbind(one, delayed_or_cancelled) ~ route + year,
                        data = services, FUN = sum)
route_year$share <- route_year$delayed_or_cancelled / route_year$one

route_2025 <- subset(route_year, year == 2025 & one >= 1000)[, c("route", "share")]
route_2026 <- subset(route_year, year == 2026 & one >= 500)[, c("route", "share")]
colnames(route_2025)[2] <- "share_2025"
colnames(route_2026)[2] <- "share_2026"
route_compare <- merge(route_2025, route_2026, by = "route")

nrow(route_compare)
round(cor(route_compare$share_2025, route_compare$share_2026), 4)

figure_1 <- ggplot(route_compare, aes(x = share_2025, y = share_2026)) +
  geom_abline(colour = ns_yellow, linewidth = 1) +
  geom_point(colour = ns_blue) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "2025",
       y = "2026")
figure_1
ggsave(paste0(data_folder, "Figure_1_routes_2025_vs_2026.png"), figure_1, width = 5, height = 4.33, dpi = 240)

route_2025_all <- subset(route_year, year == 2025 & one >= 1000)
route_2025_all$pct_late_or_cancelled <- round(route_2025_all$share * 100, 1)
head(route_2025_all[order(-route_2025_all$share), c("route", "one", "pct_late_or_cancelled")], 20)

round(mean(!subset(services, year == 2026)$route %in% unique(services_2025$route)) * 100, 2)



### 5. History and weather features ###

# 10% random sample for modelling
set.seed(2025)
model_data <- services[sample(nrow(services), round(0.10 * nrow(services))), ]

overall_rate <- mean(subset(services, service_date < as.Date("2025-10-01"))$delayed_or_cancelled)
overall_rate

# Disruption days (over 25% of trains cancelled) are left out of the route history
daily_cancelled <- aggregate(cancelled ~ service_date, data = services, FUN = mean)
disruption_days <- daily_cancelled$service_date[daily_cancelled$cancelled > 0.25]
disruption_days

# Route history: share late or cancelled in the previous 7 / 28 days (today excluded),
# smoothed as (bad + 20 x overall rate) / (trains + 20)

previous_days_sum <- function(x, days) {
  cumulative <- c(0, cumsum(x))
  position   <- seq_along(x)
  cumulative[position] - cumulative[pmax(position - days, 1)]
}

all_days <- seq(min(services$service_date), max(services$service_date), by = "day")

history_rates <- function(key, model_key, windows, prefix, skip_days = NULL) {
  keys     <- sort(unique(key))
  use      <- !services$service_date %in% skip_days
  day_row  <- as.numeric(services$service_date[use] - min(all_days)) + 1
  key_col  <- match(key[use], keys)
  trains   <- matrix(0, nrow = length(all_days), ncol = length(keys))
  bad      <- trains
  counts   <- aggregate(cbind(one = 1, bad = services$delayed_or_cancelled[use]) ~ day_row + key_col,
                        FUN = sum)
  trains[cbind(counts$day_row, counts$key_col)] <- counts$one
  bad[cbind(counts$day_row, counts$key_col)]    <- counts$bad
  
  model_cell <- cbind(as.numeric(model_data$service_date - min(all_days)) + 1,
                      match(model_key, keys))
  result <- data.frame(row.names = seq_len(nrow(model_data)))
  for (w in windows) {
    trains_prev <- apply(trains, 2, previous_days_sum, days = w)
    bad_prev    <- apply(bad, 2, previous_days_sum, days = w)
    result[[paste0(prefix, "_prev_", w, "d")]] <-
      (bad_prev[model_cell] + 20 * overall_rate) / (trains_prev[model_cell] + 20)
  }
  result
}

model_data <- cbind(model_data,
                    history_rates(services$route, model_data$route, c(7, 28), "route_rate"))

model_data <- cbind(model_data,
                    history_rates(services$route, model_data$route, c(7, 28), "route_rate_nd",
                                  skip_days = disruption_days))

model_data <- cbind(model_data,
                    history_rates(paste(services$route, services$hour_block),
                                  paste(model_data$route, model_data$hour_block),
                                  28, "slot_rate"))

network_day <- aggregate(delayed_or_cancelled ~ service_date, data = services, FUN = mean)
network_day$service_date <- network_day$service_date + 1
colnames(network_day)[2] <- "network_rate_prev_day"

model_data <- merge(model_data, network_day, by = "service_date", all.x = TRUE)
model_data$network_rate_prev_day[is.na(model_data$network_rate_prev_day)] <- overall_rate

model_data$disruption_day_prev <- ifelse((model_data$service_date - 1) %in% disruption_days, 1, 0)

# Weather: actual values stand in for the forecast (KNMI units: 0.1 mm, 0.1 m/s, 0.1 C)
knmi_lines  <- readLines(paste0(data_folder, "etmgeg_260.txt.gz"))
header_line <- grep("^# STN,YYYYMMDD", knmi_lines)
weather <- read.csv(text = knmi_lines[(header_line + 1):length(knmi_lines)],
                    header = FALSE, strip.white = TRUE)
colnames(weather) <- trimws(strsplit(sub("^# ", "", knmi_lines[header_line]), ",")[[1]])

weather$service_date     <- as.Date(as.character(weather$YYYYMMDD), format = "%Y%m%d")
weather$precipitation_mm <- pmax(weather$RH, 0) / 10
weather$max_wind_ms      <- weather$FHX / 10
weather$min_temp_c       <- weather$TN / 10
weather$max_temp_c       <- weather$TX / 10
# KNMI daily data has no snow variable: 1+ mm precipitation with frost is used instead
weather$frost <- ifelse(weather$min_temp_c < 0, 1, 0)
weather$snow  <- ifelse(weather$precipitation_mm >= 1 & weather$min_temp_c <= 0, 1, 0)
weather$storm <- ifelse(weather$FXX / 10 >= 20, 1, 0)
weather$heat  <- ifelse(weather$max_temp_c >= 28, 1, 0)
weather <- subset(weather, service_date >= as.Date("2025-01-01"),
                  select = c(service_date, precipitation_mm, max_wind_ms,
                             min_temp_c, max_temp_c, frost, snow, storm, heat))

colSums(weather[, c("frost", "snow", "storm", "heat")])

model_data <- merge(model_data, weather, by = "service_date", all.x = TRUE)



### 6. Final dataset and split by time ###

feature_columns <- c("service_type", "n_stops", "planned_duration_min",
                     "departure_hour", "hour_block", "weekday", "rush_hour",
                     "public_holiday",
                     "precipitation_mm", "max_wind_ms", "min_temp_c", "max_temp_c",
                     "frost", "snow", "storm", "heat",
                     "route_rate_nd_prev_7d", "route_rate_nd_prev_28d",
                     "slot_rate_prev_28d", "network_rate_prev_day",
                     "disruption_day_prev")

n_before <- nrow(model_data)
model_data <- model_data[complete.cases(model_data[, feature_columns]), ]
n_before - nrow(model_data)

train_data <- subset(model_data, service_date < as.Date("2025-10-01"))
valid_data <- subset(model_data, service_date >= as.Date("2025-10-01") & year == 2025)
full_2025  <- subset(model_data, year == 2025)
test_data  <- subset(model_data, year == 2026)

# Exact modelling data, shared via the link in the report
write.csv(model_data, gzfile(paste0(processed_folder, "model_data_10pct_sample.csv.gz")), row.names = FALSE)

data.frame(part = c("Train (Jan-Sep 2025)", "Validation (Oct-Dec 2025)",
                    "Test (Jan-Oct 2026)"),
           services = c(nrow(train_data), nrow(valid_data), nrow(test_data)),
           pct_late_or_cancelled = round(c(mean(train_data$delayed_or_cancelled),
                                           mean(valid_data$delayed_or_cancelled),
                                           mean(test_data$delayed_or_cancelled)) * 100, 2))

model_formula <- as.formula(paste("delayed_or_cancelled ~",
                                  paste(feature_columns, collapse = " + ")))
model_formula

first_version_formula <- delayed_or_cancelled ~ service_type + n_stops +
  planned_duration_min + departure_hour + weekday + rush_hour + public_holiday +
  precipitation_mm + max_wind_ms + min_temp_c + max_temp_c +
  route_rate_prev_7d + route_rate_prev_28d + network_rate_prev_day



### 7. Models (trained on January-September 2025, tuned on October-December 2025) ###

library(pROC)
auc_of <- function(actual, probability) {
  round(as.numeric(auc(roc(actual, probability, quiet = TRUE))), 4)
}

# Baseline: the route's share late or cancelled in the previous 28 days
valid_data$prob_baseline <- valid_data$route_rate_prev_28d

library(stargazer)
logistic_first <- glm(first_version_formula, data = train_data, family = binomial)
logistic_model <- glm(model_formula, data = train_data, family = binomial)
summary(logistic_model)
stargazer(logistic_model, type = "text")
valid_data$prob_logistic <- predict(logistic_model, newdata = valid_data, type = "response")

c(first_version_features = auc_of(valid_data$delayed_or_cancelled,
                                  predict(logistic_first, valid_data, type = "response")),
  new_features           = auc_of(valid_data$delayed_or_cancelled, valid_data$prob_logistic))

# Probability tree (anova): a classification tree stops at ~10 leaves with 10% positives
library(rpart)
tree_grid <- expand.grid(cp = c(0.0001, 0.0002, 0.0005), minbucket = c(100, 300, 1000))
tree_grid$leaves <- NA
tree_grid$auc    <- NA
for (i in 1:nrow(tree_grid)) {
  fit <- rpart(model_formula, data = train_data, method = "anova",
               control = rpart.control(cp = tree_grid$cp[i], minbucket = tree_grid$minbucket[i],
                                       maxdepth = 30, xval = 0))
  tree_grid$leaves[i] <- sum(fit$frame$var == "<leaf>")
  tree_grid$auc[i]    <- auc_of(valid_data$delayed_or_cancelled, predict(fit, valid_data))
}
tree_grid
best_tree <- tree_grid[which.max(tree_grid$auc), ]
best_tree

tree_model <- rpart(model_formula, data = train_data, method = "anova",
                    control = rpart.control(cp = best_tree$cp, minbucket = best_tree$minbucket,
                                            maxdepth = 30, xval = 0))
valid_data$prob_tree <- predict(tree_model, newdata = valid_data)

library(ranger)
forest_train <- train_data
forest_train$delayed_or_cancelled <- factor(forest_train$delayed_or_cancelled)

forest_grid <- expand.grid(mtry = c(2, 3, 5), min.node.size = c(200, 1000, 3000))
forest_grid$auc <- NA
for (i in 1:nrow(forest_grid)) {
  fit <- ranger(model_formula, data = forest_train, probability = TRUE, num.trees = 300,
                mtry = forest_grid$mtry[i], min.node.size = forest_grid$min.node.size[i],
                seed = 2025)
  forest_grid$auc[i] <- auc_of(valid_data$delayed_or_cancelled,
                               predict(fit, valid_data)$predictions[, "1"])
}
forest_grid
best_forest <- forest_grid[which.max(forest_grid$auc), ]
best_forest

forest_model <- ranger(model_formula, data = forest_train, probability = TRUE, num.trees = 300,
                       mtry = best_forest$mtry, min.node.size = best_forest$min.node.size,
                       seed = 2025)
valid_data$prob_forest <- predict(forest_model, valid_data)$predictions[, "1"]



### 8. Model choice and threshold (validation, October-December 2025) ###

model_names   <- c("Baseline (route, last 28 days)", "Logistic regression",
                   "Decision tree", "Random forest")
model_columns <- c("prob_baseline", "prob_logistic", "prob_tree", "prob_forest")

validation_auc <- data.frame(model = model_names, auc = NA)
for (j in 1:length(model_columns)) {
  validation_auc$auc[j] <- auc_of(valid_data$delayed_or_cancelled, valid_data[[model_columns[j]]])
}
validation_auc

preferred <- which.max(validation_auc$auc[2:4]) + 1
model_names[preferred]

# Payoff per train: +10 for a correct warning, -3 for a false alarm
benefit_true_positive <- 10
cost_false_positive   <- -3

payoff_matrix <- data.frame(actual     = c("Late or cancelled", "On time"),
                            warning    = c(benefit_true_positive, cost_false_positive),
                            no_warning = c(0, 0))
payoff_matrix

payoff_per_train <- function(probability, actual, threshold, benefit, cost) {
  warned <- probability >= threshold
  (sum(warned & actual == 1) * benefit + sum(warned & actual == 0) * cost) / length(actual)
}

thresholds <- seq(0.05, 0.50, by = 0.01)
valid_probability <- valid_data[[model_columns[preferred]]]
payoff_table <- data.frame(threshold = thresholds,
                           average_net_payoff = round(sapply(thresholds, function(t)
                             payoff_per_train(valid_probability, valid_data$delayed_or_cancelled,
                                              t, benefit_true_positive, cost_false_positive)), 4))
payoff_table

best_threshold <- payoff_table$threshold[which.max(payoff_table$average_net_payoff)]
best_threshold



### 9. Final test (January-October 2026) ###

test_data$prob_baseline <- test_data$route_rate_prev_28d

logistic_final <- glm(model_formula, data = full_2025, family = binomial)
test_data$prob_logistic <- predict(logistic_final, newdata = test_data, type = "response")
summary(logistic_final)
round(exp(coef(logistic_final)), 4)

tree_final <- rpart(model_formula, data = full_2025, method = "anova",
                    control = rpart.control(cp = best_tree$cp, minbucket = best_tree$minbucket,
                                            maxdepth = 30, xval = 0))
test_data$prob_tree <- predict(tree_final, newdata = test_data)

forest_full <- full_2025
forest_full$delayed_or_cancelled <- factor(forest_full$delayed_or_cancelled)
forest_final <- ranger(model_formula, data = forest_full, probability = TRUE, num.trees = 300,
                       mtry = best_forest$mtry, min.node.size = best_forest$min.node.size,
                       importance = "impurity", seed = 2025)
test_data$prob_forest <- predict(forest_final, test_data)$predictions[, "1"]

roc_list <- list()
for (j in 1:length(model_columns)) {
  roc_list[[model_names[j]]] <- roc(test_data$delayed_or_cancelled,
                                    test_data[[model_columns[j]]], quiet = TRUE)
}
test_auc <- data.frame(model = model_names,
                       auc   = round(sapply(roc_list, function(r) as.numeric(auc(r))), 4))
test_auc

# DeLong tests and 95% confidence intervals
roc.test(roc(valid_data$delayed_or_cancelled, valid_data$prob_logistic, quiet = TRUE),
         roc(valid_data$delayed_or_cancelled, valid_data$prob_forest, quiet = TRUE))
roc.test(roc_list[["Logistic regression"]], roc_list[["Random forest"]])
roc.test(roc_list[["Logistic regression"]], roc_list[["Baseline (route, last 28 days)"]])
roc.test(roc_list[["Decision tree"]], roc_list[["Baseline (route, last 28 days)"]])
sapply(roc_list, function(r) round(as.numeric(ci.auc(r)), 4))

# Figure 3
roc_labelled <- roc_list
names(roc_labelled) <- paste0(model_names, ifelse(1:4 == preferred, " (preferred)", ""),
                              ", AUC ", sprintf("%.3f", sapply(roc_list, function(r) as.numeric(auc(r)))))
figure_3 <- ggroc(roc_labelled, legacy.axes = TRUE, linewidth = 0.8) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = "grey50") +
  scale_colour_manual(values = c("grey60", ns_blue, ns_yellow, "black")) +
  labs(title = "ROC curves on the 2026 test period (January-October)",
       x = "1 - specificity (false alarm rate)",
       y = "Sensitivity (share of problem trains caught)", colour = "") +
  theme_bw(base_size = 13) +
  theme(legend.position = c(0.68, 0.2), legend.background = element_rect(fill = "white"))
figure_3
ggsave(paste0(data_folder, "Figure_3_ROC_2026.png"), figure_3, width = 8, height = 5.5, dpi = 200)

test_data$predicted <- ifelse(test_data[[model_columns[preferred]]] >= best_threshold, 1, 0)
confusion_matrix <- table(Actual = test_data$delayed_or_cancelled,
                          Predicted = test_data$predicted)
confusion_matrix

TP <- confusion_matrix["1", "1"]
TN <- confusion_matrix["0", "0"]
FP <- confusion_matrix["0", "1"]
FN <- confusion_matrix["1", "0"]
N  <- TP + TN + FP + FN

round(c(share_warned     = (TP + FP) / N,
        accuracy         = (TP + TN) / N,
        precision        = TP / (TP + FP),
        sensitivity      = TP / (TP + FN),
        specificity      = TN / (TN + FP),
        lift             = (TP / (TP + FP)) / mean(test_data$delayed_or_cancelled),
        payoff_per_train = (TP * benefit_true_positive + FP * cost_false_positive) / N,
        always_on_time_accuracy = mean(test_data$delayed_or_cancelled == 0)), 4)

# Every model warns for the same number of trains
share_warned <- mean(test_data$predicted)
n_warned     <- round(share_warned * nrow(test_data))
comparison <- data.frame(model = model_names, precision = NA, sensitivity = NA,
                         payoff_per_train = NA)

set.seed(2025)
for (j in 1:length(model_columns)) {
  warned <- rank(-test_data[[model_columns[j]]], ties.method = "random") <= n_warned
  TP_j <- sum(warned & test_data$delayed_or_cancelled == 1)
  FP_j <- sum(warned & test_data$delayed_or_cancelled == 0)
  comparison$precision[j]        <- round(TP_j / (TP_j + FP_j) * 100, 2)
  comparison$sensitivity[j]      <- round(TP_j / sum(test_data$delayed_or_cancelled) * 100, 2)
  comparison$payoff_per_train[j] <- round((TP_j * benefit_true_positive +
                                             FP_j * cost_false_positive) / nrow(test_data), 4)
}
comparison

test_data$test_month     <- format(test_data$service_date, "%Y-%m")
test_data$prob_preferred <- test_data[[model_columns[preferred]]]
ddply(test_data, .(test_month), summarise,
      auc = round(as.numeric(auc(roc(delayed_or_cancelled, prob_preferred, quiet = TRUE))), 4))

# Payoff sensitivity
payoff_scenarios <- data.frame(benefit = c(10, 5, 20, 10),
                               cost    = c(-3, -5, -2, -6))
payoff_scenarios$break_even_risk <- round(-payoff_scenarios$cost /
                                            (payoff_scenarios$benefit - payoff_scenarios$cost), 3)
for (s in 1:nrow(payoff_scenarios)) {
  b <- payoff_scenarios$benefit[s]
  k <- payoff_scenarios$cost[s]
  valid_payoffs <- sapply(thresholds, function(t)
    payoff_per_train(valid_probability, valid_data$delayed_or_cancelled, t, b, k))
  t_best <- thresholds[which.max(valid_payoffs)]
  payoff_scenarios$threshold[s]    <- t_best
  payoff_scenarios$share_warned[s] <- round(mean(test_data$prob_preferred >= t_best) * 100, 2)
  payoff_scenarios$payoff_model[s] <- round(payoff_per_train(test_data$prob_preferred,
                                              test_data$delayed_or_cancelled, t_best, b, k), 4)
  n_s <- sum(test_data$prob_preferred >= t_best)
  warned_b <- rank(-test_data$prob_baseline, ties.method = "random") <= n_s
  payoff_scenarios$payoff_baseline[s] <- round((sum(warned_b & test_data$delayed_or_cancelled == 1) * b +
                                                  sum(warned_b & test_data$delayed_or_cancelled == 0) * k) /
                                                 nrow(test_data), 4)
}
payoff_scenarios

# Calibration
test_data$risk_group <- cut(rank(test_data$prob_preferred, ties.method = "first"),
                            breaks = 10, labels = 1:10)
calibration <- ddply(test_data, .(risk_group), summarise,
                     trains             = length(service_id),
                     mean_predicted_pct = round(mean(prob_preferred) * 100, 1),
                     actual_pct         = round(mean(delayed_or_cancelled) * 100, 1))
calibration

ggplot(calibration, aes(x = mean_predicted_pct, y = actual_pct)) +
  geom_abline(colour = ns_yellow, linewidth = 1) +
  geom_point(colour = ns_blue, size = 2) +
  geom_line(colour = ns_blue) +
  labs(title = "Predicted vs actual share late or cancelled, 2026 (10 risk groups)",
       x = "Predicted (%)", y = "Actual (%)")



### 10. Error analysis of the preferred model (2026) ###

problem_trains <- subset(test_data, delayed_or_cancelled == 1)
missed         <- subset(problem_trains, predicted == 0)
false_alarms   <- subset(test_data, delayed_or_cancelled == 0 & predicted == 1)

ddply(problem_trains, .(cancelled), summarise,
      trains       = length(service_id),
      share_caught = round(mean(predicted) * 100, 2))

round(mean(missed$route_rate_prev_7d < 0.10) * 100, 2)

median(false_alarms$route_rate_prev_7d)
median(subset(problem_trains, predicted == 1)$route_rate_prev_7d)

ddply(test_data, .(service_type), summarise,
      trains      = length(service_id),
      warned      = round(mean(predicted) * 100, 2),
      precision   = round(sum(predicted == 1 & delayed_or_cancelled == 1) /
                            max(sum(predicted == 1), 1) * 100, 2),
      sensitivity = round(sum(predicted == 1 & delayed_or_cancelled == 1) /
                            sum(delayed_or_cancelled == 1) * 100, 2))

missed_days <- ddply(missed, .(service_date), summarise, missed_trains = length(service_id))
head(missed_days[order(-missed_days$missed_trains), ], 5)

forest_importance <- sort(importance(forest_final), decreasing = TRUE)
round(forest_importance / sum(forest_importance) * 100, 1)

# Post-hoc check (not used to choose the model)
after_disruption_2025 <- subset(full_2025, disruption_day_prev == 1)
after_disruption_2026 <- subset(test_data, disruption_day_prev == 1)
round(c(pct_bad_after_disruption_2025 = mean(after_disruption_2025$delayed_or_cancelled),
        pct_bad_after_disruption_2026 = mean(after_disruption_2026$delayed_or_cancelled)) * 100, 1)

normal_day <- !(test_data$service_date %in% c(disruption_days, disruption_days + 1))
data.frame(model = model_names,
           auc_all_days    = sapply(model_columns, function(m)
             auc_of(test_data$delayed_or_cancelled, test_data[[m]])),
           auc_normal_days = sapply(model_columns, function(m)
             auc_of(test_data$delayed_or_cancelled[normal_day], test_data[[m]][normal_day])),
           row.names = NULL)

logistic_check <- glm(update(model_formula, . ~ . - disruption_day_prev),
                      data = full_2025, family = binomial)
auc_of(test_data$delayed_or_cancelled,
       predict(logistic_check, newdata = test_data, type = "response"))
