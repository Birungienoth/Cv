# STATISTICAL LEARNING II PROJECT: PREDICTING STROKE
# Master of Statistics
#Year 2 Semester I, Makerere University

# Group members
# Birungi Enoth      2025/HD06/21991U
# Stephen Mawejje    2025/HD06/22015U

# Setup

# Packages to supoort our analysis
install.packages("ggplot2")
install.packages("patchwork")
install.packages("scales")
install.packages("jsonlite")
install.packages("glmnet")
install.packages("e1071")
install.packages("gbm")
install.packages("pROC")

# Load packages
library(ggplot2)     
library(patchwork)   
library(scales)      
library(jsonlite)    
library(glmnet)      
library(e1071)       
library(gbm)         
library(pROC)        

# Set working directory (change this to where you unzipped the project)
setwd("D:/Year 2 SEM1/STATISTICAL LEARNING II/stroke-risk")

# Folders for the outputs
dir.create("figures", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)
dir.create("models", showWarnings = FALSE)

# Colours 
BLUE   <- "#257de0"
ORANGE <- "#f47230"
AQUA   <- "#00b894"
YELLOW <- "#f2a600"
GREY   <- "#9c9c9c"
INK    <- "#191919"
INK2   <- "#666666"

MODEL_COLS <- c("Elastic net logistic"   = BLUE,
                "Support vector machine" = ORANGE,
                "Deep neural network"    = AQUA,
                "Gradient boosting"      = YELLOW)
MODELS <- names(MODEL_COLS)

# A clean, simple chart style
theme_set(theme_minimal(base_size = 10) +
            theme(panel.grid.minor = element_blank(),
                  panel.grid.major = element_line(colour = "#eeeeee"),
                  axis.text  = element_text(colour = INK2),
                  axis.title = element_text(colour = INK2),
                  plot.title = element_text(colour = INK, size = 10.5)))



# Importing and cleaning the data

# "N/A" in the bmi column means the value is missing
stroke_data <- read.csv(
  "data/stroke.csv",
  na.strings = c("N/A", "NA", ""),
  stringsAsFactors = FALSE
)

# exploring the dataset
dim(stroke_data)
head(stroke_data)
summary(stroke_data)

# A list to keep the numbers we quote in the report
eda <- list()
eda$raw_rows        <- nrow(stroke_data)
eda$raw_cols        <- ncol(stroke_data)
eda$raw_missing_bmi <- sum(is.na(stroke_data$bmi))
eda$raw_stroke      <- sum(stroke_data$stroke)
eda$gender_other    <- sum(stroke_data$gender == "Other")

# Removing the id column 
stroke_data$id <- NULL

# Removing the patient whose gender is "Other"
stroke_data <- stroke_data[stroke_data$gender != "Other", ]
rownames(stroke_data) <- NULL

nrow(stroke_data)
eda$clean_rows <- nrow(stroke_data)


# Splitting the dataset into training and pretesting 
# we considered a ration of 80 to 20 respectively. 
# The test set is put aside NOW and only used again in PART 12.
# We take 20% from the stroke group and 20% from the non stroke
# group separately (stratified), so both sets keep the same stroke rate.

set.seed(2026)

no_stroke_rows <- which(stroke_data$stroke == 0)
stroke_rows    <- which(stroke_data$stroke == 1)

test_no_stroke <- sample(no_stroke_rows, round(0.2 * length(no_stroke_rows)))
test_stroke    <- sample(stroke_rows, round(0.2 * length(stroke_rows)))
test_rows      <- c(test_no_stroke, test_stroke)

test_data  <- stroke_data[sort(test_rows), ]
train_data <- stroke_data[-test_rows, ]

# Checking the sizes and the stroke rates
nrow(train_data)
nrow(test_data)
mean(train_data$stroke)
mean(test_data$stroke)

# Saving both sets
write.csv(train_data, "data/train.csv", row.names = FALSE)
write.csv(test_data, "data/test.csv", row.names = FALSE)

eda$n_train   <- nrow(train_data)
eda$n_test    <- nrow(test_data)
eda$pos_train <- sum(train_data$stroke)
eda$pos_test  <- sum(test_data$stroke)

#Interpretation - THE SPLIT
# The training set has 4,087 patients of whom 199 had a stroke and test set has 1,022 patients with 50 having a stroke. Both sets have a stroke rate of about 4.9% indicating the same balance.


# Exploiring the training data

numeric_vars     <- c("age", "avg_glucose_level", "bmi")
categorical_vars <- c("gender", "ever_married", "work_type", "Residence_type", "smoking_status")

# Table of variables 

variable_table <- data.frame(variable = names(stroke_data), type = "", values = "", missing = 0)

for (i in 1:nrow(variable_table)) {
  v <- variable_table$variable[i]
  if (v %in% numeric_vars) {
    variable_table$type[i]   <- "continuous"
    variable_table$values[i] <- sprintf("%.1f to %.1f",
                                        min(stroke_data[[v]], na.rm = TRUE),
                                        max(stroke_data[[v]], na.rm = TRUE))
  } else if (v %in% c("hypertension", "heart_disease", "stroke")) {
    variable_table$type[i]   <- "binary (0/1)"
    variable_table$values[i] <- "0, 1"
  } else {
    variable_table$type[i]   <- "nominal"
    variable_table$values[i] <- paste(sort(unique(stroke_data[[v]])), collapse = ", ")
  }
  variable_table$missing[i] <- sum(is.na(stroke_data[[v]]))
}

variable_table
write.csv(variable_table, "results/variable_table.csv", row.names = FALSE)

# Numeric variables having those of stroke and no stroke 

eda$numeric <- list()

for (v in numeric_vars) {
  x         <- train_data[[v]][!is.na(train_data[[v]])]
  no_group  <- train_data[[v]][train_data$stroke == 0]
  yes_group <- train_data[[v]][train_data$stroke == 1]

  eda$numeric[[v]] <- list(
    mean       = mean(x),
    sd         = sd(x),
    median_no  = median(no_group, na.rm = TRUE),
    median_yes = median(yes_group, na.rm = TRUE),
    skew       = mean((x - mean(x))^3) / sd(x)^3,
    wilcox_p   = wilcox.test(no_group, yes_group)$p.value
  )
}

eda$numeric

# Outliers analysis

eda$outliers <- list()

for (v in numeric_vars) {
  x   <- train_data[[v]][!is.na(train_data[[v]])]
  q1  <- quantile(x, 0.25)
  q3  <- quantile(x, 0.75)
  iqr <- q3 - q1

  eda$outliers[[v]] <- list(
    n_iqr  = sum(x < q1 - 1.5 * iqr | x > q3 + 1.5 * iqr),
    p995   = unname(quantile(x, 0.995)),
    max    = max(x),
    n_gt60 = sum(x > 60)
  )
}

eda$outliers

# analyzing the high glucose values by considering the corresponding stroke rate
glucose_q1   <- quantile(train_data$avg_glucose_level, 0.25)
glucose_q3   <- quantile(train_data$avg_glucose_level, 0.75)
glucose_cut  <- glucose_q3 + 1.5 * (glucose_q3 - glucose_q1)
high_glucose <- train_data$avg_glucose_level > glucose_cut

eda$glucose_iqr_cut          <- unname(glucose_cut)
eda$glucose_high_stroke_rate <- mean(train_data$stroke[high_glucose])
eda$glucose_low_stroke_rate  <- mean(train_data$stroke[!high_glucose])

eda$glucose_high_stroke_rate    # about 13%: real patients, not mistakes
eda$glucose_low_stroke_rate

# Age has no outliers. Glucose has 503 values above the box plot fence that is about 169 mg/dL but their stroke rate is 13.3% against 3.7% for the rest. 
# These are most likely diabetic patients not errors so we keep them and take the log of glucose.
# BMI has 87 outliers including 11 values above 60. These are almost certainly typing errors, so we cap BMI at the 0.5% and 99.5% points.

# Missing values

colSums(is.na(train_data))

bmi_missing <- is.na(train_data$bmi)

eda$bmi_missing_train <- sum(bmi_missing)
eda$rate_bmi_missing  <- mean(train_data$stroke[bmi_missing])
eda$rate_bmi_observed <- mean(train_data$stroke[!bmi_missing])
eda$bmi_missing_chisq_p <- chisq.test(table(bmi_missing, train_data$stroke))$p.value

eda$rate_bmi_missing     
eda$rate_bmi_observed   

#Interpretation - MISSING VALUES
# BMI is missing for 161 training patients (3.9%).
# Patients with missing BMI had a stroke rate of 18.0% against 4.3% for the rest. Chi-square value of p < 0.001). So the missing values are not random they are missingness themselves. We imputed with the the median BMI 
# column "bmi_missing" (1 = missing) so the model can use this signal.
# Smoking status "Unknown" covers 30% of patients of which 40% of them children


# Smoking status "Unknown" is a hidden kind of missing value
smoking_unknown <- train_data$smoking_status == "Unknown"
eda$smoking_unknown_share    <- mean(smoking_unknown)
eda$smoking_unknown_children <- mean(train_data$work_type[smoking_unknown] == "children")

# Stroke rate in each group of each categorical variable ----

group_vars <- c("hypertension", "heart_disease", categorical_vars)
eda$cat    <- list()

for (v in group_vars) {
  counts <- table(train_data[[v]])
  rates  <- tapply(train_data$stroke, train_data[[v]], mean)

  eda$cat[[v]] <- list(
    table   = data.frame(level = names(counts), n = as.vector(counts), rate = as.vector(rates)),
    chisq_p = chisq.test(table(train_data[[v]], train_data$stroke))$p.value
  )
}

eda$cat$hypertension
eda$cat$heart_disease

#Interpretation - CATEGORICAL VARIABLES
# Hypertension: stroke rate 12.8% with it against 4.0% without (about 3 times).
# Heart disease: 16.1% against 4.2% (about 4 times). Both p < 0.001.
# Sex (p = 0.50) and residence (p = 0.14) show no link with stroke.
# Ever married: 6.5% against 1.8%, but see 4.7 below: this is explained by age.

# Relationships between variables using Spearman correlation

coded <- data.frame(
  age           = train_data$age,
  glucose       = train_data$avg_glucose_level,
  bmi           = train_data$bmi,
  hypertension  = train_data$hypertension,
  heart_disease = train_data$heart_disease,
  ever_married  = as.numeric(train_data$ever_married == "Yes"),
  child         = as.numeric(train_data$work_type == "children"),
  ever_smoked   = as.numeric(train_data$smoking_status %in% c("smokes", "formerly smoked")),
  male          = as.numeric(train_data$gender == "Male"),
  urban         = as.numeric(train_data$Residence_type == "Urban"),
  STROKE        = train_data$stroke
)

correlations <- cor(coded, method = "spearman", use = "pairwise.complete.obs")
round(correlations, 2)
write.csv(round(correlations, 3), "results/eda_spearman.csv")

#Interpretation - CORRELATIONS
# Age is strongly linked with ever married (0.67) and with being a child (-0.59),
# and moderately with BMI (0.39) and hypertension (0.28).
# So several variables partly carry the same information as age.
# Age has the strongest link with stroke (0.24); glucose a weak one (0.09).

eda$cor <- list(
  age_married = correlations["age", "ever_married"],
  age_child   = correlations["age", "child"],
  age_bmi     = correlations["age", "bmi"],
  age_stroke  = correlations["age", "STROKE"],
  glu_stroke  = correlations["glucose", "STROKE"],
  age_hyp     = correlations["age", "hypertension"],
  age_glu     = correlations["age", "glucose"]
)

# Assessing if "ever married" is really a risk factor? (confounding by age)

model_married     <- glm(stroke ~ ever_married, data = train_data, family = binomial)
model_married_age <- glm(stroke ~ age + ever_married, data = train_data, family = binomial)
summary(model_married_age)

eda$married_or_unadj  <- unname(exp(coef(model_married)[2]))       # about 3.9
eda$married_or_ageadj <- unname(exp(coef(model_married_age)[3]))   # about 0.75 once age is in
eda$married_ageadj_p  <- summary(model_married_age)$coefficients[3, 4]

older <- train_data[train_data$age >= 40, ]
eda$married_rate_40plus <- as.list(tapply(older$stroke, older$ever_married, mean))
eda$married_n_40plus    <- as.list(c(table(older$ever_married)))

eda$stroke_age_min      <- min(train_data$age[train_data$stroke == 1])
eda$stroke_share_60plus <- mean(train_data$age[train_data$stroke == 1] >= 60)

#Interpretation - CONFOUNDING
# Without age, married people seem to have 3.9 times the odds of stroke and once age is in the model, the odds ratio drops to 0.75 and is not significant
# (p = 0.23). Married people are simply older. Age is a confounder that is a third variable that creates a false link between marriage and stroke.
# 71% of stroke patients are aged 60 or over.

# Save all the EDA numbers
write_json(eda, "results/eda_summary.json", auto_unbox = TRUE, digits = 6, pretty = TRUE)

# Presenting results in figures

train_data$group <- ifelse(train_data$stroke == 1, "Stroke", "No stroke")
group_colours    <- c("No stroke" = BLUE, "Stroke" = ORANGE)

# Figure 1: class balance and the three numeric variables
class_counts <- as.data.frame(table(train_data$group))
names(class_counts) <- c("group", "n")
class_counts$pct <- class_counts$n / sum(class_counts$n)

plot_balance <- ggplot(class_counts, aes(x = group, y = n, fill = group)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%d\n(%.1f%%)", n, 100 * pct)), vjust = -0.2, size = 3) +
  scale_fill_manual(values = group_colours, guide = "none") +
  scale_y_continuous(expand = expansion(c(0, 0.25))) +
  labs(x = NULL, y = "Patients", title = "Class balance")

plot_age <- ggplot(train_data, aes(x = age, y = after_stat(density), fill = group)) +
  geom_histogram(bins = 35, position = "identity", alpha = 0.55) +
  scale_fill_manual(values = group_colours, name = NULL) +
  labs(x = "Age (years)", y = "Density")

plot_glucose <- ggplot(train_data, aes(x = avg_glucose_level, y = after_stat(density), fill = group)) +
  geom_histogram(bins = 35, position = "identity", alpha = 0.55) +
  scale_fill_manual(values = group_colours, guide = "none") +
  labs(x = "Average glucose (mg/dL)", y = NULL)

plot_bmi <- ggplot(train_data[!is.na(train_data$bmi), ], aes(x = bmi, y = after_stat(density), fill = group)) +
  geom_histogram(bins = 35, position = "identity", alpha = 0.55) +
  scale_fill_manual(values = group_colours, guide = "none") +
  labs(x = "BMI (kg/m²)", y = NULL)

figure1 <- plot_balance + plot_age + plot_glucose + plot_bmi + plot_layout(widths = c(0.8, 1, 1, 1))
figure1
ggsave("figures/fig1_distributions.png", figure1, width = 12, height = 3.4, dpi = 200)

# Figure 2: stroke rate in each group
rate_rows <- data.frame()
for (v in group_vars) {
  one <- eda$cat[[v]]$table
  one$variable <- gsub("_", " ", v)
  rate_rows <- rbind(rate_rows, one)
}
rate_rows$level <- gsub("_", " ", rate_rows$level)
rate_rows$se    <- sqrt(rate_rows$rate * (1 - rate_rows$rate) / rate_rows$n)

figure2 <- ggplot(rate_rows, aes(x = level, y = rate)) +
  geom_col(fill = BLUE, width = 0.65) +
  geom_errorbar(aes(ymin = pmax(rate - 1.96 * se, 0), ymax = rate + 1.96 * se), width = 0.2, colour = INK2) +
  geom_hline(yintercept = mean(train_data$stroke), colour = ORANGE, linetype = "dashed") +
  facet_grid(~variable, scales = "free_x", space = "free_x") +
  scale_y_continuous(labels = percent) +
  labs(x = NULL, y = "Stroke rate (95% CI)", caption = "Dashed line: overall training stroke rate") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7.5), strip.text = element_text(size = 8))
figure2
ggsave("figures/fig2_categorical.png", figure2, width = 12, height = 3.6, dpi = 200)

# Figure 3: box plots and missing BMI
plot_box_age <- ggplot(train_data, aes(x = group, y = age)) +
  geom_boxplot(width = 0.5, outlier.size = 0.6, outlier.colour = GREY, colour = INK2) +
  labs(x = NULL, y = NULL, title = "Age (years)")

plot_box_glucose <- ggplot(train_data, aes(x = group, y = avg_glucose_level)) +
  geom_boxplot(width = 0.5, outlier.size = 0.6, outlier.colour = GREY, colour = INK2) +
  labs(x = NULL, y = NULL, title = "Average glucose (mg/dL)")

plot_box_bmi <- ggplot(train_data[!is.na(train_data$bmi), ], aes(x = group, y = bmi)) +
  geom_boxplot(width = 0.5, outlier.size = 0.6, outlier.colour = GREY, colour = INK2) +
  labs(x = NULL, y = NULL, title = "BMI (kg/m²)")

missing_rates <- data.frame(
  status = factor(c("BMI observed", "BMI missing"), levels = c("BMI observed", "BMI missing")),
  rate   = c(eda$rate_bmi_observed, eda$rate_bmi_missing)
)

plot_missing <- ggplot(missing_rates, aes(x = status, y = rate, fill = status)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = percent(rate, 0.1)), vjust = -0.3, size = 3) +
  scale_fill_manual(values = c("BMI observed" = BLUE, "BMI missing" = ORANGE), guide = "none") +
  scale_y_continuous(labels = percent, expand = expansion(c(0, 0.2))) +
  labs(x = NULL, y = "Stroke rate")

figure3 <- plot_box_age + plot_box_glucose + plot_box_bmi + plot_missing
figure3
ggsave("figures/fig3_outliers_missing.png", figure3, width = 12, height = 3.2, dpi = 200)

# Figure 4: correlation heat map and stroke rate by age band
correlation_long <- as.data.frame(as.table(correlations))
names(correlation_long) <- c("var1", "var2", "r")

plot_heatmap <- ggplot(correlation_long, aes(x = var1, y = var2, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 2.4) +
  scale_fill_gradient2(low = BLUE, mid = "#efefef", high = ORANGE, limits = c(-1, 1), name = "Spearman") +
  labs(x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 50, hjust = 1), panel.grid = element_blank())

train_data$age_band <- cut(train_data$age, breaks = c(0, 20, 30, 40, 50, 60, 70, 83), right = FALSE,
                           labels = c("0-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70+"))

age_rates <- data.frame(
  band = levels(train_data$age_band),
  rate = as.vector(tapply(train_data$stroke, train_data$age_band, mean)),
  n    = as.vector(table(train_data$age_band))
)
age_rates
write.csv(age_rates, "results/eda_age_bands.csv", row.names = FALSE)

#Interpretation - STROKE RATE BY AGE
# The stroke rate is almost zero below 40, then climbs steeply:
# 7.5% at 60 to 69 years and 17.2% at 70 and over.
age_rates$band <- factor(age_rates$band, levels = age_rates$band)

plot_age_bands <- ggplot(age_rates, aes(x = band, y = rate)) +
  geom_col(fill = BLUE, width = 0.65) +
  geom_text(aes(label = percent(rate, 0.1)), vjust = -0.3, size = 2.8) +
  scale_y_continuous(labels = percent, expand = expansion(c(0, 0.15))) +
  labs(x = "Age band (years)", y = "Stroke rate")

figure4 <- plot_heatmap + plot_age_bands + plot_layout(widths = c(1.3, 1))
figure4
ggsave("figures/fig4_correlation_age.png", figure4, width = 12, height = 4.6, dpi = 200)


#  Tools needed

CATEGORICAL <- c("gender", "ever_married", "work_type", "Residence_type", "smoking_status")
FEATURES    <- c("age", "avg_glucose_level", "bmi", "hypertension", "heart_disease", CATEGORICAL)

#  The cleaning recipe
# fit_preprocessor() LEARNS the cleaning settings from training data only.
# apply_preprocessor() USES those same settings on any data (a practice fold,
# the test set, or a new patient in the app). This prevents data leakage.

fit_preprocessor <- function(data, min_level = 30) {
  recipe <- list()

  # BMI: cap extreme values at the 0.5% and 99.5% points, then fill gaps with the median
  recipe$bmi_lo  <- unname(quantile(data$bmi, 0.005, na.rm = TRUE))
  recipe$bmi_hi  <- unname(quantile(data$bmi, 0.995, na.rm = TRUE))
  bmi_capped     <- pmin(pmax(data$bmi, recipe$bmi_lo), recipe$bmi_hi)
  recipe$bmi_med <- median(bmi_capped, na.rm = TRUE)
  bmi_filled     <- ifelse(is.na(bmi_capped), recipe$bmi_med, bmi_capped)

  # Glucose: take the log
  log_glucose <- log(data$avg_glucose_level)

  # Means and standard deviations, used to standardise
  recipe$mean <- c(age = mean(data$age), log_glucose = mean(log_glucose), bmi = mean(bmi_filled))
  recipe$sd   <- c(age = sd(data$age),   log_glucose = sd(log_glucose),   bmi = sd(bmi_filled))

  # Categories: groups with fewer than 30 people become "Other";
  # the most common group is the reference (gets no column of its own)
  recipe$levels <- list()
  recipe$ref    <- list()
  for (v in CATEGORICAL) {
    counts <- table(data[[v]])
    keep   <- names(counts)[counts >= min_level]
    if (any(counts < min_level)) keep <- c(keep, "Other")
    recipe$levels[[v]] <- keep
    recipe$ref[[v]]    <- names(which.max(counts))
  }

  # Remember the order of the final columns
  recipe$columns <- colnames(make_matrix(data[1:2, ], recipe))
  recipe
}

# Turn raw data into the numeric matrix the models use
make_matrix <- function(data, recipe) {
  bmi <- pmin(pmax(as.numeric(data$bmi), recipe$bmi_lo), recipe$bmi_hi)
  bmi_missing <- as.numeric(is.na(bmi))
  bmi[is.na(bmi)] <- recipe$bmi_med

  X <- cbind(
    age           = (as.numeric(data$age) - recipe$mean["age"]) / recipe$sd["age"],
    log_glucose   = (log(as.numeric(data$avg_glucose_level)) - recipe$mean["log_glucose"]) / recipe$sd["log_glucose"],
    bmi           = (bmi - recipe$mean["bmi"]) / recipe$sd["bmi"],
    bmi_missing   = bmi_missing,
    hypertension  = as.numeric(data$hypertension),
    heart_disease = as.numeric(data$heart_disease)
  )

  # One 0/1 column for every category except the reference
  for (v in CATEGORICAL) {
    x <- as.character(data[[v]])
    x[!(x %in% recipe$levels[[v]])] <- "Other"
    for (level in setdiff(recipe$levels[[v]], recipe$ref[[v]])) {
      X <- cbind(X, as.numeric(x == level))
      colnames(X)[ncol(X)] <- paste0(v, "_", gsub("[^A-Za-z0-9]+", "_", level))
    }
  }
  X
}

apply_preprocessor <- function(recipe, data) {
  X <- make_matrix(data, recipe)
  X[, recipe$columns, drop = FALSE]
}

# Scores

# AUC: the chance that a random stroke patient gets a higher score than a random non stroke patient
fast_auc <- function(y, score) {
  r  <- rank(score)
  n1 <- sum(y == 1)
  n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Platt scaling: turns any score into an realistic probability
# (a small logistic regression of the outcome on the score)
fit_platt <- function(score, y) {
  unname(coef(glm(y ~ score, family = binomial())))
}
apply_platt <- function(ab, score) {
  plogis(ab[1] + ab[2] * score)
}

# Cut off: the highest risk level that still catches at least 80% of strokes
pick_threshold <- function(y, prob, target_sens = 0.80) {
  candidates <- sort(unique(prob), decreasing = TRUE)
  for (t in candidates) {
    if (mean(prob[y == 1] >= t) >= target_sens) return(t)
  }
  min(prob)
}

# Sensitivity, specificity and friends at a given cut off
classif_metrics <- function(y, prob, threshold) {
  pred <- as.numeric(prob >= threshold)
  tp <- sum(pred == 1 & y == 1)
  fp <- sum(pred == 1 & y == 0)
  tn <- sum(pred == 0 & y == 0)
  fn <- sum(pred == 0 & y == 1)
  c(sensitivity  = tp / (tp + fn),
    specificity  = tn / (tn + fp),
    ppv          = tp / (tp + fp),
    npv          = tn / (tn + fn),
    f1           = 2 * tp / (2 * tp + fp + fn),
    balanced_acc = (tp / (tp + fn) + tn / (tn + fp)) / 2)
}

# Average precision (area under the precision recall curve)
avg_precision <- function(y, score) {
  y         <- y[order(score, decreasing = TRUE)]
  precision <- cumsum(y) / seq_along(y)
  sum(precision[y == 1]) / sum(y)
}

# SVM decision value, turned so that a bigger value means more stroke risk
svm_dv <- function(model, X) {
  d <- attr(predict(model, X, decision.values = TRUE), "decision.values")
  if (colnames(d)[1] == "0/1") -d[, 1] else d[, 1]
}

# Pick 15% of rows from each class (used as an early stopping set)
early_stop_rows <- function(y, seed) {
  set.seed(seed)
  rows0 <- which(y == 0)
  rows1 <- which(y == 1)
  c(sample(rows0, round(0.15 * length(rows0))),
    sample(rows1, round(0.15 * length(rows1))))
}

# The neural network, written with plain matrix maths ----
# Layers: input -> (Linear -> ReLU -> Dropout) x depth -> Linear -> output
# Loss: weighted cross entropy (stroke cases count about 19.5 times more)
# Learning: Adam, mini batches of 128, early stopping

relu     <- function(x) pmax(x, 0)
softplus <- function(x) ifelse(x > 30, x, log1p(exp(x)))   # log(1 + e^x), safely

# Start with small random weights (He initialisation)
mlp_init <- function(n_in, depth, width, seed = 1) {
  set.seed(seed)
  sizes  <- c(n_in, rep(width, depth), 1)
  params <- list()
  for (l in 1:(length(sizes) - 1)) {
    params[[l]] <- list(
      W = matrix(rnorm(sizes[l] * sizes[l + 1], 0, sqrt(2 / sizes[l])), sizes[l], sizes[l + 1]),
      b = rep(0, sizes[l + 1])
    )
  }
  params
}

# Forward pass: push the data through the layers
mlp_forward <- function(params, X, dropout = 0) {
  L <- length(params)
  H <- list(X)
  Z <- list()
  masks <- list()
  h <- X
  for (l in 1:L) {
    z <- sweep(h %*% params[[l]]$W, 2, params[[l]]$b, "+")   # weights times inputs, plus bias
    Z[[l]] <- z
    if (l < L) {
      h <- relu(z)
      if (dropout > 0) {                                      # switch off some units at random
        m <- matrix(runif(length(h)) > dropout, nrow(h)) / (1 - dropout)
        h <- h * m
        masks[[l]] <- m
      }
      H[[l + 1]] <- h
    }
  }
  list(logit = as.vector(Z[[L]]), H = H, Z = Z, masks = masks)
}

# The network's score for each patient (no dropout when predicting)
mlp_logit <- function(params, X) {
  mlp_forward(params, X, 0)$logit
}

# Weighted cross entropy loss
wbce <- function(z, y, pw) {
  mean(pw * y * softplus(-z) + (1 - y) * softplus(z))
}

# Backpropagation: how much each weight contributed to the error
mlp_backward <- function(params, fw, y, pw, wd) {
  L <- length(params)
  n <- length(y)
  p <- plogis(fw$logit)
  delta <- matrix((pw * y * (p - 1) + (1 - y) * p) / n, ncol = 1)   # error at the output
  grads <- vector("list", L)
  for (l in L:1) {
    grads[[l]] <- list(W = crossprod(fw$H[[l]], delta) + wd * params[[l]]$W,
                       b = colSums(delta))
    if (l > 1) {
      dh <- delta %*% t(params[[l]]$W)
      if (length(fw$masks) >= l - 1 && !is.null(fw$masks[[l - 1]])) dh <- dh * fw$masks[[l - 1]]
      delta <- dh * (fw$Z[[l - 1]] > 0)                                 # ReLU passes error only where it was active
    }
  }
  grads
}

# Train the network with Adam and early stopping
mlp_train <- function(Xtr, ytr, Xva, yva, depth = 2, width = 64, dropout = 0.3,
                      wd = 1e-4, lr = 1e-3, batch = 128, max_epochs = 300,
                      patience = 25, early_stop = TRUE, seed = 1) {
  params <- mlp_init(ncol(Xtr), depth, width, seed)
  pw <- sum(ytr == 0) / sum(ytr == 1)                     # weight for stroke cases

  # Adam keeps two running averages per weight
  m <- list()
  for (l in seq_along(params)) m[[l]] <- list(W = params[[l]]$W * 0, b = params[[l]]$b * 0)
  v <- m
  b1 <- 0.9; b2 <- 0.999; eps <- 1e-8; t <- 0

  history  <- data.frame()
  best     <- Inf
  best_par <- params
  best_ep  <- 0
  wait     <- 0
  n <- nrow(Xtr)

  for (ep in 1:max_epochs) {
    idx <- sample.int(n)                                  # shuffle patients each epoch
    for (s in seq(1, n, by = batch)) {
      rows <- idx[s:min(s + batch - 1, n)]
      fw <- mlp_forward(params, Xtr[rows, , drop = FALSE], dropout)
      g  <- mlp_backward(params, fw, ytr[rows], pw, wd)
      t  <- t + 1
      for (l in seq_along(params)) for (k in c("W", "b")) {   # Adam update
        m[[l]][[k]] <- b1 * m[[l]][[k]] + (1 - b1) * g[[l]][[k]]
        v[[l]][[k]] <- b2 * v[[l]][[k]] + (1 - b2) * g[[l]][[k]]^2
        mh <- m[[l]][[k]] / (1 - b1^t)
        vh <- v[[l]][[k]] / (1 - b2^t)
        params[[l]][[k]] <- params[[l]][[k]] - lr * mh / (sqrt(vh) + eps)
      }
    }

    # Score training and validation data 
    ztr <- mlp_logit(params, Xtr)
    zva <- mlp_logit(params, Xva)
    val_loss <- wbce(zva, yva, pw)
    history <- rbind(history, data.frame(epoch = ep,
                                         train_loss = wbce(ztr, ytr, pw), val_loss = val_loss,
                                         train_auc = fast_auc(ytr, ztr), val_auc = fast_auc(yva, zva)))

    # Early stopping: keep the best epoch, stop after 25 epochs with no improvement
    if (val_loss < best - 1e-4) {
      best <- val_loss; best_par <- params; best_ep <- ep; wait <- 0
    } else {
      wait <- wait + 1
      if (early_stop && wait >= patience) break
    }
  }

  if (early_stop) params <- best_par else best_ep <- ep
  list(params = params, history = history, best_epoch = best_ep,
       config = list(depth = depth, width = width, dropout = dropout, wd = wd, lr = lr, batch = batch))
}

# Check that backpropagation is correct by comparing with a numerical slope
mlp_grad_check <- function(seed = 3) {
  set.seed(seed)
  X <- matrix(rnorm(40 * 5), 40)
  y <- rbinom(40, 1, 0.3)
  par <- mlp_init(5, 2, 4, seed); pw <- 2; wd <- 0.01
  lossf <- function(pp) wbce(mlp_logit(pp, X), y, pw) + 0.5 * wd * sum(sapply(pp, function(q) sum(q$W^2)))
  g <- mlp_backward(par, mlp_forward(par, X), y, pw, wd)
  err <- c()
  for (l in seq_along(par)) for (i in 1:3) {
    j <- sample(length(par[[l]]$W), 1); h <- 1e-5
    pp <- par; pp[[l]]$W[j] <- pp[[l]]$W[j] + h
    pm <- par; pm[[l]]$W[j] <- pm[[l]]$W[j] - h
    num <- (lossf(pp) - lossf(pm)) / (2 * h)
    err <- c(err, abs(num - g[[l]]$W[j]) / max(1e-8, abs(num) + abs(g[[l]]$W[j])))
  }
  max(err)
}

mlp_grad_check()   # should be tiny (about 1e-9): the maths is correct

#Interpretation - GRADIENT CHECK
# The result is about 0.0000000005. Our backpropagation slopes agree with slopes
# measured numerically, so the neural network's learning maths is correct.


# PART 6: CROSS VALIDATION FOLDS
# The training data is split into 5 parts (folds). Each model is trained on 4 parts and scored on the 5th, five times over.
# The cleaning recipe is learned again inside every fold.

# Start the modelling from the saved files
train_data <- read.csv("data/train.csv", stringsAsFactors = FALSE)
test_data  <- read.csv("data/test.csv", stringsAsFactors = FALSE)

y <- train_data$stroke
n <- nrow(train_data)
K <- 5

# Give every patient a fold number (separately for each class)
set.seed(2026)
fold <- integer(n)
for (cls in 0:1) {
  rows <- which(y == cls)
  fold[rows] <- sample(rep(1:K, length.out = length(rows)))
}
table(fold, y)
saveRDS(fold, "results/folds.rds")

# Prepare the data for each fold
fold_data <- list()
for (k in 1:K) {
  recipe_k <- fit_preprocessor(train_data[fold != k, ])
  fold_data[[k]] <- list(
    X_train    = apply_preprocessor(recipe_k, train_data[fold != k, ]),
    y_train    = y[fold != k],
    X_valid    = apply_preprocessor(recipe_k, train_data[fold == k, ]),
    y_valid    = y[fold == k],
    rows_valid = which(fold == k)
  )
}

# The recipe learned on ALL training data (used later for the final models)
recipe <- fit_preprocessor(train_data)
X_all  <- apply_preprocessor(recipe, train_data)
dim(X_all)

timing <- list()


# MODEL 1: ELASTIC NET LOGISTIC REGRESSION
# Dials: alpha (0 = ridge, 1 = lasso) and lambda (penalty strength)

alphas  <- c(0, 0.25, 0.5, 0.75, 1)
lr_grid <- data.frame()
lr_oof  <- list()
start   <- Sys.time()

for (a in alphas) {
  lambdas <- glmnet(X_all, y, family = "binomial", alpha = a, nlambda = 60)$lambda

  valid_auc <- matrix(NA, K, length(lambdas))
  train_auc <- matrix(NA, K, length(lambdas))
  oof       <- matrix(NA, n, length(lambdas))

  for (k in 1:K) {
    d   <- fold_data[[k]]
    fit <- glmnet(d$X_train, d$y_train, family = "binomial", alpha = a, lambda = lambdas)
    score_valid <- predict(fit, d$X_valid, type = "link")
    score_train <- predict(fit, d$X_train, type = "link")
    for (j in 1:length(lambdas)) {
      valid_auc[k, j] <- fast_auc(d$y_valid, score_valid[, j])
      train_auc[k, j] <- fast_auc(d$y_train, score_train[, j])
    }
    oof[d$rows_valid, ] <- score_valid
  }

  lr_grid <- rbind(lr_grid, data.frame(
    alpha      = a,
    lambda     = lambdas,
    log_lambda = log(lambdas),
    cv_auc     = colMeans(valid_auc),
    cv_se      = apply(valid_auc, 2, sd) / sqrt(K),
    train_auc  = colMeans(train_auc),
    df         = glmnet(X_all, y, family = "binomial", alpha = a, lambda = lambdas)$df
  ))
  lr_oof[[as.character(a)]] <- oof
}

timing$lr_tune <- as.numeric(difftime(Sys.time(), start, units = "secs"))

best_lr <- lr_grid[which.max(lr_grid$cv_auc), ]
best_lr                                       # alpha 0.5, lambda about 0.016, CV AUC 0.844

#Interpretation - ELASTIC NET TUNING
# The best setting is alpha = 0.5 (half ridge, half lasso) and lambda = 0.016.
# Cross validated AUC = 0.844: the model ranks a stroke patient above a non
# stroke patient about 84% of the time on folds it did not see.
# Training AUC is 0.849, very close to 0.844, so the model is not overfitting.
# The penalty kept only 5 of the 16 columns: age, log glucose, bmi_missing,
# hypertension and heart disease. All the others were shrunk to exactly zero.
write.csv(lr_grid, "results/cv_logistic.csv", row.names = FALSE)

# Check: does giving stroke cases extra weight help? (answer: no)
weighted_auc <- c()
for (k in 1:K) {
  d   <- fold_data[[k]]
  w   <- ifelse(d$y_train == 1, sum(d$y_train == 0) / sum(d$y_train == 1), 1)
  fit <- glmnet(d$X_train, d$y_train, family = "binomial",
                alpha = best_lr$alpha, lambda = best_lr$lambda, weights = w)
  weighted_auc[k] <- fast_auc(d$y_valid, predict(fit, d$X_valid))
}
mean(weighted_auc)

#Interpretation - CLASS WEIGHTS FOR THE LOGISTIC MODEL
# With extra weight on stroke cases the CV AUC is 0.840, slightly LOWER than 0.844.
# So we fit the logistic model without weights.


# MODEL 2: SUPPORT VECTOR MACHINE
# Dials: the kernel (linear, polynomial, radial), C and gamma

svm_grid <- expand.grid(kernel = "radial", cost = 2^c(-3, -1, 1, 3, 5),
                        gamma = c(0.001, 0.003, 0.01, 0.03, 0.1, 0.3),
                        degree = NA, stringsAsFactors = FALSE)
svm_grid <- rbind(svm_grid,
                  data.frame(kernel = "linear", cost = c(0.001, 0.01, 0.1, 1), gamma = NA, degree = NA),
                  expand.grid(kernel = "polynomial", cost = c(0.01, 0.1, 1), gamma = 0.05,
                              degree = c(2, 3), stringsAsFactors = FALSE))
svm_grid$cv_auc    <- NA
svm_grid$cv_se     <- NA
svm_grid$train_auc <- NA
svm_grid$nsv_frac  <- NA
svm_grid$secs      <- NA

svm_oof <- list()
start   <- Sys.time()

for (g in 1:nrow(svm_grid)) {
  setting   <- svm_grid[g, ]
  valid_auc <- c()
  train_auc <- c()
  n_sv      <- c()
  oof       <- rep(NA, n)
  start_g   <- Sys.time()

  for (k in 1:K) {
    d  <- fold_data[[k]]
    pw <- sum(d$y_train == 0) / sum(d$y_train == 1)      # stroke cases weighted about 19.5

    if (setting$kernel == "linear") {
      model <- svm(x = d$X_train, y = factor(d$y_train), kernel = "linear", cost = setting$cost,
                   scale = FALSE, class.weights = c("0" = 1, "1" = pw), cachesize = 200, tolerance = 0.01)
    } else if (setting$kernel == "radial") {
      model <- svm(x = d$X_train, y = factor(d$y_train), kernel = "radial", cost = setting$cost,
                   gamma = setting$gamma, scale = FALSE, class.weights = c("0" = 1, "1" = pw),
                   cachesize = 200, tolerance = 0.01)
    } else {
      model <- svm(x = d$X_train, y = factor(d$y_train), kernel = "polynomial", cost = setting$cost,
                   gamma = setting$gamma, degree = setting$degree, coef0 = 1, scale = FALSE,
                   class.weights = c("0" = 1, "1" = pw), cachesize = 200, tolerance = 0.01)
    }

    dv <- svm_dv(model, d$X_valid)
    oof[d$rows_valid] <- dv
    valid_auc <- c(valid_auc, fast_auc(d$y_valid, dv))
    train_auc <- c(train_auc, fast_auc(d$y_train, svm_dv(model, d$X_train)))
    n_sv      <- c(n_sv, model$tot.nSV / nrow(d$X_train))
  }

  svm_grid$cv_auc[g]    <- mean(valid_auc)
  svm_grid$cv_se[g]     <- sd(valid_auc) / sqrt(K)
  svm_grid$train_auc[g] <- mean(train_auc)
  svm_grid$nsv_frac[g]  <- mean(n_sv)
  svm_grid$secs[g]      <- as.numeric(difftime(Sys.time(), start_g, units = "secs"))
  svm_oof[[g]] <- oof
  cat(setting$kernel, "C =", setting$cost, "gamma =", setting$gamma, " CV AUC =", round(mean(valid_auc), 4), "\n")
}

timing$svm_tune <- as.numeric(difftime(Sys.time(), start, units = "secs"))

best_svm_row <- which.max(svm_grid$cv_auc)
best_svm     <- svm_grid[best_svm_row, ]
best_svm                                      # linear kernel, C = 0.01

#Interpretation - SVM TUNING
# The linear kernel (a straight boundary) with C = 0.01 gave CV AUC = 0.842.
# The best radial (curved) setting gave the same, 0.842, and polynomial kernels
# did slightly worse. Very flexible radial settings (large gamma) OVERFIT:
# training AUC 0.99 but cross validated AUC only 0.74.
# Since a straight boundary is as good as a curved one, we keep the simpler linear kernel.
# A small C means a wide margin that tolerates many points inside it.
write.csv(svm_grid, "results/cv_svm.csv", row.names = FALSE)


# MODEL 3: DEEP NEURAL NETWORK
# Stage A: number of hidden layers (1 to 5) and units per layer (16, 32, 64)
# Stage B: dropout and weight decay for the best architecture
# Each setting is run with 2 random starts on all 5 folds.

run_network_setting <- function(depth, width, dropout, wd) {
  valid_auc <- c()
  train_auc <- c()
  epochs    <- c()
  oof       <- rep(NA, n)
  start_s   <- Sys.time()

  for (s in 1:2) {
    for (k in 1:K) {
      d  <- fold_data[[k]]
      es <- early_stop_rows(d$y_train, 100 + k)          # 15% kept aside for early stopping
      fit <- mlp_train(d$X_train[-es, ], d$y_train[-es], d$X_train[es, ], d$y_train[es],
                       depth = depth, width = width, dropout = dropout, wd = wd, seed = 1000 * s + k)
      z <- mlp_logit(fit$params, d$X_valid)
      if (s == 1) oof[d$rows_valid] <- z
      valid_auc <- c(valid_auc, fast_auc(d$y_valid, z))
      train_auc <- c(train_auc, fast_auc(d$y_train, mlp_logit(fit$params, d$X_train)))
      epochs    <- c(epochs, fit$best_epoch)
    }
  }

  fold_means <- tapply(valid_auc, rep(1:K, 2), mean)
  seed_means <- tapply(valid_auc, rep(1:2, each = K), mean)
  row <- data.frame(depth = depth, width = width, dropout = dropout, wd = wd,
                    cv_auc = mean(valid_auc), cv_se = sd(fold_means) / sqrt(K), seed_sd = sd(seed_means),
                    train_auc = mean(train_auc), epochs = mean(epochs),
                    secs = as.numeric(difftime(Sys.time(), start_s, units = "secs")))
  list(row = row, oof = oof)
}

start <- Sys.time()

# Stage A: how many layers and units?
dnn_A <- data.frame()
for (depth in 1:5) {
  for (width in c(16, 32, 64)) {
    result <- run_network_setting(depth, width, 0.3, 1e-4)
    dnn_A  <- rbind(dnn_A, result$row)
    cat("layers =", depth, " units =", width, " CV AUC =", round(result$row$cv_auc, 4), "\n")
  }
}
write.csv(dnn_A, "results/cv_dnn.csv", row.names = FALSE)

# A "deep" network needs at least 2 hidden layers; 1 layer is kept only for comparison
deep_rows    <- dnn_A[dnn_A$depth >= 2, ]
best_arch    <- deep_rows[which.max(deep_rows$cv_auc), ]
one_layer    <- dnn_A[dnn_A$depth == 1, ]
shallow_best <- one_layer[which.max(one_layer$cv_auc), ]
best_arch                                     # 3 layers of 32 units

#Interpretation - NUMBER OF HIDDEN LAYERS
# 3 hidden layers of 32 units gave the best CV AUC (0.835).
# 1 layer gave 0.833, almost the same; 4 and 5 layers did worse (about 0.82):
# extra layers add complexity (variance) without finding new patterns.

# Stage B: how much dropout and weight decay?
dnn_B   <- data.frame()
dnn_oof <- list()
for (dropout in c(0, 0.15, 0.3, 0.5)) {
  for (wd in c(0, 1e-4, 1e-3)) {
    result <- run_network_setting(best_arch$depth, best_arch$width, dropout, wd)
    dnn_B  <- rbind(dnn_B, result$row)
    dnn_oof[[paste(dropout, wd)]] <- result$oof
    cat("dropout =", dropout, " weight decay =", wd, " CV AUC =", round(result$row$cv_auc, 4), "\n")
  }
}
write.csv(dnn_B, "results/cv_dnn_regularisation.csv", row.names = FALSE)

best_dnn <- dnn_B[which.max(dnn_B$cv_auc), ]
best_dnn                                      # dropout 0.3, weight decay 0.0001

#Interpretation - DROPOUT AND WEIGHT DECAY
# Without dropout the network stopped after about 10 epochs (it began to overfit
# straight away) and CV AUC fell to about 0.827.
# Dropout 0.3 with weight decay 0.0001 was best (CV AUC 0.835).
# Dropout 0.5 removed too much and did slightly worse.

timing$dnn_tune <- as.numeric(difftime(Sys.time(), start, units = "secs"))


#  MODEL 4: GRADIENT BOOSTING 
# Dials: tree depth and number of trees

n_trees_list <- seq(50, 1500, by = 50)
gbm_grid <- data.frame()
gbm_oof  <- list()
start    <- Sys.time()

for (depth in c(1, 2, 3, 5)) {
  valid_auc <- matrix(NA, K, length(n_trees_list))
  train_auc <- matrix(NA, K, length(n_trees_list))
  oof       <- matrix(NA, n, length(n_trees_list))

  for (k in 1:K) {
    d <- fold_data[[k]]
    set.seed(k)
    w <- ifelse(d$y_train == 1, sum(d$y_train == 0) / sum(d$y_train == 1), 1)
    model <- gbm.fit(d$X_train, d$y_train, w = w, distribution = "bernoulli", n.trees = 1500,
                     interaction.depth = depth, shrinkage = 0.01, bag.fraction = 0.5,
                     n.minobsinnode = 10, verbose = FALSE)
    score_valid <- predict(model, d$X_valid, n.trees = n_trees_list)
    score_train <- predict(model, d$X_train, n.trees = n_trees_list)
    for (j in 1:length(n_trees_list)) {
      valid_auc[k, j] <- fast_auc(d$y_valid, score_valid[, j])
      train_auc[k, j] <- fast_auc(d$y_train, score_train[, j])
    }
    oof[d$rows_valid, ] <- score_valid
  }

  gbm_grid <- rbind(gbm_grid, data.frame(depth = depth, n_trees = n_trees_list,
                                         cv_auc = colMeans(valid_auc),
                                         cv_se = apply(valid_auc, 2, sd) / sqrt(K),
                                         train_auc = colMeans(train_auc)))
  gbm_oof[[as.character(depth)]] <- oof
}

timing$gbm_tune <- as.numeric(difftime(Sys.time(), start, units = "secs"))

best_gbm <- gbm_grid[which.max(gbm_grid$cv_auc), ]
best_gbm                                      # depth 2, 250 trees

#Interpretation - GRADIENT BOOSTING
# Small trees (depth 2) and 250 trees gave CV AUC = 0.841.
# With more trees, training AUC keeps rising while CV AUC falls: overfitting.
write.csv(gbm_grid, "results/cv_gbm.csv", row.names = FALSE)

# ---- Practice (out of fold) scores of each tuned model ----
# Used to fit the probability correction and to choose cut offs,
# so the test set is never touched.

best_lambdas <- lr_grid$lambda[lr_grid$alpha == best_lr$alpha]
oof <- data.frame(
  y    = y,
  fold = fold,
  lr   = lr_oof[[as.character(best_lr$alpha)]][, which.min(abs(best_lambdas - best_lr$lambda))],
  svm  = svm_oof[[best_svm_row]],
  dnn  = dnn_oof[[paste(best_dnn$dropout, best_dnn$wd)]],
  gbm  = gbm_oof[[as.character(best_gbm$depth)]][, which(n_trees_list == best_gbm$n_trees)]
)
write.csv(oof, "results/oof_scores.csv", row.names = FALSE)

# Summary of the four tuned models
cv_summary <- data.frame(
  model     = MODELS,
  cv_auc    = c(best_lr$cv_auc, best_svm$cv_auc, best_dnn$cv_auc, best_gbm$cv_auc),
  cv_se     = c(best_lr$cv_se, best_svm$cv_se, best_dnn$cv_se, best_gbm$cv_se),
  train_auc = c(best_lr$train_auc, best_svm$train_auc, best_dnn$train_auc, best_gbm$train_auc),
  best_kernel = c(NA, best_svm$kernel, NA, NA)
)
cv_summary
write.csv(cv_summary, "results/cv_summary.csv", row.names = FALSE)

#Interpretation - ALL FOUR MODELS IN CROSS VALIDATION
# Elastic net 0.844, SVM 0.842, gradient boosting 0.841, neural network 0.835.
# All four reach about the same level. This suggests the limit comes from the
# information in the 10 predictors, not from the choice of model.

tuning <- list(best_lr = best_lr, best_svm = best_svm, best_dnn = best_dnn, best_gbm = best_gbm,
               lr_weighted_cv_auc = mean(weighted_auc), timing = timing,
               dnn_shallow_baseline = shallow_best)
saveRDS(tuning, "results/tuning.rds")


#  FIT THE FINAL MODELS ON ALL TRAINING DATA
#
X_train <- X_all
y_train <- train_data$stroke
X_test  <- apply_preprocessor(recipe, test_data)   # the same recipe, learned on training data
y_test  <- test_data$stroke
pw      <- sum(y_train == 0) / sum(y_train == 1)
fit_time <- c()

# Model 1: elastic net
start <- Sys.time()
lr_model <- glmnet(X_train, y_train, family = "binomial", alpha = best_lr$alpha)
fit_time["Elastic net logistic"] <- as.numeric(difftime(Sys.time(), start, units = "secs"))
lr_lambda <- best_lr$lambda

# Model 2: SVM (linear kernel)
start <- Sys.time()
svm_model <- svm(x = X_train, y = factor(y_train), kernel = "linear", cost = best_svm$cost,
                 scale = FALSE, class.weights = c("0" = 1, "1" = pw), tolerance = 0.01)
fit_time["Support vector machine"] <- as.numeric(difftime(Sys.time(), start, units = "secs"))

# The SVM's weight vector, margin width and support vectors
svm_w       <- as.vector(t(svm_model$coefs) %*% svm_model$SV)
svm_limit   <- svm_model$cost * ifelse(y_train[svm_model$index] == 1, pw, 1)
svm_bounded <- sum(abs(svm_model$coefs) >= 0.999 * svm_limit)   # inside the margin or misclassified
svm_model$tot.nSV                                                # number of support vectors
2 / sqrt(sum(svm_w^2))                                           # margin width

#Interpretation - SUPPORT VECTORS AND THE MARGIN
# 2,245 of the 4,087 training patients (55%) are support vectors: only these
# points decide where the boundary goes. 2,229 of them sit inside the margin
# or on the wrong side, and only 16 lie exactly on the margin edge.
# So many support vectors means stroke and non stroke patients overlap a lot:
# many healthy older people look just like stroke patients on these 10 facts.
# The margin is 1.28 standardised units wide.

# Model 3: neural network (15% kept aside for early stopping)
es <- early_stop_rows(y_train, 7)
start <- Sys.time()
dnn_model <- mlp_train(X_train[-es, ], y_train[-es], X_train[es, ], y_train[es],
                       depth = best_dnn$depth, width = best_dnn$width,
                       dropout = best_dnn$dropout, wd = best_dnn$wd, seed = 11)
fit_time["Deep neural network"] <- as.numeric(difftime(Sys.time(), start, units = "secs"))

# The same network with NO protection against overfitting (for Figure 7)
dnn_overfit <- mlp_train(X_train[-es, ], y_train[-es], X_train[es, ], y_train[es],
                         depth = best_dnn$depth, width = best_dnn$width,
                         dropout = 0, wd = 0, max_epochs = 250, early_stop = FALSE, seed = 11)
tail(dnn_overfit$history, 1)                  # training AUC near 1, validation AUC much lower

#Interpretation - OVERFITTING
# Without dropout, weight decay or early stopping, the network reaches a training
# AUC of 0.999 but a validation AUC of only 0.80. It has memorised the training
# patients instead of learning a general pattern. This is overfitting.

# Model 4: gradient boosting
set.seed(1)
start <- Sys.time()
gbm_model <- gbm.fit(X_train, y_train, w = ifelse(y_train == 1, pw, 1), distribution = "bernoulli",
                     n.trees = best_gbm$n_trees, interaction.depth = best_gbm$depth, shrinkage = 0.01,
                     bag.fraction = 0.5, n.minobsinnode = 10, verbose = FALSE)
fit_time["Gradient boosting"] <- as.numeric(difftime(Sys.time(), start, units = "secs"))

# One function to get any model's raw score
get_score <- function(model_name, X) {
  if (model_name == "Elastic net logistic")   return(as.vector(predict(lr_model, X, s = lr_lambda, type = "link")))
  if (model_name == "Support vector machine") return(svm_dv(svm_model, X))
  if (model_name == "Deep neural network")    return(mlp_logit(dnn_model$params, X))
  if (model_name == "Gradient boosting")      return(predict(gbm_model, X, n.trees = best_gbm$n_trees))
}

# Probability correction and cut offs 

oof_column <- c("Elastic net logistic" = "lr", "Support vector machine" = "svm",
                "Deep neural network" = "dnn", "Gradient boosting" = "gbm")

# The penalty squeezes the logistic predictions; this slope shows how much (about 1.5)
oof_slope_uncal <- coef(glm(oof$y ~ oof$lr, family = binomial))[2]

platt      <- list()
thresholds <- c()
for (m in MODELS) {
  score <- oof[[oof_column[m]]]
  platt[[m]]    <- fit_platt(score, oof$y)
  thresholds[m] <- pick_threshold(oof$y, apply_platt(platt[[m]], score), 0.80)
}
thresholds                                    # final model cut off is about 4.6%

#Interpretation - CALIBRATION AND CUT OFF
# oof_slope_uncal is about 1.54 (it should be 1). The penalty squeezed the logistic
# predictions towards the average, so we correct them with Platt scaling.
# The cut off for the final model is 4.6%: patients with a predicted risk of 4.6%
# or more are flagged for referral. It was chosen to catch at least 80% of strokes
# in the practice (cross validation) predictions, never on the test set.


#  TEST SET COMPARISON AND CHOOSING THE FINAL MODEL
# The test set is used here for the first and only time.

test_prob <- list()
pred_time <- c()
for (m in MODELS) {
  start <- Sys.time()
  score <- get_score(m, X_test)
  pred_time[m] <- as.numeric(difftime(Sys.time(), start, units = "secs")) / nrow(X_test) * 1000
  test_prob[[m]] <- apply_platt(platt[[m]], score)
}

# Bootstrap samples of the test set, for a range on the average precision
set.seed(99)
boot_rows <- matrix(NA, length(y_test), 2000)
for (b in 1:2000) {
  boot_rows[, b] <- c(sample(which(y_test == 1), replace = TRUE),
                      sample(which(y_test == 0), replace = TRUE))
}

test_results <- data.frame()
rocs <- list()
for (m in MODELS) {
  p <- test_prob[[m]]
  rocs[[m]] <- roc(y_test, p, levels = c(0, 1), direction = "<", quiet = TRUE)
  auc_ci    <- ci.auc(rocs[[m]], method = "delong")

  ap_boot <- c()
  for (b in 1:2000) ap_boot[b] <- avg_precision(y_test[boot_rows[, b]], p[boot_rows[, b]])

  metrics <- classif_metrics(y_test, p, thresholds[m])
  cal     <- coef(glm(y_test ~ qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6)), family = binomial))

  test_results <- rbind(test_results, data.frame(
    model = m, auc = auc_ci[2], auc_lo = auc_ci[1], auc_hi = auc_ci[3],
    ap = avg_precision(y_test, p), ap_lo = quantile(ap_boot, 0.025), ap_hi = quantile(ap_boot, 0.975),
    brier = mean((p - y_test)^2),
    logloss = -mean(y_test * log(pmax(p, 1e-12)) + (1 - y_test) * log(pmax(1 - p, 1e-12))),
    cal_intercept = cal[1], cal_slope = cal[2], threshold = thresholds[m], t(metrics),
    oof_auc = fast_auc(oof$y, oof[[oof_column[m]]]),
    train_auc = fast_auc(y_train, get_score(m, X_train)),
    fit_secs = fit_time[m], pred_ms_per_1000 = 1000 * pred_time[m], row.names = NULL))
}

test_results$brier_null <- mean((mean(y_train) - y_test)^2)

# DeLong test: is each model's AUC different from the logistic model's?
test_results$delong_p_vs_lr <- NA
for (i in 2:4) {
  test_results$delong_p_vs_lr[i] <- roc.test(rocs[[MODELS[1]]], rocs[[MODELS[i]]],
                                             method = "delong", paired = TRUE)$p.value
}

test_results$tune_secs <- c(timing$lr_tune, timing$svm_tune, timing$dnn_tune, timing$gbm_tune)
test_results$n_params  <- c(sum(coef(lr_model, s = lr_lambda) != 0), svm_model$tot.nSV,
                            sum(sapply(dnn_model$params, function(q) length(q$W) + length(q$b))), NA)

test_results[, c("model", "auc", "auc_lo", "auc_hi", "sensitivity", "specificity", "brier", "delong_p_vs_lr")]
write.csv(test_results, "results/test_results.csv", row.names = FALSE)

#Interpretation - TEST SET RESULTS
# Test AUC: elastic net 0.877 (95% CI 0.833 to 0.920), SVM 0.875,
# gradient boosting 0.871, neural network 0.867.
# The DeLong p values against the elastic net are all above 0.27, so no model
# is significantly better than another.
# At the cut off, the elastic net catches 45 of the 50 strokes (sensitivity 90%)
# and correctly clears 72% of non stroke patients (specificity).
# Brier score 0.039 (lower is better; predicting the average for everyone gives 0.047).
# The test AUC (0.877) is a little higher than the CV AUC (0.844). This is chance:
# the test set has only 50 strokes and its confidence interval includes 0.844.

# Choose the final model 
# The simplest model whose CV AUC is within one standard error of the best.
best_row      <- which.max(cv_summary$cv_auc)
cutoff        <- cv_summary$cv_auc[best_row] - cv_summary$cv_se[best_row]
simple_order  <- c("Elastic net logistic", "Gradient boosting", "Support vector machine", "Deep neural network")
good_enough   <- cv_summary$model[cv_summary$cv_auc >= cutoff]
final_model   <- simple_order[simple_order %in% good_enough][1]
final_model                                   # "Elastic net logistic"

#Interpretation - FINAL MODEL
# The elastic net has the best CV AUC, so the rule picks it. It is also the
# simplest, the easiest to explain, the best calibrated and the fastest
# (it fits in about 0.03 seconds and needs only 6 numbers to predict).



# FIGURES ON MODEL COMPLEXITY AND THE TEST RESULTS

# Figure 5: elastic net path, SVM grid, SVM complexity
lr_path <- lr_grid[lr_grid$alpha == best_lr$alpha, ]

f5a <- ggplot(lr_path, aes(x = log_lambda)) +
  geom_ribbon(aes(ymin = cv_auc - cv_se, ymax = cv_auc + cv_se), fill = BLUE, alpha = 0.15) +
  geom_line(aes(y = cv_auc, colour = "Cross validated")) +
  geom_line(aes(y = train_auc, colour = "Training")) +
  geom_vline(xintercept = log(best_lr$lambda), linetype = 2, colour = INK2) +
  scale_colour_manual(values = c("Cross validated" = BLUE, "Training" = GREY), name = NULL) +
  labs(x = "log(lambda)  (larger = simpler)", y = "AUC",
       title = sprintf("Elastic net (alpha = %.2f)", best_lr$alpha)) +
  theme(legend.position = "bottom")

radial <- svm_grid[svm_grid$kernel == "radial", ]

f5b <- ggplot(radial, aes(x = factor(cost), y = factor(gamma), fill = cv_auc)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.3f", cv_auc)), size = 2.5) +
  scale_fill_gradient(low = "#eef4fd", high = BLUE, name = "CV AUC") +
  labs(x = "Cost C", y = "gamma", title = "SVM RBF grid (CV AUC)")

best_radial_cost <- radial$cost[which.max(radial$cv_auc)]
radial_best_c    <- radial[radial$cost == best_radial_cost, ]
radial_long <- rbind(data.frame(gamma = radial_best_c$gamma, value = radial_best_c$cv_auc, name = "cv_auc"),
                     data.frame(gamma = radial_best_c$gamma, value = radial_best_c$train_auc, name = "train_auc"))

f5c <- ggplot(radial_long, aes(x = gamma, y = value, colour = name)) +
  geom_line() + geom_point(size = 1.5) + scale_x_log10() +
  scale_colour_manual(values = c(cv_auc = ORANGE, train_auc = GREY), labels = c("Cross validated", "Training"), name = NULL) +
  labs(x = "gamma (log scale; larger = more flexible)", y = "AUC",
       title = sprintf("SVM: complexity at C = %g", best_radial_cost)) +
  theme(legend.position = "bottom")

ggsave("figures/fig5_lr_svm_tuning.png", f5a + f5b + f5c + plot_layout(widths = c(1, 1.1, 1)),
       width = 13, height = 4, dpi = 200)

# Figure 6: neural network depth and gradient boosting trees
dnn_long <- rbind(data.frame(depth = dnn_A$depth, width = dnn_A$width, value = dnn_A$cv_auc, name = "cv_auc"),
                  data.frame(depth = dnn_A$depth, width = dnn_A$width, value = dnn_A$train_auc, name = "train_auc"))

f6a <- ggplot(dnn_long, aes(x = depth, y = value, colour = name, linetype = factor(width))) +
  geom_line() + geom_point(size = 1.5) +
  scale_colour_manual(values = c(cv_auc = AQUA, train_auc = GREY), labels = c("Cross validated", "Training"), name = NULL) +
  scale_linetype_manual(values = c(`16` = 2, `32` = 3, `64` = 1), name = "Width") +
  labs(x = "Number of hidden layers", y = "AUC", title = "DNN: depth and width") +
  theme(legend.position = "bottom", legend.box = "vertical")

f6b <- ggplot(gbm_grid, aes(x = n_trees)) +
  geom_line(aes(y = cv_auc, colour = factor(depth))) +
  geom_line(aes(y = train_auc, colour = factor(depth)), linetype = 3) +
  scale_colour_manual(values = c(`1` = "#84b9f3", `2` = YELLOW, `3` = "#d28e05", `5` = "#8a5a00"), name = "Tree depth") +
  labs(x = "Number of trees", y = "AUC (solid = CV, dotted = training)", title = "Gradient boosting") +
  theme(legend.position = "bottom")

ggsave("figures/fig6_dnn_gbm_complexity.png", f6a + f6b, width = 11, height = 4, dpi = 200)

# Figure 7: neural network learning curves, with and without regularisation
h1 <- dnn_model$history;   h1$run <- "Regularised (dropout, L2, early stopping)"
h2 <- dnn_overfit$history; h2$run <- "No regularisation, 250 epochs"
h  <- rbind(h1, h2)

loss_long <- rbind(data.frame(epoch = h$epoch, run = h$run, value = h$train_loss, name = "train_loss"),
                   data.frame(epoch = h$epoch, run = h$run, value = h$val_loss, name = "val_loss"))
auc_long  <- rbind(data.frame(epoch = h$epoch, run = h$run, value = h$train_auc, name = "train_auc"),
                   data.frame(epoch = h$epoch, run = h$run, value = h$val_auc, name = "val_auc"))

f7a <- ggplot(loss_long, aes(x = epoch, y = value, colour = name)) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~run, scales = "free_x") +
  scale_colour_manual(values = c(train_loss = GREY, val_loss = AQUA), labels = c("Training", "Validation"), name = NULL) +
  geom_vline(data = data.frame(run = "Regularised (dropout, L2, early stopping)", e = dnn_model$best_epoch),
             aes(xintercept = e), linetype = 2, colour = INK2) +
  labs(x = "Epoch", y = "Weighted cross entropy") +
  theme(legend.position = "bottom")

f7b <- ggplot(auc_long, aes(x = epoch, y = value, colour = name)) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~run, scales = "free_x") +
  scale_colour_manual(values = c(train_auc = GREY, val_auc = AQUA), labels = c("Training", "Validation"), name = NULL) +
  labs(x = "Epoch", y = "AUC") +
  theme(legend.position = "none")

ggsave("figures/fig7_dnn_curves.png", f7a / f7b, width = 11, height = 6, dpi = 200)

# Figure 8 (file fig9): ROC curves, precision recall curves and calibration on the test set
roc_points <- data.frame()
pr_points  <- data.frame()
cal_points <- data.frame()

for (m in MODELS) {
  roc_points <- rbind(roc_points, data.frame(model = m, fpr = 1 - rocs[[m]]$specificities,
                                             tpr = rocs[[m]]$sensitivities))

  ordered_y <- y_test[order(test_prob[[m]], decreasing = TRUE)]
  pr_points <- rbind(pr_points, data.frame(model = m, recall = cumsum(ordered_y) / sum(ordered_y),
                                           precision = cumsum(ordered_y) / seq_along(ordered_y)))

  p     <- test_prob[[m]]
  group <- floor(8 * (rank(p, ties.method = "first") - 1) / length(p) + 1)   # 8 equal sized risk groups
  cal_points <- rbind(cal_points, data.frame(model = m,
                                             mean_pred = as.vector(tapply(p, group, mean)),
                                             observed  = as.vector(tapply(y_test, group, mean))))
}

roc_labels <- setNames(sprintf("%s (AUC %.3f)", MODELS, test_results$auc), MODELS)

g1 <- ggplot(roc_points, aes(x = fpr, y = tpr, colour = model)) +
  geom_abline(linetype = 3, colour = GREY) +
  geom_step(linewidth = 0.8) +
  scale_colour_manual(values = MODEL_COLS, labels = roc_labels, name = NULL) +
  coord_equal() +
  labs(x = "1 - specificity", y = "Sensitivity", title = "ROC curves (test set)") +
  theme(legend.position = c(0.62, 0.2), legend.text = element_text(size = 7))

g2 <- ggplot(pr_points, aes(x = recall, y = precision, colour = model)) +
  geom_hline(yintercept = mean(y_test), linetype = 3, colour = GREY) +
  geom_path(linewidth = 0.8) +
  scale_colour_manual(values = MODEL_COLS, guide = "none") +
  labs(x = "Recall (sensitivity)", y = "Precision (PPV)", title = "Precision recall (test set)")

g3 <- ggplot(cal_points, aes(x = mean_pred, y = observed, colour = model)) +
  geom_abline(linetype = 3, colour = GREY) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.8) +
  scale_colour_manual(values = MODEL_COLS, guide = "none") +
  labs(x = "Mean predicted risk", y = "Observed stroke rate", title = "Calibration (test, 8 risk groups)")

ggsave("figures/fig9_test_roc_pr_cal.png", g1 + g2 + g3, width = 13, height = 4.3, dpi = 200)


# PART 14: INTERPRETING THE FINAL MODEL

# Probability from any model for raw patient data
get_prob <- function(model_name, data) {
  X <- apply_preprocessor(recipe, data)
  apply_platt(platt[[model_name]], get_score(model_name, X))
}

# Odds ratios with bootstrap ranges 
# Resample the training patients 500 times and refit the model each time

coefs    <- as.matrix(coef(lr_model, s = lr_lambda))
lambda_path <- lr_model$lambda

set.seed(2026)
boot_coefs <- matrix(NA, nrow(coefs), 500)
for (b in 1:500) {
  rows <- c(sample(which(y_train == 1), replace = TRUE),
            sample(which(y_train == 0), replace = TRUE))
  fit  <- glmnet(X_train[rows, ], y_train[rows], family = "binomial",
                 alpha = best_lr$alpha, lambda = lambda_path)
  boot_coefs[, b] <- as.vector(coef(fit, s = lr_lambda))
}
rownames(boot_coefs) <- rownames(coefs)

odds_ratios <- data.frame(
  term = rownames(coefs),
  beta = coefs[, 1],
  or   = exp(coefs[, 1]),
  lo   = exp(apply(boot_coefs, 1, quantile, 0.025)),
  hi   = exp(apply(boot_coefs, 1, quantile, 0.975)),
  selected_pct = 100 * rowMeans(boot_coefs != 0)
)
odds_ratios$per <- "presence vs absence"
odds_ratios$per[odds_ratios$term == "age"]         <- sprintf("per SD (%.1f years)", recipe$sd["age"])
odds_ratios$per[odds_ratios$term == "log_glucose"] <- sprintf("per SD of log glucose (x%.2f glucose)", exp(recipe$sd["log_glucose"]))
odds_ratios$per[odds_ratios$term == "bmi"]         <- sprintf("per SD (%.1f kg/m2)", recipe$sd["bmi"])
odds_ratios$or_per10y <- ifelse(odds_ratios$term == "age", exp(odds_ratios$beta * 10 / recipe$sd["age"]), NA)

odds_ratios[odds_ratios$beta != 0, c("term", "or", "lo", "hi", "selected_pct")]

#Interpretation - ODDS RATIOS
# Age: OR = 2.37 per standard deviation (22.7 years), 95% range 2.11 to 2.63.
#   Each extra 10 years multiplies the odds of stroke by about 1.46.
# bmi_missing: OR = 2.38 (1.31 to 3.75). Patients with no BMI recorded had
#   higher odds, probably because sicker patients were not weighed.
# Hypertension OR = 1.26 and heart disease OR = 1.25, after allowing for age.
# Log glucose: OR = 1.12 per standard deviation, a small increase.
# Sex, marriage, work type, residence, smoking and BMI value were removed (OR = 1).
# These are associations, not causes: the data are a snapshot in time.
write.csv(odds_ratios, "results/odds_ratios.csv", row.names = FALSE)
saveRDS(boot_coefs, "results/lr_bootstrap_coefs.rds")

# Permutation importance on the test set 
# Shuffle one predictor, see how much the AUC drops (30 times each)

set.seed(7)
importance <- data.frame()
for (m in MODELS) {
  base_auc <- fast_auc(y_test, get_prob(m, test_data))
  for (v in FEATURES) {
    drops <- c()
    for (r in 1:30) {
      shuffled <- test_data
      shuffled[[v]] <- sample(shuffled[[v]])
      drops[r] <- base_auc - fast_auc(y_test, get_prob(m, shuffled))
    }
    importance <- rbind(importance, data.frame(model = m, variable = v, drop = mean(drops), sd = sd(drops)))
  }
}
importance[importance$model == final_model, ]

#Interpretation - PERMUTATION IMPORTANCE
# Shuffling age drops the test AUC by about 0.29: age is by far the most
# important predictor, and this is true for all four models.
# BMI comes next (through its missing values), then glucose.
# Shuffling the other variables changes the AUC very little.
write.csv(importance, "results/permutation_importance.csv", row.names = FALSE)

# Figure 9: odds ratios and permutation importance
or_plot_data <- odds_ratios[odds_ratios$term != "(Intercept)", ]
or_plot_data <- or_plot_data[order(or_plot_data$or), ]

p1 <- ggplot(or_plot_data, aes(x = or, y = factor(term, term))) +
  geom_vline(xintercept = 1, linetype = 2, colour = GREY) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0.25, colour = INK2) +
  geom_point(aes(colour = beta != 0), size = 2.4) +
  scale_colour_manual(values = c(`TRUE` = BLUE, `FALSE` = GREY), guide = "none") +
  scale_x_log10() +
  labs(x = "Odds ratio (log scale), bootstrap 95% interval", y = NULL,
       title = "Elastic net logistic: odds ratios", caption = "Grey points: coefficient shrunk to exactly zero")

final_imp <- subset(importance, model == final_model)
var_order <- final_imp$variable[order(final_imp$drop)]

p2 <- ggplot(importance, aes(x = drop, y = factor(variable, var_order), fill = model)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  scale_fill_manual(values = MODEL_COLS, name = NULL) +
  labs(x = "Drop in test AUC when the predictor is permuted", y = NULL, title = "Permutation importance (30 repeats)") +
  theme(legend.position = "bottom", legend.text = element_text(size = 7)) +
  guides(fill = guide_legend(nrow = 2))

ggsave("figures/fig10_importance.png", p1 + p2, width = 12.5, height = 5, dpi = 200)

# Partial dependence: average risk as age or glucose changes

set.seed(3)
sample_patients <- train_data[sample(nrow(train_data), 1500), ]
partial <- data.frame()

for (v in c("age", "avg_glucose_level")) {
  if (v == "age") grid <- seq(5, 82, by = 3) else grid <- seq(56, 260, by = 8)
  for (m in MODELS) {
    risk <- c()
    for (i in 1:length(grid)) {
      changed <- sample_patients
      changed[[v]] <- grid[i]
      risk[i] <- mean(get_prob(m, changed))
    }
    partial <- rbind(partial, data.frame(variable = v, model = m, x = grid, risk = risk))
  }
}
write.csv(partial, "results/partial_dependence.csv", row.names = FALSE)

partial$variable <- ifelse(partial$variable == "age", "Age (years)", "Average glucose (mg/dL)")

p3 <- ggplot(partial, aes(x = x, y = risk, colour = model)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~variable, scales = "free_x") +
  scale_colour_manual(values = MODEL_COLS, name = NULL) +
  scale_y_continuous(labels = percent) +
  labs(x = NULL, y = "Average predicted stroke risk", title = "Partial dependence") +
  theme(legend.position = "bottom")

# Learning curve

fractions <- c(0.1, 0.2, 0.35, 0.5, 0.7, 0.85, 1)
curve_rows <- data.frame()

for (f in fractions) {
  for (k in 1:5) {
    set.seed(k * 10)
    rows   <- which(fold != k)
    rows0  <- rows[y[rows] == 0]
    rows1  <- rows[y[rows] == 1]
    chosen <- c(sample(rows0, max(5, round(f * length(rows0)))),
                sample(rows1, max(5, round(f * length(rows1)))))

    recipe_f <- fit_preprocessor(train_data[chosen, ])
    X_a <- apply_preprocessor(recipe_f, train_data[chosen, ])
    X_b <- apply_preprocessor(recipe_f, train_data[fold == k, ])
    fit <- glmnet(X_a, y[chosen], family = "binomial", alpha = best_lr$alpha, lambda = lambda_path)

    curve_rows <- rbind(curve_rows, data.frame(
      frac  = f, n = length(chosen),
      train = fast_auc(y[chosen], predict(fit, X_a, s = lr_lambda)),
      valid = fast_auc(y[fold == k], predict(fit, X_b, s = lr_lambda))))
  }
}

learning_curve <- data.frame()
for (f in fractions) {
  one <- curve_rows[curve_rows$frac == f, ]
  learning_curve <- rbind(learning_curve, data.frame(frac = f, n = round(mean(one$n)),
                                                     train_m = mean(one$train), valid_m = mean(one$valid),
                                                     valid_s = sd(one$valid) / sqrt(5)))
}
learning_curve
write.csv(learning_curve, "results/learning_curve.csv", row.names = FALSE)

#Interpretation - LEARNING CURVE
# Training and cross validated AUC meet at about 0.85 once we have about 2,000
# patients. More patients of the same kind would not help much (high bias, low
# variance). Better information, like cholesterol or blood pressure readings, would.

p4 <- ggplot(learning_curve, aes(x = n)) +
  geom_ribbon(aes(ymin = valid_m - valid_s, ymax = valid_m + valid_s), fill = BLUE, alpha = 0.15) +
  geom_line(aes(y = train_m, colour = "Training")) +
  geom_line(aes(y = valid_m, colour = "Cross validated")) +
  geom_point(aes(y = valid_m), colour = BLUE, size = 1.5) +
  scale_colour_manual(values = c("Training" = GREY, "Cross validated" = BLUE), name = NULL) +
  labs(x = "Training observations", y = "AUC", title = "Learning curve (final model)") +
  theme(legend.position = "bottom")

ggsave("figures/fig11_pdp_learning.png", p3 + p4 + plot_layout(widths = c(2, 1)), width = 12.5, height = 4.2, dpi = 200)

#  Save the fitted models and a summary for the report 

pu <- plogis(get_score("Elastic net logistic", X_test))       # logistic risks BEFORE correction

saveRDS(list(oof_slope_uncal = unname(oof_slope_uncal),
             test_uncal_lr = c(brier = mean((pu - y_test)^2),
                               slope = unname(coef(glm(y_test ~ qlogis(pu), family = binomial))[2])),
             prep = recipe, lr = lr_model, lr_s = lr_lambda, svm = svm_model, dnn = dnn_model,
             dnn_over_last = tail(dnn_overfit$history, 1), gbm = gbm_model, gbm_trees = best_gbm$n_trees,
             platt = platt, thr = thresholds, final_model = final_model, test_prob = test_prob, cutoff = cutoff),
        "results/final_fits.rds")

best_by_kernel <- data.frame()
for (kn in sort(unique(svm_grid$kernel))) {
  rows <- svm_grid[svm_grid$kernel == kn, ]
  best_by_kernel <- rbind(best_by_kernel, rows[which.max(rows$cv_auc), ])
}
best_by_alpha <- data.frame()
for (a in alphas) {
  rows <- lr_grid[lr_grid$alpha == a, ]
  best_by_alpha <- rbind(best_by_alpha, rows[which.max(rows$cv_auc), ])
}

write_json(list(
  final_model = final_model, cutoff = cutoff, thresholds = as.list(thresholds),
  dnn_best_epoch = dnn_model$best_epoch,
  dnn_over_final = as.list(tail(dnn_overfit$history, 1)),
  dnn_reg_at_best = as.list(dnn_model$history[dnn_model$best_epoch, ]),
  svm_nsv = svm_model$tot.nSV, svm_nsv_by_class = svm_model$nSV,
  svm_kernel = best_svm$kernel, svm_cost = best_svm$cost, svm_bounded = svm_bounded,
  svm_free = svm_model$tot.nSV - svm_bounded, svm_margin_width = 2 / sqrt(sum(svm_w^2)),
  svm_w = as.list(setNames(svm_w, colnames(X_train))), svm_rho = svm_model$rho,
  svm_best_by_kernel = best_by_kernel,
  lr_nonzero = sum(coef(lr_model, s = lr_lambda)[-1] != 0),
  lr_vars = rownames(coef(lr_model, s = lr_lambda))[as.vector(coef(lr_model, s = lr_lambda)) != 0],
  alpha_best_by_alpha = best_by_alpha),
  "results/final_summary.json", auto_unbox = TRUE, pretty = TRUE, digits = 6)


# SAVE THE FINAL MODEL FOR THE APP
# The model is saved TOGETHER with its cleaning recipe, so a new
# patient is cleaned exactly like the training patients.

final <- list(
  name             = final_model,
  created          = as.character(Sys.time()),
  r_version        = R.version.string,
  glmnet_version   = as.character(packageVersion("glmnet")),
  preprocessor     = recipe,                              # the cleaning recipe
  model            = lr_model,                            # the elastic net
  lambda           = lr_lambda,
  platt            = platt[["Elastic net logistic"]],     # probability correction
  threshold        = unname(thresholds["Elastic net logistic"]),
  boot_coefs       = boot_coefs,                          # 500 bootstrap versions, for the 95% range
  train_prevalence = mean(y_train),
  test_metrics     = test_results[test_results$model == "Elastic net logistic", ]
)
saveRDS(final, "models/final_model.rds")

# Predict the stroke risk of new patients using ONLY the saved object
predict_stroke <- function(obj, newdata, level = 0.95) {
  X  <- apply_preprocessor(obj$preprocessor, newdata)
  lp <- as.vector(predict(obj$model, X, s = obj$lambda, type = "link"))
  p  <- apply_platt(obj$platt, lp)                                  # the risk
  lp_boot <- cbind(1, X) %*% obj$boot_coefs                         # the 500 bootstrap versions
  q  <- apply(apply_platt(obj$platt, lp_boot), 1, quantile, c((1 - level) / 2, 1 - (1 - level) / 2))
  data.frame(risk = p, lower = q[1, ], upper = q[2, ], flag = p >= obj$threshold)
}

# Check: reload the saved model and score the test set
reloaded <- readRDS("models/final_model.rds")
check    <- predict_stroke(reloaded, test_data)
fast_auc(test_data$stroke, check$risk)        # should be 0.877, the same as before

#Interpretation - SAVED MODEL CHECK
# The model reloaded from the file gives exactly the same test AUC (0.877),
# so the saved model and its cleaning recipe work correctly together.

# Example: one new patient
new_patient <- data.frame(age = 67, gender = "Male", hypertension = 0, heart_disease = 1,
                          ever_married = "Yes", work_type = "Private", Residence_type = "Urban",
                          avg_glucose_level = 228.7, bmi = 36.6, smoking_status = "formerly smoked")
predict_stroke(reloaded, new_patient)         # risk 14.0%, with its 95% range

#Interpretation - NEW PATIENT
# This 67 year old man with heart disease and high glucose has a predicted risk of 14.0% (95% range 8.4% to 26.1%). That is above the 4.6% cut off, so he is
# flagged for referral. His risk is about 2.9 times the average of 4.9%.

