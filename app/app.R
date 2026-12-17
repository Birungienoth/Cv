# ===============================================================
# STROKE RISK SCREENING APP (Section 5)
# Birungi Enoth (2025/HD06/21991U) and Stephen Mawejje (2025/HD06/22015U)
# Type in a patient's details and get their stroke risk, a 95% range
# and a referral flag. The second tab scores the held out test patients.
#
# Run on your computer:   shiny::runApp("app")
# Put it online:          see the deploy steps in README.md
# ===============================================================

# Packages: install them once from the R console, NOT here, because the
# hosting server reads this file every time the app starts:
# install.packages(c("shiny", "bslib", "glmnet", "e1071", "gbm"))

# Load packages
library(shiny)
library(bslib)
library(glmnet)
library(e1071)
library(gbm)

# Load the saved models and the held out test patients
M <- readRDS("model/model_bundle.rds")
heldout <- read.csv("heldout_test_patients.csv", stringsAsFactors = FALSE)


# ---------------------------------------------------------------
# Tools the app needs (the same as in stroke_analysis.R)
# ---------------------------------------------------------------

CATEGORICAL <- c("gender", "ever_married", "work_type", "Residence_type", "smoking_status")
FEATURES    <- c("age", "avg_glucose_level", "bmi", "hypertension", "heart_disease", CATEGORICAL)

# Clean a patient using the SAVED recipe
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

# AUC
fast_auc <- function(y, score) {
  r  <- rank(score)
  n1 <- sum(y == 1)
  n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Probability correction (Platt)
apply_platt <- function(ab, score) {
  plogis(ab[1] + ab[2] * score)
}

# Neural network score (no dropout when predicting)
mlp_logit <- function(params, X) {
  h <- X
  for (l in 1:length(params)) {
    z <- sweep(h %*% params[[l]]$W, 2, params[[l]]$b, "+")
    if (l < length(params)) h <- pmax(z, 0)
  }
  as.vector(z)
}

svm_dv <- function(m, X) { d <- attr(predict(m, X, decision.values = TRUE), "decision.values")
  if (colnames(d)[1] == "0/1") -d[, 1] else d[, 1] }

score_all <- function(df) {
  X <- apply_preprocessor(M$preprocessor, df)
  pl <- M$platt[["Elastic net logistic"]]          # recalibration learned on OOF training predictions
  lr <- apply_platt(pl, as.vector(predict(M$model, X, s = M$lambda, type = "link")))
  boot <- apply_platt(pl, cbind(1, X) %*% M$boot_coefs)
  data.frame(
    risk  = lr,
    lower = apply(boot, 1, quantile, 0.025),
    upper = apply(boot, 1, quantile, 0.975),
    svm   = apply_platt(M$platt[["Support vector machine"]], svm_dv(M$svm, X)),
    dnn   = apply_platt(M$platt[["Deep neural network"]], mlp_logit(M$dnn, X)),
    gbm   = apply_platt(M$platt[["Gradient boosting"]], predict(M$gbm, X, n.trees = M$gbm_trees)))
}

# contribution of each term to the log odds (relative to an average patient)
contributions <- function(df) {
  X <- apply_preprocessor(M$preprocessor, df)
  b <- as.matrix(coef(M$model, s = M$lambda))[-1, 1]
  ref <- c(age = 0, log_glucose = 0, bmi = 0)   # standardised mean
  x <- X[1, names(b)]; x[names(ref)] <- x[names(ref)] - ref
  slope <- M$platt[["Elastic net logistic"]][2]   # recalibrated log odds scale
  data.frame(term = names(b), contrib = slope * b * x)[b != 0, ]
}

pct <- function(p, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * p)
thr <- M$threshold; prev <- M$train_prevalence

ui <- page_navbar(
  title = "Stroke risk screening",
  theme = bs_theme(version = 5, primary = "#257de0", base_font = font_collection("system-ui", "sans-serif")),
  nav_panel("Predict",
    layout_sidebar(
      sidebar = sidebar(width = 320,
        numericInput("age", "Age (years)", 67, min = 0, max = 110, step = 1),
        radioButtons("gender", "Sex", c("Female", "Male"), "Male", inline = TRUE),
        radioButtons("hypertension", "Hypertension", c("No" = 0, "Yes" = 1), 0, inline = TRUE),
        radioButtons("heart_disease", "Heart disease", c("No" = 0, "Yes" = 1), 1, inline = TRUE),
        numericInput("glucose", "Average glucose level (mg/dL)", 228.7, min = 40, max = 400),
        checkboxInput("bmi_unknown", "BMI not recorded", FALSE),
        conditionalPanel("!input.bmi_unknown", numericInput("bmi", "BMI (kg/m²)", 36.6, min = 10, max = 100)),
        radioButtons("ever_married", "Ever married", c("No", "Yes"), "Yes", inline = TRUE),
        selectInput("work_type", "Work type", c("Private" = "Private", "Self employed" = "Self-employed",
                    "Government job" = "Govt_job", "Child" = "children", "Never worked" = "Never_worked")),
        radioButtons("Residence_type", "Residence", c("Urban", "Rural"), "Urban", inline = TRUE),
        selectInput("smoking_status", "Smoking status", c("Never smoked" = "never smoked",
                    "Formerly smoked" = "formerly smoked", "Smokes" = "smokes", "Unknown" = "Unknown"),
                    "formerly smoked"),
        actionButton("go", "Predict stroke risk", class = "btn-primary")
      ),
      uiOutput("validation"),
      layout_columns(col_widths = c(5, 7),
        card(card_header("Final model: elastic net logistic regression"), uiOutput("headline")),
        card(card_header("All four fitted models"), plotOutput("models_plot", height = "230px"))),
      card(card_header("What drives this prediction (contribution to log odds vs an average patient)"),
           plotOutput("contrib_plot", height = "300px")),
      p(class = "text-muted small", "For education and research only. Not a diagnostic tool. Probabilities are estimated
        from the Kaggle stroke prediction dataset (5,110 records) and may not transfer to other populations.")
    )),
  nav_panel("Held out patients",
    p("These patients were set aside before any model was fitted or tuned. Pick rows to score them, or upload a CSV with the same columns."),
    layout_columns(col_widths = c(4, 8),
      card(fileInput("upload", "Upload CSV (optional)", accept = ".csv"),
           numericInput("nshow", "Number of held out patients to score", 25, 5, nrow(heldout)),
           checkboxInput("strokes_first", "Show stroke cases first", TRUE),
           uiOutput("batch_summary")),
      card(tableOutput("batch_table")))),
  nav_panel("About the model",
    card(card_header("Held out test performance"), tableOutput("metrics")),
    card(card_body(
      p("Response: stroke (yes/no). Predictors: age, sex, hypertension, heart disease, ever married, work type,
        residence, average glucose, BMI and smoking status."),
      p(sprintf("Screening flag: risk at or above %s, a threshold chosen on cross validated training predictions to
        detect about 80%% of strokes. Average risk in the training data: %s.", pct(thr), pct(prev))),
      p("The interval is the 2.5th to 97.5th percentile of the risk recomputed with 500 bootstrap refits of the
        model, so it reflects uncertainty in the estimated coefficients.")))))

server <- function(input, output, session) {
  patient <- eventReactive(input$go, {
    data.frame(age = input$age, gender = input$gender, hypertension = as.numeric(input$hypertension),
               heart_disease = as.numeric(input$heart_disease), ever_married = input$ever_married,
               work_type = input$work_type, Residence_type = input$Residence_type,
               avg_glucose_level = input$glucose, bmi = if (isTRUE(input$bmi_unknown)) NA else input$bmi,
               smoking_status = input$smoking_status, stringsAsFactors = FALSE)
  }, ignoreNULL = FALSE)

  problems <- reactive({
    d <- patient(); msg <- c()
    if (is.na(d$age) || d$age < 0 || d$age > 110) msg <- c(msg, "Age must be between 0 and 110.")
    if (is.na(d$avg_glucose_level) || d$avg_glucose_level <= 0) msg <- c(msg, "Glucose must be a positive number.")
    if (!is.na(d$age) && d$age < 18 && d$work_type != "children" && d$ever_married == "Yes")
      msg <- c(msg, "Check inputs: a child recorded as married.")
    if (!is.na(d$avg_glucose_level) && (d$avg_glucose_level < 55 || d$avg_glucose_level > 272))
      msg <- c(msg, "Glucose is outside the training range (55 to 272); the prediction is an extrapolation.")
    msg
  })
  output$validation <- renderUI({ m <- problems(); if (length(m)) div(class = "alert alert-warning", HTML(paste(m, collapse = "<br>"))) })
  pred <- reactive({ d <- patient(); req(!is.na(d$age), !is.na(d$avg_glucose_level), d$avg_glucose_level > 0); score_all(d) })

  output$headline <- renderUI({
    r <- pred(); flag <- r$risk >= thr
    tagList(
      h1(pct(r$risk), style = sprintf("color:%s;margin-bottom:0", if (flag) "#c4400c" else "#257de0")),
      p(sprintf("95%% interval: %s to %s", pct(r$lower), pct(r$upper)), class = "text-muted"),
      p(sprintf("%.1f times the average risk (%s).", r$risk / prev, pct(prev))),
      div(class = if (flag) "alert alert-danger" else "alert alert-success",
          if (flag) sprintf("Above the screening threshold (%s): refer for clinical stroke risk assessment.", pct(thr))
          else sprintf("Below the screening threshold (%s).", pct(thr))))
  })
  output$models_plot <- renderPlot({
    r <- pred(); v <- c(`Elastic net logistic` = r$risk, `Support vector machine` = r$svm, `Deep neural network` = r$dnn, `Gradient boosting` = r$gbm)
    par(mar = c(4, 11, 1, 3), las = 1)
    b <- barplot(rev(v), horiz = TRUE, col = rev(c("#257de0", "#f47230", "#00b894", "#f2a600")), border = NA,
                 xlim = c(0, max(1.15 * max(v), thr * 1.3)), xlab = "Predicted probability of stroke")
    abline(v = thr, lty = 2, col = "#666666"); text(rev(v), b, pct(rev(v)), pos = 4, cex = .9)
  })
  output$contrib_plot <- renderPlot({
    cdf <- contributions(patient()); cdf <- cdf[order(cdf$contrib), ]
    par(mar = c(4, 16, 1, 2), las = 1)
    barplot(cdf$contrib, names.arg = gsub("_", " ", cdf$term), horiz = TRUE, border = NA,
            col = ifelse(cdf$contrib > 0, "#f47230", "#257de0"), xlab = "Change in log odds of stroke")
    abline(v = 0, col = "#666666")
  })

  batch <- reactive({
    d <- if (!is.null(input$upload)) read.csv(input$upload$datapath, stringsAsFactors = FALSE) else {
      h <- heldout; if (isTRUE(input$strokes_first)) h <- h[order(-h$stroke), ]; head(h, input$nshow) }
    need <- setdiff(FEATURES, names(d))
    validate(need(length(need) == 0, paste("Missing columns:", paste(need, collapse = ", "))))
    cbind(d, score_all(d))
  })
  output$batch_table <- renderTable({
    b <- batch()
    out <- data.frame(Age = sprintf("%.0f", b$age), Sex = b$gender, HTN = ifelse(b$hypertension == 1, "yes", "no"),
      `Heart dis.` = ifelse(b$heart_disease == 1, "yes", "no"), Glucose = sprintf("%.0f", b$avg_glucose_level),
      BMI = ifelse(is.na(b$bmi), "missing", sprintf("%.1f", b$bmi)), Risk = pct(b$risk),
      `95% interval` = sprintf("%.1f to %.1f%%", 100 * b$lower, 100 * b$upper),
      Flag = ifelse(b$risk >= thr, "REFER", ""), check.names = FALSE)
    if ("stroke" %in% names(b)) out$`Actual stroke` <- ifelse(b$stroke == 1, "yes", "no")
    out
  }, striped = TRUE, spacing = "xs", align = "l")
  output$batch_summary <- renderUI({
    b <- batch(); if (!"stroke" %in% names(b)) return(NULL)
    all_h <- cbind(heldout, risk = score_all(heldout)$risk)
    tagList(h6("Whole held out test set"),
      p(sprintf("%d patients, %d strokes. AUC %.3f. Flagged %d of %d strokes (sensitivity %s); specificity %s.",
        nrow(all_h), sum(all_h$stroke), fast_auc(all_h$stroke, all_h$risk),
        sum(all_h$risk >= thr & all_h$stroke == 1), sum(all_h$stroke),
        pct(mean(all_h$risk[all_h$stroke == 1] >= thr)), pct(mean(all_h$risk[all_h$stroke == 0] < thr)))))
  })
  output$metrics <- renderTable({
    r <- M$test_results
    data.frame(Model = r$model, AUC = sprintf("%.3f (%.3f to %.3f)", r$auc, r$auc_lo, r$auc_hi),
               `Avg precision` = sprintf("%.3f", r$ap), Brier = sprintf("%.4f", r$brier),
               Sensitivity = pct(r$sensitivity), Specificity = pct(r$specificity), check.names = FALSE)
  })
}
shinyApp(ui, server)
