# Run from the project root with Rscript --vanilla "report new/reproduce.R".
# Add --pdf to rebuild the report PDFs and the NeurIPS LaTeX archive.
# An optional positional argument identifies a different project data root.

args <- commandArgs(trailingOnly = TRUE)
build_pdf <- "--pdf" %in% args
args <- args[args != "--pdf"]
if (length(args) > 1L || any(startsWith(args, "--"))) {
  stop('Usage: Rscript --vanilla "report new/reproduce.R" [--pdf] [project-root]',
       call. = FALSE)
}

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- gsub("~+~", " ", sub("^--file=", "", script_arg), fixed = TRUE)
report_dir <- dirname(normalizePath(script_path, mustWork = TRUE))
project_root <- if (length(args)) normalizePath(args[[1]]) else dirname(report_dir)
data_dir <- file.path(project_root, "data")
neurips_dir <- file.path(report_dir, "neurips")
legacy_tex <- file.path(report_dir, "main.tex")
neurips_tex <- file.path(neurips_dir, "main.tex")
include_legacy <- file.exists(legacy_tex)
tex_paths <- c(if (include_legacy) legacy_tex, neurips_tex)
result_start <- "%% BEGIN GENERATED RESULTS"
result_end <- "%% END GENERATED RESULTS"
tex_templates <- lapply(tex_paths, function(path) {
  if (!file.exists(path)) stop("Missing report template: ", path, call. = FALSE)
  lines <- readLines(path, encoding = "UTF-8")
  begin <- which(lines == result_start)
  end <- which(lines == result_end)
  if (length(begin) != 1L || length(end) != 1L || begin >= end) {
    stop("Expected one generated results block in ", path, call. = FALSE)
  }
  list(before = lines[seq_len(begin)], after = lines[end:length(lines)])
})

required_packages <- c("ggplot2", "car", "multcomp")
missing_packages <- required_packages[!vapply(
  required_packages, requireNamespace, logical(1), quietly = TRUE
)]
if (length(missing_packages)) {
  stop("Install the required R packages: ", paste(missing_packages, collapse = ", "),
       call. = FALSE)
}
if (build_pdf) {
  latexmk <- unname(Sys.which("latexmk"))
  zip_command <- Sys.getenv("R_ZIPCMD", "zip")
  if (!nzchar(latexmk) || !nzchar(Sys.which("pdflatex")) ||
      !nzchar(Sys.which(zip_command))) {
    stop("--pdf requires latexmk, pdfLaTeX, and zip.", call. = FALSE)
  }
  if (!file.exists(file.path(neurips_dir, "neurips_2026.sty"))) {
    stop("Missing neurips_2026.sty in ", neurips_dir, call. = FALSE)
  }
}

# Build all outputs in the R session's temporary directory before publishing.
build_dir <- tempfile("mpg-reproduction-")
figure_dir <- file.path(build_dir, "figures")
neurips_build_dir <- file.path(build_dir, "neurips")
neurips_figure_dir <- file.path(neurips_build_dir, "figures")
dir.create(figure_dir, recursive = TRUE)
dir.create(neurips_figure_dir, recursive = TRUE)

library(ggplot2)
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
options(contrasts = c("contr.treatment", "contr.poly"), OutDec = ".")

save_figure <- function(name, width, height, code) {
  pdf(file.path(figure_dir, paste0(name, ".pdf")), width = width, height = height)
  on.exit(dev.off())
  plot <- force(code)
  if (inherits(plot, "ggplot")) print(plot)
}

# 1. Rebuild the chronological split from the raw source.

raw_path <- file.path(data_dir, "auto-mpg.data")
if (!file.exists(raw_path)) stop("Missing raw data: ", raw_path, call. = FALSE)
mpg_raw <- read.table(
  raw_path,
  header = FALSE,
  na.strings = "?",
  quote = "\"",
  comment.char = "",
  col.names = c(
    "mpg", "cylinders", "displacement", "horsepower", "weight",
    "acceleration", "model_year", "origin", "car_name"
  )
)

mpg_clean <- mpg_raw[!is.na(mpg_raw$horsepower), ]
mpg_clean$model_year <- 1900 + mpg_clean$model_year
mpg_clean$origin <- factor(
  mpg_clean$origin,
  levels = c(1, 2, 3),
  labels = c("USA", "Europe", "Japan")
)

train <- subset(mpg_clean, model_year <= 1979)
test <- subset(mpg_clean, model_year >= 1980)

stopifnot(
  nrow(train) + nrow(test) == nrow(mpg_clean),
  max(train$model_year) < min(test$model_year)
)

split_paths <- file.path(data_dir, c("mpg_train.csv", "mpg_test.csv"))
splits <- list(train, test)
missing_splits <- !file.exists(split_paths)
for (i in which(!missing_splits)) {
  rebuilt <- transform(splits[[i]], origin = as.character(origin))
  rownames(rebuilt) <- NULL
  comparison <- all.equal(rebuilt, read.csv(split_paths[i]))
  if (!isTRUE(comparison)) {
    stop("Rebuilt split differs from ", split_paths[i], ": ",
         paste(comparison, collapse = "; "), call. = FALSE)
  }
}

# 2. Explore training observations. Save all figures from the source data.

origin_colors <- c(
  USA = "#315D86",
  Europe = "#B8572C",
  Japan = "#00796B"
)

paper_theme <- theme_minimal(base_size = 11) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(
      face = "bold", color = "#173449"
    )
  )

numeric_variables <- c(
  "mpg", "cylinders", "displacement", "horsepower", "weight",
  "acceleration", "model_year"
)

summary_by_variable <- t(sapply(train[numeric_variables], function(x) {
  c(Mean = mean(x), SD = sd(x), Median = median(x), Min = min(x), Max = max(x))
}))

summary_by_origin <- t(sapply(split(train, train$origin), function(cars) {
  c(
    N = nrow(cars),
    Percent = 100 * nrow(cars) / nrow(train),
    `Mean MPG` = mean(cars$mpg),
    `SD of MPG` = sd(cars$mpg),
    `Mean weight` = mean(cars$weight),
    `Mean horsepower` = mean(cars$horsepower)
  )
}))
upper_japan <- max(train$weight[train$origin == "Japan"])
above_japan <- sum(train$origin == "USA" & train$weight > upper_japan)

save_figure("2.2.1-mpg-origin", 4, 2.85, {
  ggplot(train, aes(x = origin, y = mpg, fill = origin)) +
    geom_boxplot() +
    scale_fill_manual(values = origin_colors, guide = "none") +
    labs(x = "Origin", y = "MPG", fill = "Origin") +
    paper_theme
})

save_figure("2.2.2-mpg-weight-facets", 8, 2.6, {
  ggplot(train, aes(x = weight, y = mpg, color = horsepower)) +
    geom_point(alpha = 0.7, size = 2) +
    facet_wrap(~ origin) +
    scale_color_viridis_c() +
    labs(
      x = "Weight (lbs)", y = "MPG", color = "Horsepower"
    ) +
    paper_theme
})

save_figure("2.2.3-mpg-weight", 8, 3.1, {
  plot_weight <- ggplot(train, aes(x = weight, y = mpg)) +
    geom_point(aes(color = origin, size = horsepower), alpha = 0.6) +
    geom_smooth(
      aes(linetype = "Linear"), method = "lm", formula = y ~ x,
      se = FALSE, color = "gray40"
    ) +
    geom_smooth(
      aes(linetype = "LOESS"), method = "loess", formula = y ~ x,
      se = FALSE, color = "black"
    ) +
    scale_linetype_manual(values = c(Linear = "dashed", LOESS = "solid")) +
    labs(
      x = "Weight (lb)", y = "MPG",
      color = "Origin", size = "Horsepower", linetype = "Fit"
    ) +
    scale_color_manual(values = origin_colors) +
    guides(
      color = guide_legend(order = 1, nrow = 1, override.aes = list(size = 2.8)),
      size = guide_legend(order = 2, nrow = 1),
      linetype = guide_legend(order = 3, nrow = 1)
    ) +
    paper_theme +
    theme(
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.box.spacing = grid::unit(2, "mm"),
      legend.spacing.x = grid::unit(2, "mm"),
      legend.margin = margin(0, 0, 0, 0)
    )
  plot_weight
})

save_figure("2.2.4-weight-overlap", 8, 1.85, {
  plot_overlap <- ggplot(train, aes(weight, origin, color = origin)) +
    geom_vline(xintercept = upper_japan, linetype = "dashed", color = "#5F7583") +
    geom_point(position = position_jitter(width = 0, height = 0.23, seed = 5205),
               alpha = 0.65, size = 1.9) +
    scale_color_manual(values = origin_colors, guide = "none") +
    scale_y_discrete(limits = rev(levels(train$origin))) +
    labs(x = "Weight (lb)", y = NULL) +
    paper_theme
  plot_overlap
})

avg_mpg <- aggregate(mpg ~ model_year + origin, data = train, FUN = mean)

save_figure("2.3.1-mpg-model-year", 5.6, 3.15, {
  ggplot(avg_mpg, aes(x = model_year, y = mpg, color = origin)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2.5) +
    scale_x_continuous(breaks = seq(1970, 1979, by = 2)) +
    scale_color_manual(values = origin_colors) +
    labs(
      title = NULL,
      x = "Model year", y = "Average MPG", color = "Origin"
    ) +
    paper_theme + theme(legend.position = "bottom")
})

correlation_matrix <- cor(train[numeric_variables])

save_figure("2.4.1-correlation-heatmap", 5.6, 4, {
  correlations <- as.data.frame(as.table(correlation_matrix))
  names(correlations) <- c("variable_x", "variable_y", "correlation")
  correlations$variable_x <- factor(correlations$variable_x, levels = numeric_variables)
  correlations$variable_y <- factor(correlations$variable_y, levels = rev(numeric_variables))

  ggplot(correlations, aes(x = variable_x, y = variable_y, fill = correlation)) +
    geom_tile(color = "white", linewidth = 0.5) +
    geom_text(aes(label = sprintf("%.2f", correlation)), size = 3.1) +
    scale_fill_gradient2(
      low = "#3B4CC0", mid = "white", high = "#B40426", midpoint = 0, limits = c(-1, 1)
    ) +
    labs(title = NULL, x = NULL, y = NULL, fill = "Correlation") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank()) +
    coord_fixed()
})

fit_mpg <- lm(
  mpg ~ cylinders + displacement + horsepower + weight +
    acceleration + model_year + origin,
  data = train
)
fit_log_mpg <- update(fit_mpg, log(mpg) ~ .)

scale_location <- function(fit, label) {
  data.frame(
    response = factor(label, levels = c("Original MPG", "Log MPG")),
    fitted_value = fitted(fit),
    spread = sqrt(abs(rstandard(fit)))
  )
}

residual_spread <- rbind(
  scale_location(fit_mpg, "Original MPG"),
  scale_location(fit_log_mpg, "Log MPG")
)

save_figure("2.5.1-mpg-response-spread", 8, 2.55, {
  ggplot(residual_spread, aes(x = fitted_value, y = spread)) +
    geom_point(alpha = 0.45) +
    geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "#A53437") +
    facet_wrap(~ response, scales = "free_x") +
    labs(
      x = "Fitted value (model scale)",
      y = "Sqrt. absolute std. residual"
    ) +
    paper_theme
})

# 3. Refit the AIC searches and cross-validation from the original analysis.
model <- fit_mpg

intercept_model <- lm(mpg ~ 1, data = train)
aic_scope <- list(lower = formula(intercept_model), upper = formula(model))

aic_models <- list(
  Forward = step(intercept_model, scope = aic_scope, direction = "forward", trace = 0),
  Backward = step(model, scope = aic_scope, direction = "backward", trace = 0),
  Stepwise = step(intercept_model, scope = aic_scope, direction = "both", trace = 0)
)

stopifnot(all(vapply(aic_models, function(fit) {
  setequal(attr(terms(fit), "term.labels"), c("weight", "model_year", "origin"))
}, logical(1))))

full_vif <- car::vif(model)

full_formula <- formula(model)

refinement_formulas <- function(reduced_formula) {
  full_quadratic <- update(full_formula, . ~ . + I(((weight - 3000) / 1000)^2))
  reduced_quadratic <- update(
    reduced_formula, . ~ . + weight + I(((weight - 3000) / 1000)^2)
  )

  list(
    "Full linear" = full_formula,
    "Reduced linear" = reduced_formula,
    "Full with log weight" = update(full_formula, . ~ . - weight + log(weight)),
    "Full with log horsepower" = update(
      full_formula, . ~ . - horsepower + log(horsepower)
    ),
    "Full with quadratic weight" = full_quadratic,
    "Reduced with quadratic weight" = reduced_quadratic,
    "Full log MPG" = update(full_formula, log(mpg) ~ .),
    "Full log MPG + quadratic" = update(full_quadratic, log(mpg) ~ .),
    "Reduced log MPG + quadratic" = update(reduced_quadratic, log(mpg) ~ .),
    "Full log MPG + quadratic + interaction" = update(
      full_quadratic, log(mpg) ~ . + weight:origin
    ),
    "Reduced log MPG + quadratic + interaction" = update(
      reduced_quadratic, log(mpg) ~ . + origin + weight:origin
    )
  )
}

predict_mpg <- function(fit, newdata) {
  prediction <- predict(fit, newdata = newdata)
  if (identical(formula(fit)[[2L]], quote(log(mpg)))) {
    prediction <- exp(prediction) * mean(exp(residuals(fit)))
  }
  prediction
}

candidate_formulas <- refinement_formulas(formula(aic_models$Stepwise))
candidate_fits <- lapply(candidate_formulas, function(specification) {
  lm(specification, data = train)
})

set.seed(5205)
fold_id <- sample(rep(seq_len(10L), length.out = nrow(train)))
cv_predictions <- matrix(
  NA_real_, nrow = nrow(train), ncol = length(candidate_formulas),
  dimnames = list(NULL, names(candidate_formulas))
)

for (fold in seq_len(10L)) {
  held_out <- fold_id == fold
  fold_train <- train[!held_out, ]
  fold_validation <- train[held_out, ]
  fold_intercept <- lm(mpg ~ 1, data = fold_train)
  fold_reduced <- step(
    fold_intercept, scope = aic_scope, direction = "both", trace = 0
  )
  fold_formulas <- refinement_formulas(formula(fold_reduced))

  cv_predictions[held_out, ] <- vapply(fold_formulas, function(specification) {
    fold_fit <- lm(specification, data = fold_train)
    predict_mpg(fold_fit, newdata = fold_validation)
  }, numeric(nrow(fold_validation)))
}

cv_rmse <- sqrt(colMeans((train$mpg - cv_predictions)^2))

plot_diagnostics <- function(fit) {
  old_par <- par(mfrow = c(2, 2), mar = c(3.2, 3.2, 1.6, 0.6),
                 mgp = c(1.9, 0.6, 0), cex = 0.85)
  on.exit(par(old_par))
  plot(fit, which = c(1, 2, 3, 5))
}

save_figure("3.1.1-full-model-diagnostics", 7.4, 3.75, {
  plot_diagnostics(model)
})

save_figure("3.3.1-refinement-residuals", 8.5, 2.45, {
  plot_candidates <- c(
    "Full linear", "Reduced with quadratic weight", "Reduced log MPG + quadratic"
  )
  candidate_residuals <- do.call(rbind, lapply(plot_candidates, function(label) {
    fit <- candidate_fits[[label]]
    data.frame(
      candidate = factor(label, levels = plot_candidates),
      fitted_value = fitted(fit),
      standardized_residual = rstandard(fit)
    )
  }))

  plot_residuals <- ggplot(candidate_residuals, aes(x = fitted_value, y = standardized_residual)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +
    geom_point(alpha = 0.42, color = "#315D86") +
    geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "#A53437") +
    facet_wrap(~ candidate, scales = "free_x") +
    scale_x_continuous(n.breaks = 4) +
    labs(x = "Fitted value (model scale)", y = "Standardized residual") +
    paper_theme +
    theme(panel.spacing.x = grid::unit(1.2, "lines"))
  plot_residuals
})

final_candidate <- "Reduced log MPG + quadratic"
final_formula <- candidate_formulas[[final_candidate]]
final_model <- lm(final_formula, data = train)
final_summary <- summary(final_model)

# 4. Use the selected log model as the common full model for all F tests.

overall_f <- final_summary$fstatistic
overall_p <- pf(overall_f[1], overall_f[2], overall_f[3], lower.tail = FALSE)

reduced_feature_models <- list(
  Weight = update(final_model, . ~ . - weight - I(((weight - 3000) / 1000)^2)),
  `Model year` = update(final_model, . ~ . - model_year),
  Origin = update(final_model, . ~ . - origin)
)

reduced_rss <- vapply(reduced_feature_models, deviance, numeric(1))
partial_r2 <- (reduced_rss - deviance(final_model)) / reduced_rss
# Compare two weights at fixed year and origin on the fitted log scale.
weight_example <- data.frame(weight = c(2500, 3000), model_year = 1975, origin = "USA")
weight_drop_pct <- -100 * expm1(diff(predict(final_model, newdata = weight_example)))

feature_tests <- lapply(reduced_feature_models, anova, final_model)
origin_test <- feature_tests[["Origin"]]
origin_p <- origin_test[2, "Pr(>F)"]

# Tukey pairwise contrasts with a simultaneous multivariate-t adjustment.
# The sign convention is second factor level minus first (e.g. Europe - USA).
tukey_fit <- multcomp::glht(final_model, linfct = multcomp::mcp(origin = "Tukey"))
set.seed(5205)
tukey_ci <- confint(tukey_fit)$confint
set.seed(5205)
tukey_p <- summary(tukey_fit)$test$pvalues
tukey_percent <- 100 * expm1(tukey_ci)
origin_pairs <- combn(rownames(summary_by_origin), 2)
raw_means <- summary_by_origin[, "Mean MPG"]
raw_gaps <- raw_means[origin_pairs[2, ]] - raw_means[origin_pairs[1, ]]
heavy_example <- transform(weight_example, weight = weight + 1000)
heavy_drop <- -100 * expm1(diff(predict(final_model, newdata = heavy_example)))

# 5. Diagnose and assess sensitivity of the model used in Section 4.

save_figure("5.1.1-diagnostics", 7.4, 3.95, {
  plot_diagnostics(final_model)
})

vif_values <- car::vif(final_model)

fit_rows <- match(rownames(model.frame(final_model)), rownames(train))
influence <- data.frame(
  Case = rownames(model.frame(final_model)),
  Vehicle = train$car_name[fit_rows],
  `Cook distance` = cooks.distance(final_model),
  Leverage = hatvalues(final_model),
  check.names = FALSE,
  row.names = NULL
)

cook_cutoff <- 4 / nobs(final_model)
leverage_cutoff <- 2 * final_model$rank / nobs(final_model)
cook_flag <- influence$`Cook distance` > cook_cutoff
leverage_flag <- influence$Leverage > leverage_cutoff

most_influential <- which.max(influence$`Cook distance`)
sensitivity_model <- lm(formula(final_model), data = train[-fit_rows[most_influential], ])
mpg_change <- abs(predict_mpg(final_model, train) - predict_mpg(sensitivity_model, train))

origin_loo_p <- vapply(seq_len(nrow(train)), function(i) {
  remaining <- train[-i, ]
  without_origin <- update(reduced_feature_models$Origin, data = remaining)
  with_origin <- update(final_model, data = remaining)
  anova(without_origin, with_origin)[2, "Pr(>F)"]
}, numeric(1))

# 6. Validate the fixed specification on later vehicles.

test_pred <- predict_mpg(final_model, newdata = test)
test_error <- test$mpg - test_pred
test_mspr <- mean(test_error^2)
test_rmse <- sqrt(test_mspr)
baseline_rmse <- sqrt(mean((test$mpg - mean(train$mpg))^2))

# Use the log-scale prediction quantiles for individual vehicles.
log_pi <- predict(final_model, newdata = test, interval = "prediction", level = 0.95)
validation <- data.frame(
  year = factor(test$model_year), vehicle = test$car_name,
  actual = test$mpg, predicted = test_pred, error = test_error,
  lower = exp(log_pi[, "lwr"]), upper = exp(log_pi[, "upr"])
)
validation$covered <- with(validation, actual >= lower & actual <= upper)

year_groups <- split(validation, validation$year)
year_groups[["Overall"]] <- validation
validation_table <- do.call(rbind, lapply(year_groups, function(d) {
  mspr <- mean(d$error^2)
  data.frame(
    N = nrow(d), `Mean error` = mean(d$error), MSPR = mspr, RMSE = sqrt(mspr),
    MAE = mean(abs(d$error)), `MAPE (%)` = 100 * mean(abs(d$error) / d$actual),
    `Coverage (%)` = 100 * mean(d$covered), check.names = FALSE
  )
}))

train_mse_log <- deviance(final_model) / df.residual(final_model)
test_pred_log <- log_pi[, "fit"]
test_mspr_log <- mean((log(test$mpg) - test_pred_log)^2)

save_figure("6.3.1-observed-vs-predicted", 8, 2.65, {
  year_colors <- c("1980" = "#B74C27", "1981" = "#236A99", "1982" = "#11796F")
  plot_predictions <- ggplot(validation, aes(predicted, actual, color = year)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray35") +
    geom_point(size = 2, alpha = 0.85) +
    facet_wrap(~ year, nrow = 1) +
    coord_equal(xlim = c(15, 48), ylim = c(15, 48)) +
    scale_color_manual(values = year_colors, guide = "none") +
    labs(title = NULL, x = "Predicted MPG", y = "Observed MPG") +
    paper_theme +
    theme(panel.grid.minor = element_blank())
  plot_predictions
})

save_figure("6.4.1-errors-by-year", 8, 1.85, {
  ggplot(validation, aes(error, year, color = year)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "gray35") +
    geom_boxplot(width = 0.55, outlier.shape = NA, orientation = "y") +
    geom_point(position = position_jitter(width = 0, height = 0.17, seed = 5205),
               size = 1.8, alpha = 0.75) +
    scale_y_discrete(limits = rev(levels(validation$year))) +
    scale_color_manual(values = year_colors, guide = "none") +
    labs(title = NULL, x = "Observed minus predicted MPG", y = NULL) +
    theme_minimal()
})

cars_1980 <- year_groups[["1980"]]
share_1980 <- sum(cars_1980$error^2) / sum(test_error^2)
largest_1980 <- head(cars_1980[order(-abs(cars_1980$error)), ], 4)
share_largest <- sum(largest_1980$error^2) / sum(cars_1980$error^2)

save_figure("6.5.1-prediction-intervals", 8, 3.0, {
  validation$position <- ave(validation$predicted, validation$year,
                             FUN = function(x) rank(x, ties.method = "first"))
  ggplot(validation, aes(position, actual)) +
    geom_linerange(aes(ymin = lower, ymax = upper), color = "#9EB6CC", linewidth = 0.9) +
    geom_point(aes(color = covered, shape = covered), size = 2) +
    facet_wrap(~ year, nrow = 1, scales = "free_x") +
    scale_x_continuous(breaks = c(1, 10, 20, 30)) +
    scale_color_manual(NULL, values = c("FALSE" = "#B63C19", "TRUE" = "#184B70"),
                       labels = c("Outside interval", "Inside interval")) +
    scale_shape_manual(NULL, values = c("FALSE" = 17, "TRUE" = 16),
                       labels = c("Outside interval", "Inside interval")) +
    labs(x = "Vehicle rank by predicted MPG", y = "MPG") +
    theme_minimal() +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())
})

coverage_table <- do.call(rbind, lapply(year_groups, function(d) {
  data.frame(
    N = nrow(d), Inside = sum(d$covered), Below = sum(d$actual < d$lower),
    Above = sum(d$actual > d$upper), `Coverage (%)` = 100 * mean(d$covered),
    check.names = FALSE
  )
}))

# Use the same numerical results in each available report template.
results <- character()
define <- function(name, value) {
  results <<- c(results, paste0("\\newcommand{\\", name, "}{", value, "}"))
}
fmt <- function(x, digits = 2) formatC(x, digits = digits, format = "f")
pct <- function(x, digits = 1) paste0(fmt(x, digits), "\\%")
p_text <- function(x) {
  if (x < 0.001) "$<0.001$" else fmt(x, 3)
}
math_coef <- function(x) {
  short <- formatC(x, digits = 4, format = "g")
  scientific <- sub("e([-+])0*([0-9]+)$", "\\\\times10^{\\1\\2}", trimws(short))
  paste0("$", scientific, "$")
}
row <- function(...) paste(paste(..., sep = " & "), "\\\\")
define_rows <- function(name, rows) define(name, paste(rows, collapse = "\n"))

define("NumRaw", nrow(mpg_raw))
define("NumMissing", nrow(mpg_raw) - nrow(mpg_clean))
define("NumClean", nrow(mpg_clean))
define("NumTrain", nrow(train))
define("NumTest", nrow(test))
define("AllOrigins", paste(as.integer(table(mpg_clean$origin)), collapse = ", "))
numeric_vars <- c("MPG", "Cylinders", "Displacement (in$^3$)", "Horsepower (hp)",
                  "Weight (lb)", "Acceleration (s)", "Model year")
define_rows("SummaryRows", vapply(seq_along(numeric_vars), function(i) {
  digits <- if (numeric_vars[i] == "Model year") c(2, 2, 0, 0, 0) else 2
  row(numeric_vars[i], paste(mapply(fmt, summary_by_variable[i, ], digits), collapse = " & "))
}, character(1)))
define_rows("OriginRows", vapply(rownames(summary_by_origin), function(origin) {
  x <- summary_by_origin[origin, ]
  row(origin, fmt(x[1], 0), pct(x[2], 2), paste(fmt(x[3:6]), collapse = " & "))
}, character(1)))
define("MeanTrain", fmt(mean(train$mpg)))
define("NumTrainUsa", summary_by_origin["USA", "N"])
define("HighestWeightJapan", format(upper_japan, big.mark = ","))
define("UsAboveJapan", above_japan)
define("CorMpgWeight", fmt(correlation_matrix["mpg", "weight"]))
define("CorMpgHp", fmt(correlation_matrix["mpg", "horsepower"]))
define("CorMpgYear", fmt(correlation_matrix["mpg", "model_year"]))
define("CorDispCyl", fmt(correlation_matrix["displacement", "cylinders"]))
define("CorDispWeight", fmt(correlation_matrix["displacement", "weight"]))

define("FullAic", fmt(AIC(model)))
define("ReducedAic", fmt(AIC(aic_models$Stepwise)))
define("FullVifs", paste(fmt(full_vif[c("horsepower", "weight", "cylinders", "displacement"), "GVIF"]),
                         collapse = ", "))
candidate_labels <- c(
  "Full linear", "Reduced linear", "Full with log weight", "Full with log horsepower",
  "Full with quadratic weight", "Reduced with quadratic weight", "Full linear",
  "Full with quadratic weight", "Reduced with quadratic weight (selected)",
  "Full with quadratic weight and interaction", "Reduced with quadratic weight and interaction"
)
define_rows("CandidateRows", vapply(seq_along(candidate_labels), function(i) {
  response <- if (i == 1) "MPG" else if (i == 7) "Log MPG" else ""
  selected <- names(cv_rmse)[i] == final_candidate
  candidate <- if (selected) paste0("\\textbf{", candidate_labels[i], "}") else candidate_labels[i]
  rmse <- if (selected) paste0("\\textbf{", fmt(cv_rmse[i], 3), "}") else fmt(cv_rmse[i], 3)
  paste0(if (i == 7) "\\addlinespace\n" else "",
         row(response, candidate, rmse, paste0("$", fmt(AIC(candidate_fits[[i]])), "$")))
}, character(1)))
define("MinCv", fmt(min(cv_rmse), 3))
define("ChosenCv", fmt(cv_rmse[final_candidate], 3))
define("CvGap", fmt(cv_rmse[final_candidate] - min(cv_rmse), 3))
define("ReducedInteractionCv", fmt(cv_rmse["Reduced log MPG + quadratic + interaction"], 3))
define("MinCvSlopes", candidate_fits[[which.min(cv_rmse)]]$rank - 1)
define("ChosenSlopes", final_model$rank - 1)

tests <- coef(final_summary)
coef_labels <- c("Intercept", "Weight (lb)", "Model year", "Europe vs. USA",
                 "Japan vs. USA", "Centered weight squared")
coef_keys <- c("(Intercept)", "weight", "model_year", "originEurope", "originJapan",
               "I(((weight - 3000)/1000)^2)")
define_rows("CoefRows", vapply(seq_along(coef_keys), function(i) {
  x <- tests[coef_keys[i], ]
  row(coef_labels[i], math_coef(x[1]), math_coef(x[2]), fmt(x[3]), p_text(x[4]))
}, character(1)))
define("FinalRtwo", fmt(final_summary$r.squared, 4))
define("FinalAdjRtwo", fmt(final_summary$adj.r.squared, 4))
define("FinalSigma", fmt(final_summary$sigma, 4))
define("FinalF", fmt(overall_f[1], 1))
define("FinalNumDf", overall_f[2])
define("FinalDenDf", overall_f[3])
define("FinalRank", final_model$rank)
define("FinalP", math_coef(overall_p))
define("WeightDrop", pct(weight_drop_pct))
define("HeavyDrop", pct(heavy_drop))
define("YearGain", pct(100 * expm1(coef(final_model)["model_year"])))
define_rows("BlockRows", vapply(names(feature_tests), function(feature) {
  tab <- feature_tests[[feature]]
  row(feature, tab[2, "Df"], fmt(tab[1, "RSS"], 4), fmt(tab[2, "Sum of Sq"], 4),
      fmt(partial_r2[feature], 3), fmt(tab[2, "F"], 2), p_text(tab[2, "Pr(>F)"]))
}, character(1)))
define("FullRss", fmt(deviance(final_model), 4))
define("ReducedOriginDf", origin_test[1, "Res.Df"])
define("OriginF", fmt(origin_test[2, "F"], 3))
define("OriginP", p_text(origin_p))
define("WeightPartialRtwo", fmt(partial_r2["Weight"], 3))
define("WeightRtwo", pct(100 * partial_r2["Weight"]))
define("YearRtwo", pct(100 * partial_r2["Model year"]))
define("OriginRtwo", pct(100 * partial_r2["Origin"]))
define("RawEuropeUsa", fmt(raw_means["Europe"] - raw_means["USA"]))
define("RawJapanUsa", fmt(raw_means["Japan"] - raw_means["USA"]))
define_rows("TukeyRows", vapply(seq_len(nrow(tukey_percent)), function(i) {
  row(rownames(tukey_percent)[i], fmt(raw_gaps[i]), pct(tukey_percent[i, 1], 2),
      paste0("[", fmt(tukey_percent[i, 2]), ", ", fmt(tukey_percent[i, 3]), "]"),
      fmt(tukey_p[i], 3))
}, character(1)))

vif_labels <- c("Weight", "Model year", "Origin", "Centered weight squared")
define_rows("VifRows", vapply(seq_along(vif_labels), function(i) {
  x <- vif_values[i, ]
  row(vif_labels[i], fmt(x[1]), x[2], fmt(x[3]))
}, character(1)))
define("MaxAdjVif", fmt(max(vif_values[, 3])))
define("NumCook", sum(cook_flag))
define("NumLeverage", sum(leverage_flag))
define("MostCase", influence$Case[most_influential])
define("MostVehicle", influence$Vehicle[most_influential])
define("MostCook", fmt(influence$`Cook distance`[most_influential], 3))
define("MeanInfluence", fmt(mean(mpg_change)))
define("MaxInfluence", fmt(max(mpg_change)))
define("MinLooP", fmt(min(origin_loo_p), 3))
define("MaxLooP", fmt(max(origin_loo_p), 3))
define("LooRejects", sum(origin_loo_p < 0.05))

define("TestRmse", fmt(test_rmse))
define("TestBias", fmt(mean(test_error)))
define("BaselineRmse", fmt(baseline_rmse))
define("TestMsprLog", fmt(test_mspr_log, 5))
define("TrainMseLog", fmt(train_mse_log, 5))
define("MseRatio", fmt(test_mspr_log / train_mse_log))
define("NumUnderEighty", sum(cars_1980$error > 0))
define("NumEighty", nrow(cars_1980))
define("EightySse", pct(100 * share_1980))
define("EightyBigSse", pct(100 * share_largest))
define("EightyBias", fmt(mean(cars_1980$error)))
define("OverallCoverage", pct(coverage_table["Overall", "Coverage (%)"]))
define("EightyCoverage", pct(coverage_table["1980", "Coverage (%)"]))
define("NumMissedEighty", sum(!cars_1980$covered))
define("NumAboveEighty", sum(cars_1980$actual > cars_1980$upper))
define("NumCovered", sum(validation$covered))
define("NumMissed", sum(!validation$covered))
define("NumAbove", sum(validation$actual > validation$upper))
define_rows("ValidationRows", vapply(seq_len(nrow(validation_table)), function(i) {
  x <- validation_table[i, ]
  row(rownames(validation_table)[i], x$N, fmt(x[["Mean error"]]), fmt(x$MSPR),
      fmt(x$RMSE), fmt(x$MAE), pct(x[["MAPE (%)"]], 2))
}, character(1)))
define_rows("CoverageRows", vapply(seq_len(nrow(coverage_table)), function(i) {
  x <- coverage_table[i, ]
  row(rownames(coverage_table)[i], x$N, x$Inside, x$Below, x$Above, pct(x[["Coverage (%)"]]))
}, character(1)))

copy_outputs <- function(from, to) {
  copied <- file.copy(from, to, overwrite = TRUE)
  if (!all(copied)) {
    stop("Could not copy output: ", paste(from[!copied], collapse = ", "), call. = FALSE)
  }
}

# The reports share plots but use different figure filenames.
neurips_figures <- c(
  "weight-mpg" = "2.2.3-mpg-weight",
  "weight-overlap" = "2.2.4-weight-overlap",
  "training-by-year" = "2.3.1-mpg-model-year",
  "correlations" = "2.4.1-correlation-heatmap",
  "response-spread" = "2.5.1-mpg-response-spread",
  "full-model-diagnostics" = "3.1.1-full-model-diagnostics",
  "candidate-residuals" = "3.3.1-refinement-residuals",
  "final-diagnostics" = "5.1.1-diagnostics",
  "observed-predicted" = "6.3.1-observed-vs-predicted",
  "errors-by-year" = "6.4.1-errors-by-year",
  "prediction-intervals" = "6.5.1-prediction-intervals"
)
copy_outputs(file.path(figure_dir, paste0(neurips_figures, ".pdf")),
             file.path(neurips_figure_dir, paste0(names(neurips_figures), ".pdf")))

staged_tex <- file.path(c(if (include_legacy) build_dir, neurips_build_dir), "main.tex")
for (i in seq_along(staged_tex)) {
  template <- tex_templates[[i]]
  writeLines(c(template$before, results, template$after), staged_tex[i], useBytes = TRUE)
}

if (build_pdf) {
  copy_outputs(file.path(neurips_dir, "neurips_2026.sty"), neurips_build_dir)
  for (path in staged_tex) {
    output <- suppressWarnings(system2(
      latexmk,
      c("-cd", "-pdf", "-interaction=nonstopmode", "-halt-on-error", shQuote(path)),
      stdout = TRUE, stderr = TRUE
    ))
    status <- attr(output, "status")
    if (!is.null(status) && status != 0L) {
      stop("LaTeX build failed for ", path, "\n",
           paste(tail(output, 25L), collapse = "\n"), call. = FALSE)
    }
  }
  build_source_archive <- function() {
    old_dir <- setwd(neurips_build_dir)
    on.exit(setwd(old_dir))
    files <- c("main.tex", "neurips_2026.sty",
               file.path("figures", paste0(names(neurips_figures), ".pdf")))
    status <- utils::zip("mpg-neurips-source.zip", files, flags = "-q", zip = zip_command)
    if (status != 0L) stop("Could not create the NeurIPS source archive.", call. = FALSE)
  }
  build_source_archive()
}

for (i in which(missing_splits)) {
  write.csv(splits[[i]], split_paths[i], row.names = FALSE)
}
for (i in seq_along(tex_paths)) {
  target_dir <- dirname(tex_paths[i])
  target_figures <- file.path(target_dir, "figures")
  dir.create(target_figures, showWarnings = FALSE)
  copy_outputs(list.files(file.path(dirname(staged_tex[i]), "figures"), full.names = TRUE),
               target_figures)
  copy_outputs(staged_tex[i], tex_paths[i])
  if (build_pdf) copy_outputs(file.path(dirname(staged_tex[i]), "main.pdf"), target_dir)
}
if (build_pdf) {
  copy_outputs(file.path(neurips_build_dir, "mpg-neurips-source.zip"), neurips_dir)
}
message("Rebuilt the analysis, figures, and numerical tables for the NeurIPS report.")
if (include_legacy) message("Refreshed the earlier report template and figures.")
if (build_pdf) message("Rebuilt the report PDF output and the NeurIPS LaTeX source archive.")
