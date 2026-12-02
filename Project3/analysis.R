# Run with Rscript Project3/analysis.R from the course repository, or source
# this file and call run_analysis() from the Project3 directory.

load_transactions <- function(path) {
  if (file.exists(path)) return(readRDS(path))

  options(timeout = max(180, getOption("timeout")))
  transactions <- completejourney::get_transactions()
  if (is.null(transactions)) stop("Could not download the full transaction history.")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(transactions, path)
  transactions
}

build_households <- function(transactions) {
  start <- as.IDate("2017-01-01")
  cutoff <- as.IDate("2017-09-30")
  finish <- as.IDate("2017-12-31")
  tx <- as.data.table(transactions)
  products <- as.data.table(completejourney::products)[, .(product_id, department)]
  demographics <- as.data.table(completejourney::demographics)[, .(household_id, household_size)]
  stopifnot(nrow(tx) == 1469307L, !anyDuplicated(products$product_id),
            !anyDuplicated(demographics$household_id))

  tx[, date := as.IDate(as.Date(transaction_timestamp, tz = "America/New_York"))]
  stopifnot(!anyNA(tx[, .(date, household_id, basket_id, product_id, quantity, sales_value,
                         coupon_disc, coupon_match_disc)]),
            min(tx$date) == start, max(tx$date) == finish)
  purchased <- tx[quantity > 0]
  feature_lines <- purchased[date >= start & date <= cutoff]
  outcome_lines <- purchased[date > cutoff & date <= finish]
  feature_lines[products, department := i.department, on = "product_id"]
  feature_lines[, department := trimws(department)]
  feature_lines[department == "", department := NA_character_]

  baskets <- feature_lines[, .(
    basket_date = max(date),
    basket_sales = sum(sales_value),
    used_coupon = any(coupon_disc != 0 | coupon_match_disc != 0)
  ), by = .(household_id, basket_id)]
  households <- baskets[, .(
    recency = as.integer(cutoff - max(basket_date)),
    frequency = .N,
    monetary = sum(basket_sales),
    avg_basket = mean(basket_sales),
    coupon_basket_share = mean(used_coupon)
  ), by = household_id]
  breadth <- feature_lines[, .(
    product_diversity = uniqueN(product_id),
    department_count = uniqueN(department, na.rm = TRUE),
    grocery_spend_share = if (sum(sales_value) > 0) {
      sum(sales_value[which(department == "GROCERY")]) / sum(sales_value)
    } else 0
  ), by = household_id]
  households <- merge(households, breadth, by = "household_id", sort = FALSE)
  households[demographics, household_size := i.household_size, on = "household_id"]
  households[, household_size := as.character(household_size)]
  households[, retained := as.integer(household_id %in% outcome_lines$household_id)]
  setorder(households, household_id)

  stopifnot(!anyDuplicated(households$household_id),
            !anyNA(households[, setdiff(names(households), "household_size"), with = FALSE]),
            all(households$recency >= 0), all(households$frequency >= 1),
            sum(households$frequency) == nrow(baskets),
            isTRUE(all.equal(sum(households$monetary), sum(feature_lines$sales_value))),
            all(households$monetary >= 0),
            all(households$coupon_basket_share >= 0 & households$coupon_basket_share <= 1),
            all(households$grocery_spend_share >= 0 & households$grocery_spend_share <= 1),
            identical(sort(unique(households$retained)), 0:1))

  checks <- data.table(
    source_lines = nrow(tx),
    source_households = uniqueN(tx$household_id),
    zero_quantity_lines = sum(tx$quantity <= 0),
    feature_lines = nrow(feature_lines),
    outcome_lines = nrow(outcome_lines),
    feature_baskets = nrow(baskets),
    households = nrow(households),
    holdout_only_households = length(setdiff(outcome_lines$household_id, households$household_id)),
    retained_households = sum(households$retained),
    return_rate = mean(households$retained),
    demographics_coverage = mean(!is.na(households$household_size)),
    missing_department_lines = sum(is.na(feature_lines$department))
  )
  list(households = households, checks = checks)
}

na_if_empty <- function(values) {
  values <- trimws(as.character(values))
  values[which(values == "")] <- NA_character_
  values
}

behavior_matrix <- function(households) {
  data.frame(
    recency = log1p(households$recency),
    frequency = log1p(households$frequency),
    monetary = log1p(households$monetary),
    avg_basket = log1p(households$avg_basket),
    product_diversity = log1p(households$product_diversity),
    department_count = log1p(households$department_count),
    coupon_basket_share = households$coupon_basket_share,
    grocery_spend_share = households$grocery_spend_share
  )
}

fit_pca <- function(behavior) {
  pca <- prcomp(behavior, center = TRUE, scale. = TRUE)
  orientation <- apply(pca$rotation, 2, function(x) sign(x[which.max(abs(x))]))
  pca$rotation <- sweep(pca$rotation, 2, orientation, "*")
  pca$x <- sweep(pca$x, 2, orientation, "*")
  variance <- pca$sdev^2 / sum(pca$sdev^2)
  n_components <- which(cumsum(variance) >= 0.8)[1]
  list(pca = pca, variance = variance, n_components = n_components)
}

pc_scores <- function(pca_fit, behavior) {
  predict(pca_fit$pca, newdata = behavior)[, seq_len(pca_fit$n_components), drop = FALSE]
}

adjusted_rand <- function(first, second) {
  counts <- table(first, second)
  agreements <- sum(choose(counts, 2))
  first_pairs <- sum(choose(rowSums(counts), 2))
  second_pairs <- sum(choose(colSums(counts), 2))
  expected <- first_pairs * second_pairs / choose(sum(counts), 2)
  ceiling <- (first_pairs + second_pairs) / 2
  if (ceiling == expected) return(1)
  (agreements - expected) / (ceiling - expected)
}

compare_clusters <- function(scores) {
  set.seed(308)
  distances <- dist(scores)
  fits <- lapply(2:6, function(k) kmeans(scores, centers = k, nstart = 50, iter.max = 100))
  names(fits) <- as.character(2:6)
  diagnostics <- rbindlist(lapply(fits, function(fit) {
    k <- nrow(fit$centers)
    stability <- replicate(12, {
      trial <- kmeans(scores, centers = k, nstart = 5, iter.max = 100)
      adjusted_rand(fit$cluster, trial$cluster)
    })
    data.table(
      k = k,
      within_ss = fit$tot.withinss,
      silhouette = mean(cluster::silhouette(fit$cluster, distances)[, "sil_width"]),
      smallest_cluster = min(fit$size),
      smallest_share = min(fit$size) / sum(fit$size),
      median_ari = median(stability),
      min_ari = min(stability)
    )
  }))
  list(fits = fits, diagnostics = diagnostics)
}

assign_cluster <- function(scores, centers) {
  distances <- vapply(seq_len(nrow(centers)), function(i) {
    rowSums(sweep(scores, 2, centers[i, ], "-")^2)
  }, numeric(nrow(scores)))
  max.col(-distances, ties.method = "first")
}

model_formulas <- list(
  `Prevalence only` = retained ~ 1,
  RFM = retained ~ recency + frequency + monetary,
  `PCA scores` = retained ~ .,
  `RFM + PCA scores` = retained ~ .,
  `RFM + cluster` = retained ~ recency + frequency + monetary + cluster
)

model_frames <- function(behavior, pca_fit, cluster_fit) {
  rfm <- behavior[, c("recency", "frequency", "monetary")]
  scores <- pc_scores(pca_fit, behavior)
  members <- factor(assign_cluster(scores, cluster_fit$centers),
                    levels = seq_len(nrow(cluster_fit$centers)))
  list(
    `Prevalence only` = rfm,
    RFM = rfm,
    `PCA scores` = as.data.frame(scores),
    `RFM + PCA scores` = cbind(rfm, scores),
    `RFM + cluster` = cbind(rfm, cluster = members)
  )
}

fit_models <- function(y, frames) {
  lapply(names(model_formulas), function(model) {
    glm(model_formulas[[model]], data = cbind(retained = y, frames[[model]]), family = binomial())
  }) |> setNames(names(model_formulas))
}

predict_models <- function(models, frames) {
  vapply(names(models), function(model) {
    predict(models[[model]], newdata = frames[[model]], type = "response")
  }, numeric(nrow(frames[[1]])))
}

stratified_partition <- function(y) {
  set.seed(167)
  train <- sort(unlist(lapply(split(seq_along(y), y), function(ids) {
    sample(ids, floor(0.8 * length(ids)))
  }), use.names = FALSE))
  folds <- integer(length(train))
  for (positions in split(seq_along(train), y[train])) {
    folds[positions] <- sample(rep(1:5, length.out = length(positions)))
  }
  list(train = train, test = setdiff(seq_along(y), train), folds = folds)
}

cross_validate <- function(y, behavior, folds, k) {
  predictions <- matrix(NA_real_, nrow(behavior), length(model_formulas),
                        dimnames = list(NULL, names(model_formulas)))
  for (fold in sort(unique(folds))) {
    learn <- which(folds != fold)
    assess <- which(folds == fold)
    pca_fit <- fit_pca(behavior[learn, ])
    set.seed(600 + fold)
    cluster_fit <- kmeans(pc_scores(pca_fit, behavior[learn, ]), centers = k,
                          nstart = 50, iter.max = 100)
    models <- fit_models(y[learn], model_frames(behavior[learn, ], pca_fit, cluster_fit))
    predictions[assess, ] <- predict_models(models, model_frames(behavior[assess, ], pca_fit, cluster_fit))
  }
  stopifnot(all(is.finite(predictions)), all(predictions >= 0 & predictions <= 1))
  predictions
}

roc_auc <- function(y, probability) {
  positives <- sum(y == 1)
  negatives <- sum(y == 0)
  if (min(positives, negatives) == 0) return(NA_real_)
  (sum(rank(probability)[y == 1]) - positives * (positives + 1) / 2) / (positives * negatives)
}

model_metrics <- function(y, probability) {
  data.table(roc_auc = roc_auc(y, probability), brier = mean((probability - y)^2))
}

compare_models <- function(y, predictions, folds = NULL) {
  rbindlist(lapply(colnames(predictions), function(model) {
    probabilities <- predictions[, model]
    metrics <- model_metrics(y, probabilities)
    if (!is.null(folds)) {
      fold_auc <- vapply(split(seq_along(y), folds), function(rows) {
        roc_auc(y[rows], probabilities[rows])
      }, numeric(1))
      metrics$roc_auc <- mean(fold_auc)
    }
    cbind(model = model, metrics)
  }))
}

class_metrics <- function(y, probability, threshold) {
  positive <- probability >= threshold
  tp <- sum(positive & y == 1)
  fp <- sum(positive & y == 0)
  tn <- sum(!positive & y == 0)
  fn <- sum(!positive & y == 1)
  divide <- function(num, denom) if (denom == 0) NA_real_ else num / denom
  data.table(
    threshold = threshold, tp = tp, fp = fp, tn = tn, fn = fn,
    sensitivity = divide(tp, tp + fn), specificity = divide(tn, tn + fp),
    precision = divide(tp, tp + fp), accuracy = mean(positive == y)
  )
}

select_threshold <- function(y, probability) {
  grid <- rbindlist(lapply(seq(0.05, 0.99, by = 0.01), function(threshold) {
    class_metrics(y, probability, threshold)
  }))
  grid[, youden := sensitivity + specificity - 1]
  setorder(grid, -youden, -specificity, threshold)
  grid$threshold[1]
}

vif_table <- function(models) {
  rbindlist(lapply(setdiff(names(models), "Prevalence only"), function(model) {
    x <- model.matrix(models[[model]])[, -1, drop = FALSE]
    vifs <- vapply(seq_len(ncol(x)), function(i) {
      full <- sum((x[, i] - mean(x[, i]))^2)
      residual <- sum(lm.fit(cbind(1, x[, -i, drop = FALSE]), x[, i])$residuals^2)
      if (residual <= .Machine$double.eps * full) Inf else full / residual
    }, numeric(1))
    data.table(model = model, predictor = colnames(x), vif = vifs)
  }))
}

profile_segments <- function(scored_households, k) {
  pc_columns <- grep("^PC[0-9]+$", names(scored_households), value = TRUE)
  profiles <- scored_households[, .(
    customers = .N,
    median_recency = median(recency),
    median_frequency = median(frequency),
    median_monetary = median(monetary),
    median_basket = median(avg_basket),
    median_products = median(product_diversity),
    median_departments = median(department_count),
    median_coupon_share = median(coupon_basket_share),
    median_grocery_share = median(grocery_spend_share),
    demographics_coverage = mean(!is.na(household_size)),
    historical_sales = sum(monetary),
    observed_return = mean(retained),
    predicted_return = mean(predicted_return)
  ), by = cluster]
  pc_means <- scored_households[, lapply(.SD, mean), by = cluster, .SDcols = pc_columns]
  profiles <- merge(profiles, pc_means, by = "cluster")
  stopifnot(identical(profiles$cluster, seq_len(k)))
  profiles[, customer_share := customers / sum(customers)]
  profiles[, sales_share := historical_sales / sum(historical_sales)]
  profiles
}

run_analysis <- function(project_dir = ".", selected_k = NULL) {
  local_library <- file.path(project_dir, ".r-library")
  if (dir.exists(local_library)) .libPaths(c(local_library, .libPaths()))
  dependencies <- c("completejourney", "data.table", "cluster")
  missing <- dependencies[!vapply(dependencies, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Install the required packages: ", paste(missing, collapse = ", "))
  suppressPackageStartupMessages(library(data.table))

  transactions <- load_transactions(file.path(project_dir, "data", "raw", "transactions.rds"))
  prepared <- build_households(transactions)
  households <- prepared$households
  behavior <- behavior_matrix(households)
  y <- households$retained
  partition <- stratified_partition(y)
  train <- partition$train
  test <- partition$test
  pca_fit <- fit_pca(behavior[train, ])
  scores <- pc_scores(pca_fit, behavior)
  candidates <- compare_clusters(scores[train, , drop = FALSE])
  diagnostics <- candidates$diagnostics
  eligible <- diagnostics[smallest_share >= 0.08 & median_ari >= 0.85]
  if (is.null(selected_k)) {
    if (!nrow(eligible)) stop("No stable cluster solution meets the minimum segment size.")
    selected_k <- eligible$k[which.max(eligible$silhouette)]
  }
  stopifnot(selected_k %in% eligible$k)
  cluster_fit <- candidates$fits[[as.character(selected_k)]]
  members <- assign_cluster(scores, cluster_fit$centers)
  stopifnot(identical(unname(members[train]), unname(cluster_fit$cluster)))

  cv <- cross_validate(y[train], behavior[train, ], partition$folds, selected_k)
  cv_metrics <- compare_models(y[train], cv, partition$folds)[order(brier, -roc_auc)]
  selected_model <- cv_metrics$model[1]
  threshold <- select_threshold(y[train], cv[, selected_model])
  models <- fit_models(y[train], model_frames(behavior[train, ], pca_fit, cluster_fit))
  test_probabilities <- predict_models(models, model_frames(behavior[test, ], pca_fit, cluster_fit))
  test_metrics <- compare_models(y[test], test_probabilities)
  selected_test_prob <- test_probabilities[, selected_model]
  held_out <- data.table(cluster = members[test], retained = y[test], probability = selected_test_prob)
  held_out[, calibration_bin := ceiling(frank(probability, ties.method = "first") * 10 / .N)]
  calibration <- held_out[, .(customers = .N, predicted = mean(probability), observed = mean(retained)),
                          by = calibration_bin][order(calibration_bin)]
  segment_metrics <- held_out[, c(
    list(customers = .N, returns = sum(retained), observed = mean(retained), predicted = mean(probability)),
    model_metrics(retained, probability), class_metrics(retained, probability, threshold)
  ), by = cluster][order(cluster)]

  predicted <- numeric(nrow(households))
  predicted[train] <- cv[, selected_model]
  predicted[test] <- selected_test_prob
  scored <- cbind(households, as.data.table(scores),
                  data.table(cluster = members, predicted_return = predicted))
  sizes <- scored[, .N, by = .(cluster, household_size)][order(cluster, household_size)]
  candidates_profiles <- rbindlist(lapply(candidates$fits, function(fit) {
    descriptions <- cbind(households[train], cluster = fit$cluster)[, .(
      customers = .N, recency = median(recency), trips = median(frequency), spend = median(monetary),
      basket = median(avg_basket), coupon = median(coupon_basket_share), grocery = median(grocery_spend_share)
    ), by = cluster][order(-spend)]
    cbind(k = nrow(fit$centers), descriptions)
  }))
  results <- list(
    checks = prepared$checks,
    pca_variance = data.table(component = seq_along(pca_fit$variance),
                              explained = pca_fit$variance, cumulative = cumsum(pca_fit$variance)),
    pca_loadings = pca_fit$pca$rotation,
    n_components = pca_fit$n_components,
    cluster_diagnostics = diagnostics,
    candidate_profiles = candidates_profiles,
    k = selected_k,
    segments = profile_segments(scored, selected_k),
    household_sizes = sizes,
    plot_scores = scored[, .(PC1, PC2, cluster)],
    train_n = length(train), test_n = length(test),
    cv_metrics = cv_metrics, test_metrics = test_metrics,
    selected_model = selected_model, threshold = threshold,
    confusion = rbind(class_metrics(y[test], selected_test_prob, threshold),
                      class_metrics(y[test], selected_test_prob, 0.5)),
    calibration = calibration, segment_metrics = segment_metrics,
    vif = vif_table(models),
    versions = sapply(c(dependencies, "knitr", "rmarkdown"), function(package) {
      if (requireNamespace(package, quietly = TRUE)) as.character(packageVersion(package)) else NA_character_
    })
  )
  stopifnot(sum(results$segments$customers) == nrow(households), sum(calibration$customers) == length(test),
            !anyNA(predicted), all(predicted >= 0 & predicted <= 1))

  derived_dir <- file.path(project_dir, "data", "derived")
  results_dir <- file.path(project_dir, "results")
  dir.create(derived_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
  fwrite(households, file.path(derived_dir, "households.csv"))
  saveRDS(results, file.path(results_dir, "analysis.rds"))
  message(sprintf("Built %s households. Selected k = %s and %s.", nrow(households), selected_k, selected_model))
  invisible(results)
}

if (sys.nframe() == 0L) {
  script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  run_analysis(dirname(normalizePath(script, mustWork = TRUE)))
}
