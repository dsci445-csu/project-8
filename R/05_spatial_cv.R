cv_block_id <- function(d, size_km) {
  x_cell <- floor(d$x_km / size_km)
  y_cell <- floor(d$y_km / size_km)
  paste(x_cell, y_cell, sep = "_")
}

make_folds <- function(d, scheme, seed = 445) {
  scheme <- match.arg(scheme, c("random", "block_2.5", "block_25"))
  set.seed(seed)
  
  if (scheme == "random") {
    return(sample(rep(1:5, length.out = nrow(d))))
  }
  
  stopifnot(all(is.finite(d$x_km)), all(is.finite(d$y_km)))
  
  size_km <- if (scheme == "block_2.5") 2.5 else 25
  block <- cv_block_id(d, size_km)
  cells <- unique(block)
  stopifnot(length(cells) >= 5)
  
  cell_fold <- sample(rep(1:5, length.out = length(cells)))
  cell_fold[match(block, cells)]
}

score <- function(p, y, cutoff = 0.10) {
  stopifnot(length(p) == length(y), length(y) > 0,
            all(is.finite(p)), all(p >= 0 & p <= 1),
            all(y %in% c(0, 1)))
  
  high <- y == 1
  flagged <- p >= cutoff
  hits <- sum(flagged & high)
  
  auc <- NA_real_
  if (any(high) && any(!high)) {
    curve <- pROC::roc(as.integer(high), p, levels = c(0, 1),
                       direction = "<", quiet = TRUE)
    auc <- as.numeric(pROC::auc(curve))
  }
  
  data.frame(
    error = mean(flagged != high),
    auc = auc,
    precision = if (any(flagged)) hits / sum(flagged) else NA_real_,
    recall = if (any(high)) hits / sum(high) else NA_real_
  )
}

run_cv_fold <- function(d, folds, fold_id, scheme, base_formula,
                        spatial_formula, knn_vars, k_values) {
  tr <- d[folds != fold_id, ]
  va <- d[folds == fold_id, ]
  y <- va$high_frp
  
  record <- function(model, p, k = NA_integer_) {
    data.frame(
      scheme = scheme,
      fold = fold_id,
      model = model,
      k = k,
      n_validation = nrow(va),
      score(p, y)
    )
  }
  
  logistic_score <- function(model, model_formula) {
    fit <- glm(model_formula, data = tr, family = binomial(),
               model = FALSE, y = FALSE)
    p <- predict(fit, newdata = va, type = "response")
    record(model, p)
  }
  
  baseline <- logistic_score("Baseline", base_formula)
  spatial <- logistic_score("Spatial", spatial_formula)
  
  x_train <- scale(as.matrix(tr[, knn_vars, drop = FALSE]))
  x_valid <- scale(
    as.matrix(va[, knn_vars, drop = FALSE]),
    center = attr(x_train, "scaled:center"),
    scale = attr(x_train, "scaled:scale")
  )
  
  neighbors <- RANN::nn2(x_train, x_valid, k = max(k_values))$nn.idx
  y_train <- as.integer(tr$high_frp)
  high_votes <- integer(nrow(va))
  results <- list(baseline, spatial)
  
  for (j in seq_len(max(k_values))) {
    high_votes <- high_votes + y_train[neighbors[, j]]
    if (j %in% k_values) {
      results[[length(results) + 1L]] <- record("KNN", high_votes / j, j)
    }
  }
  
  do.call(rbind, results)
}

run_spatial_cv <- function(d, base_formula, spatial_formula, knn_vars,
                           k_values, seed = 445) {
  schemes <- c("random", "block_2.5", "block_25")
  cache_dir <- "data/spatial_cv_cache"
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  
  input_cols <- unique(c(
    all.vars(base_formula), all.vars(spatial_formula),
    knn_vars, "x_km", "y_km"
  ))
  
  cache_key <- digest::digest(list(
    data = d[, input_cols, drop = FALSE],
    formulas = c(deparse1(base_formula), deparse1(spatial_formula)),
    predictors = knn_vars,
    k = k_values,
    seed = seed,
    code = list(body(cv_block_id), body(make_folds),
                body(score), body(run_cv_fold))
  ))
  
  run_dir <- file.path(cache_dir, cache_key)
  dir.create(run_dir, showWarnings = FALSE)
  results_file <- file.path(run_dir, "results.rds")
  
  if (file.exists(results_file)) {
    message("Loading completed CV results.")
    return(readRDS(results_file))
  }
  
  results <- list()
  
  for (scheme in schemes) {
    folds <- make_folds(d, scheme, seed)
    
    for (i in 1:5) {
      fold_file <- file.path(run_dir, paste0(scheme, "_fold_", i, ".rds"))
      label <- paste(scheme, "fold", i, "of 5")
      
      if (file.exists(fold_file)) {
        message("Loading ", label)
        result <- readRDS(fold_file)
      } else {
        message("Running ", label)
        result <- run_cv_fold(
          d, folds, i, scheme, base_formula, spatial_formula,
          knn_vars, k_values
        )
        
        temp_file <- tempfile(tmpdir = run_dir)
        saveRDS(result, temp_file)
        stopifnot(file.rename(temp_file, fold_file))
        message("Saved ", label)
      }
      
      results[[length(results) + 1L]] <- result
    }
  }
  
  combined <- do.call(rbind, results)
  stopifnot(nrow(combined) == 15L * (2L + length(k_values)))
  
  temp_file <- tempfile(tmpdir = run_dir)
  saveRDS(combined, temp_file)
  stopifnot(file.rename(temp_file, results_file))
  combined
}