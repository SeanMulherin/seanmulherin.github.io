# From the folder containing this script and Breast.csv, run
# Rscript --vanilla "Breast Cancer.R" results
# The output folder is optional. No packages are installed.
packages <- c("MASS", "glmnet", "e1071", "rpart", "randomForest")
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) stop("Missing package: ", pkg)
}
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1] else "results"
if (!dir.exists(out)) dir.create(out, recursive = TRUE)
save_csv <- function(x, name) write.csv(x, file.path(out, name), row.names = FALSE)

Breast <- read.csv("Breast.csv")
y <- factor(Breast$diagnosis, levels = c("B", "M"))
X <- as.matrix(Breast[, !names(Breast) %in% c("id", "diagnosis")])
means <- grep("_mean$", colnames(X))
stopifnot(nrow(X) == 569, ncol(X) == 30, length(means) == 10,
          !anyDuplicated(Breast$id), !anyNA(X), !anyNA(y),
          sum(y == "B") == 357, sum(y == "M") == 212)
rows <- seq_len(nrow(X))
RNGkind("Mersenne-Twister", "Inversion", "Rejection")

# Fold assignments are relative to the supplied labels. The two classes
# are shuffled separately. All candidates share the same partitions.
make_folds <- function(labels, seed) {
  set.seed(seed)
  fold <- integer(length(labels))
  for (group in levels(labels)) {
    i <- which(labels == group)
    fold[sample(i)] <- rep(1:5, length.out = length(i))
  }
  fold
}

# Fit all nine candidates using only the supplied training rows.
# Scores increase toward M. The SVM uses a signed margin, not a probability.
fit_models <- function(train, assess, p, seed) {
  stopifnot(!length(intersect(train, assess)))
  cols <- if (p == 10) means else seq_len(ncol(X))
  x <- scale(X[train, cols])
  z <- scale(X[assess, cols], center = attr(x, "scaled:center"),
             scale = attr(x, "scaled:scale"))
  labels <- y[train]
  set.seed(seed)
  logistic <- glmnet::glmnet(x, as.integer(labels == "M"), family = "binomial",
                             alpha = 0, lambda = 0.01, standardize = FALSE)
  lda <- MASS::lda(x, labels)
  qda <- MASS::qda(x, labels)
  nb <- e1071::naiveBayes(x, labels)

  # A 5-neighbor score is the fraction malignant among the five closest
  # training cases. Break any equal-distance ties by training row order.
  knn_score <- apply(z, 1, function(point) {
    distance2 <- rowSums(sweep(x, 2, point, "-")^2)
    mean(labels[order(distance2)[1:5]] == "M")
  })

  tree <- rpart::rpart(diagnosis ~ ., data = data.frame(diagnosis = labels, x),
                       method = "class", control = rpart::rpart.control(cp = 0.01, xval = 0))
  # mtry is the number of candidate predictors sampled at each split.
  forest <- function(mtry) {
    rf <- randomForest::randomForest(x, labels, ntree = 500, mtry = mtry)
    predict(rf, z, type = "prob")[, "M"]
  }
  svm <- e1071::svm(x, labels, kernel = "radial", scale = FALSE,
                    cost = 1, gamma = 1 / p)
  svm_class <- predict(svm, z, decision.values = TRUE)
  margin <- drop(attr(svm_class, "decision.values"))
  if (svm$levels[svm$labels[1]] != "M") margin <- -margin
  stopifnot(all((margin > 0) == (svm_class == "M")))

  scores <- cbind(
    Ridge = as.numeric(predict(logistic, z, type = "response")),
    LDA = predict(lda, z)$posterior[, "M"],
    QDA = predict(qda, z)$posterior[, "M"],
    NB = predict(nb, z, type = "raw")[, "M"],
    KNN = knn_score,
    CART = predict(tree, as.data.frame(z), type = "prob")[, "M"],
    RFsqrt = forest(floor(sqrt(p))),
    RFhalf = forest(floor(p / 2)),
    SVM = margin
  )
  stopifnot(all(is.finite(scores)))
  pred <- 1L * (scores >= 0.5)
  pred[, "SVM"] <- as.integer(margin > 0)
  data.frame(row = rep(assess, ncol(scores)),
             model = rep(colnames(scores), each = length(assess)),
             features = p, truth = as.integer(y[assess] == "M"),
             pred = as.vector(pred), score = as.vector(scores))
}

compare <- function(train, assess, seed) {
  rbind(fit_models(train, assess, 10, seed),
        fit_models(train, assess, 30, seed))
}

# For each outer split, pick a method and predictor set on inner folds only.
# Ties go to fewer false negatives, then fewer features, then model code.
evaluate <- function(rep_id, fold, outer) {
  train <- rows[outer != fold]
  test <- rows[outer == fold]
  seed <- 10000 * rep_id + 1000 * fold
  inner <- make_folds(y[train], seed)
  cv <- do.call(rbind, lapply(1:5, function(j) {
    compare(train[inner != j], train[inner == j], seed + j)
  }))
  stopifnot(!any(cv$row %in% test), all(table(cv$row) == 18))
  cv$errors <- as.integer(cv$pred != cv$truth)
  cv$missed <- as.integer(cv$pred == 0 & cv$truth == 1)
  ranks <- aggregate(cbind(errors, missed) ~ model + features, cv, sum)
  ranks <- ranks[with(ranks, order(errors, missed, features, model)), ]
  best <- ranks[1, ]
  # The choice is fixed before looking at outer performance.
  predictions <- compare(train, test, seed + 6)
  picked <- subset(predictions, model == best$model & features == best$features)
  stopifnot(identical(picked$row, test))
  picked$model <- "Selected"
  picked$features <- 0L
  cat("Repeat", rep_id, "fold", fold, "selected", best$model, best$features, "\n")
  list(predictions = data.frame(rep_id, fold, rbind(predictions, picked)),
       rankings = data.frame(rep_id, fold, rank = seq_len(nrow(ranks)), ranks))
}

runs <- lapply(1:3, function(r) {
  outer <- make_folds(y, 20230927 + r - 1)
  lapply(1:5, function(k) evaluate(r, k, outer))
})
runs <- do.call(c, runs)
predictions <- do.call(rbind, lapply(runs, "[[", "predictions"))
rankings <- do.call(rbind, lapply(runs, "[[", "rankings"))

# Rank-based ROC AUC with half credit for ties. Average AUC over outer
# folds so scores from differently fitted models are never ranked together.
auc <- function(truth, score) {
  m <- sum(truth == 1)
  b <- sum(truth == 0)
  (sum(rank(score)[truth == 1]) - m * (m + 1) / 2) / (m * b)
}
summarize <- function(d) {
  stopifnot(all(table(d$rep_id, d$row) == 1), nrow(d) == 3 * nrow(X))
  TN <- sum(d$truth == 0 & d$pred == 0)
  FP <- sum(d$truth == 0 & d$pred == 1)
  FN <- sum(d$truth == 1 & d$pred == 0)
  TP <- sum(d$truth == 1 & d$pred == 1)
  folds <- split(d, list(d$rep_id, d$fold))
  data.frame(model = d$model[1], features = d$features[1], TN, FP, FN, TP,
             accuracy = (TP + TN) / nrow(d), sensitivity = TP / (TP + FN),
             specificity = TN / (TN + FP), precision = TP / (TP + FP),
             auc = mean(vapply(folds, function(f) auc(f$truth, f$score), numeric(1))))
}
results <- do.call(rbind, lapply(split(predictions, list(predictions$model,
                         predictions$features), drop = TRUE), summarize))
results <- results[order(-results$accuracy), ]
stopifnot(nrow(results) == 19, nrow(rankings) == 270)
save_csv(results, "results.csv")
save_csv(rankings, "inner-rankings.csv")
# Preserve near-equal probability scores so CSV readers can recover AUC ranks.
predictions$score <- sprintf("%.17g", predictions$score)
save_csv(predictions, "predictions.csv")
capture.output(sessionInfo(), file = file.path(out, "session.txt"))
print(results, row.names = FALSE, digits = 5)
