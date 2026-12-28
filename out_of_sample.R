# How well do the two main models predict students they have never seen?
# 10-fold cross-validation with the same formulas as in Project1.R.
# Run Project1.R first, then source this file in the same R session.
library(lme4)
library(nlme)
library(parallel)

n_folds <- 10
cores <- if (.Platform$OS.type == "unix") 5 else 1

# Folds balanced within each group
make_folds <- function(group) {
  fold <- integer(length(group))
  for (g in unique(group)) {
    i <- which(group == g)
    fold[i] <- sample(rep(sample(n_folds), length.out = length(i)))
  }
  fold
}

passed <- getME(fit_pass2_glmer, "y")
grade  <- df_pass$g2_0

set.seed(2026)
fold_pass  <- make_folds(paste(df_logit$course, passed))
fold_grade <- make_folds(as.character(df_pass$course))

quiet <- ctrl
quiet$msVerbose <- FALSE

folds <- mclapply(1:n_folds, function(k) {
  logit <- update(fit_pass2_glmer, data = df_logit[fold_pass != k, ])
  train <- df_pass[fold_grade != k, ]
  test  <- df_pass[fold_grade == k, ]
  lmm   <- update(fit_g2_lme, data = train, control = quiet)
  course_mean <- tapply(train$g2_0, train$course, mean)
  list(pass  = predict(logit, df_logit[fold_pass == k, ], type = "response"),
       grade = as.numeric(predict(lmm, test, level = 1)),
       base  = as.numeric(course_mean[as.character(test$course)]))
}, mc.cores = cores)

pred_pass <- numeric(length(passed))
pred_grade <- pred_base <- numeric(length(grade))
for (k in 1:n_folds) {
  pred_pass[fold_pass == k]   <- folds[[k]]$pass
  pred_grade[fold_grade == k] <- folds[[k]]$grade
  pred_base[fold_grade == k]  <- folds[[k]]$base
}

auc <- function(y, p) {
  r <- rank(p)
  n1 <- sum(y == 1)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * sum(y == 0))
}
pass_scores <- function(p) c(
  AUC = auc(passed, p),
  accuracy = mean((p > 0.5) == passed),
  passed_found = mean(p[passed == 1] > 0.5),
  not_passed_found = mean(p[passed == 0] <= 0.5)
)
grade_scores <- function(p) c(
  RMSE = sqrt(mean((grade - p)^2)),
  R2 = 1 - sum((grade - p)^2) / sum((grade - mean(grade))^2)
)

cat("\nPassing at least one exam\n")
print(round(rbind("same students" = pass_scores(fitted(fit_pass2_glmer)),
                  "unseen students" = pass_scores(pred_pass)), 3))
cat("Always predicting 'passed': accuracy", round(mean(passed), 3), "\n")

cat("\nAverage grade\n")
print(round(rbind("same students" = grade_scores(as.numeric(fitted(fit_g2_lme, level = 1))),
                  "unseen students" = grade_scores(pred_grade),
                  "course mean, unseen" = grade_scores(pred_base)), 3))
