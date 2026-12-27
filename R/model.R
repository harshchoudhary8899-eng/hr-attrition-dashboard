library(randomForest)
library(pROC)

FORMULA <- Attrition ~ Salary + EngagementSurvey + EmpSatisfaction + Absences

fit_logistic <- function(train) glm(FORMULA, data = train, family = binomial)

predict_logistic <- function(m, new) unname(predict(m, new, type = "response"))

fit_forest <- function(train) randomForest(FORMULA, data = train, ntree = 200)

predict_forest <- function(m, new) unname(predict(m, new, type = "prob")[, "Yes"])

# Repeated stratified k-fold: every score comes from rows the model did not see
cross_validate <- function(d, fit, pred, k = 5, repeats = 10, seed = 123) {
  set.seed(seed)
  runs <- replicate(repeats, {
    fold <- integer(nrow(d))
    for (cls in levels(d$Attrition)) {
      i <- which(d$Attrition == cls)
      fold[i] <- sample(rep_len(1:k, length(i)))
    }
    p <- numeric(nrow(d))
    for (f in 1:k) p[fold == f] <- pred(fit(d[fold != f, ]), d[fold == f, ])
    yes <- d$Attrition == "Yes"
    c(Accuracy = mean((p > 0.5) == yes),
      Recall = mean(p[yes] > 0.5),
      AUC = as.numeric(auc(roc(yes, p, levels = c(FALSE, TRUE), direction = "<"))))
  })
  rowMeans(runs)
}

compare_models <- function(d) {
  base <- c(Accuracy = max(prop.table(table(d$Attrition))), Recall = 0, AUC = 0.5)
  res <- rbind(
    "Baseline (majority class)" = base,
    "Logistic regression" = cross_validate(d, fit_logistic, predict_logistic),
    "Random forest" = cross_validate(d, fit_forest, predict_forest))
  data.frame(Model = rownames(res), round(res, 3), row.names = NULL)
}
