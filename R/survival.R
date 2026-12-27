library(survival)

km_fit <- function(d) survfit(Surv(TenureYears, Termd) ~ 1, data = d)

# Share of employees still with the company after each number of years
km_table <- function(d, years = c(1, 3, 5, 7)) {
  s <- summary(km_fit(d), times = years)
  data.frame(Years = as.integer(s$time), "Still employed" = sprintf("%.0f%%", 100 * s$surv),
             "Still being followed" = as.integer(s$n.risk), check.names = FALSE)
}

cox_fit <- function(d) coxph(Surv(TenureYears, Termd) ~ I(Salary / 10000) +
  EngagementSurvey + EmpSatisfaction + Absences, data = d)

# Hazard ratios: above 1 means leaving sooner, below 1 means staying longer
cox_table <- function(m) {
  s <- summary(m)
  data.frame(Factor = c("Salary (per 10,000)", "Engagement", "Satisfaction", "Absences"),
             "Hazard ratio" = s$conf.int[, 1], "Low 95%" = s$conf.int[, 3],
             "High 95%" = s$conf.int[, 4], "p-value" = s$coefficients[, 5],
             check.names = FALSE, row.names = NULL)
}

# Groups under min_n are pooled, because tiny groups give misleading curves
group_data <- function(d, by, min_n = 20) {
  g <- d[[by]]
  small <- names(which(table(g) < min_n))
  g[g %in% small] <- "Other (small groups)"
  d$Group <- factor(g)
  d
}

plot_groups <- function(d, by) {
  d <- group_data(d, by)
  k <- nlevels(d$Group)
  cols <- hcl.colors(k, "Dark 3")
  fit <- survfit(Surv(TenureYears, Termd) ~ Group, data = d)
  test <- survdiff(Surv(TenureYears, Termd) ~ Group, data = d)
  p <- pchisq(test$chisq, k - 1, lower.tail = FALSE)
  plot(fit, col = cols, lwd = 2, xlab = "Years since hire", ylab = "Share still employed",
       main = sprintf("Retention by group (log-rank p = %s)", format.pval(p, 2, eps = 0.001)))
  legend("bottomleft", sprintf("%s (n=%d)", levels(d$Group), as.vector(table(d$Group))),
         col = cols, lwd = 2, bty = "n")
}
