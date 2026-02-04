# Create survival object. Note: status must be 1 for event, 0 for censored for default settings,
# or explicitly define status == 2 as event for the lung dataset as shown below.
surv_object <- Surv(time = lung$time, event = lung$status == 2)

# Fit Kaplan-Meier survival curves by sex
fit1 <- survfit(surv_object ~ sex, data = lung)
ggsurvplot(
  fit1,
  pval = TRUE,             # Add p-value for log-rank test
  conf.int = TRUE,         # Add confidence intervals
  risk.table = TRUE,       # Add risk table
  risk.table.col = "strata",
  legend.labs = c("Male", "Female"),
  labs(title = "Kaplan-Meier Curve for Lung Cancer Survival by Sex"))

# Fit a Cox model with sex, age, and performance score
fit_cox <- coxph(Surv(time, status) ~ sex + age + ph.ecog, data = lung)

# View the summary
View(fit_cox)

