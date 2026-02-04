# =========================================================
# Survival Analysis of Lung Cancer Data
# Kaplan–Meier Curves and Cox Proportional Hazards Model
# =========================================================

# Load required libraries
library(survival)
library(survminer)

# Load the lung dataset
data(lung)

# Inspect dataset structure (optional)
# str(lung)
# head(lung)

# ---------------------------------------------------------
# Create survival object
# In lung dataset:
# status = 1 → censored
# status = 2 → event (death)
# ---------------------------------------------------------
surv_object <- Surv(time = lung$time, event = lung$status == 2)

# ---------------------------------------------------------
# Kaplan–Meier survival curves by sex
# ---------------------------------------------------------
fit_km <- survfit(surv_object ~ sex, data = lung)

ggsurvplot(
  fit_km,
  data = lung,
  pval = TRUE,              # Log-rank test p-value
  conf.int = TRUE,          # Confidence intervals
  risk.table = TRUE,        # Show number at risk
  risk.table.col = "strata",
  legend.labs = c("Male", "Female"),
  legend.title = "Sex",
  title = "Kaplan–Meier Curve for Lung Cancer Survival by Sex",
  xlab = "Time (days)",
  ylab = "Survival Probability"
)

# ---------------------------------------------------------
# Cox proportional hazards model
# ---------------------------------------------------------
fit_cox <- coxph(
  Surv(time, status == 2) ~ sex + age + ph.ecog,
  data = lung
)

# Display Cox model summary
summary(fit_cox)

# ---------------------------------------------------------
# Optional: Check proportional hazards assumption
# ---------------------------------------------------------
ph_test <- cox.zph(fit_cox)
print(ph_test)

# Plot Schoenfeld residuals (optional)
# plot(ph_test)
