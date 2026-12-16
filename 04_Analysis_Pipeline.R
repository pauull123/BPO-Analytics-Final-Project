# 04_Analysis_Pipeline.R
# BPO Agent Performance + Philippine Contact-Center Employment
# Run from the project root: source("R/04_Analysis_Pipeline.R")
# All figures and metrics are computed from the submitted CSV files.

required <- c("ggplot2", "dplyr", "tidyr", "car", "lmtest", "pROC", "forecast")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install required packages first: ", paste(missing, collapse=", "))

suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(tidyr)
})
set.seed(20261216)
dir.create("outputs/figures", recursive=TRUE, showWarnings=FALSE)
dir.create("data/processed", recursive=TRUE, showWarnings=FALSE)

agent_path <- "data/bpo_agent_performance_raw.csv"
industry_path <- "data/philippines_contact_center_employment_2004_2013.csv"
if (!file.exists(agent_path) || !file.exists(industry_path))
  stop("Input CSV missing. Run this script from the project root and check data/.")

agent_raw <- read.csv(agent_path, stringsAsFactors=FALSE, na.strings=c("", "NA"))
industry <- read.csv(industry_path, stringsAsFactors=FALSE)
required_agent <- c("agent_id","site","shift","training","tenure_months",
                    "calls_per_hour","aht_min","csat","qa_flag")
if (!all(required_agent %in% names(agent_raw)))
  stop("Agent CSV is missing required fields.")
if (!all(c("year","contact_center_employment") %in% names(industry)))
  stop("Industry CSV is missing required time-series fields.")

# Conservative cleaning: preserve rows and missing values; do not fabricate dates.
agent <- agent_raw |>
  mutate(across(c(site,shift,training,qa_flag), ~trimws(as.character(.))),
         across(c(tenure_months,calls_per_hour,aht_min,csat), as.numeric))
write.csv(agent, "data/processed/bpo_agent_performance_cleaned.csv", row.names=FALSE)

quality <- data.frame(
  metric=c("rows","columns","duplicate_rows","missing_cells"),
  value=c(nrow(agent), ncol(agent), sum(duplicated(agent)),
          sum(is.na(agent)))
)
write.csv(quality, "outputs/data_quality_summary.csv", row.names=FALSE)
print(quality)
print(summary(agent))

# EDA figures
p1 <- ggplot(agent, aes(csat)) + geom_histogram(bins=20, fill="#276DC3") +
  labs(title="Distribution of customer satisfaction", x="CSAT", y="Agent count") + theme_minimal()
p2 <- ggplot(agent, aes(shift, csat, fill=shift)) + geom_boxplot(na.rm=TRUE) +
  labs(title="Customer satisfaction by shift", x="Shift", y="CSAT") + theme_minimal() + guides(fill="none")
p3 <- ggplot(agent, aes(aht_min, csat)) + geom_point(alpha=.65) +
  geom_smooth(method="lm", se=TRUE, na.rm=TRUE) +
  labs(title="Handling time and customer satisfaction", x="AHT (minutes)", y="CSAT") + theme_minimal()
p4 <- ggplot(industry, aes(year, contact_center_employment)) +
  geom_line(linewidth=1, color="#276DC3") + geom_point(size=2) +
  labs(title="Philippine contact-center employment (BSP annual series)",
       x="Year", y="Reported employment") + theme_minimal()
ggsave("outputs/figures/01_csat_distribution.png",p1,width=7,height=4,dpi=150)
ggsave("outputs/figures/02_csat_by_shift.png",p2,width=7,height=4,dpi=150)
ggsave("outputs/figures/03_aht_vs_csat.png",p3,width=7,height=4,dpi=150)
ggsave("outputs/figures/04_industry_employment.png",p4,width=7,height=4,dpi=150)

# Inference: Welch t-test and ANOVA; complete cases used by each test.
tt <- t.test(csat ~ shift, data=agent)
print(tt)
fit_aov <- aov(calls_per_hour ~ training, data=agent)
print(summary(fit_aov))
print(TukeyHSD(fit_aov))

# Linear regression: complete-case model, diagnostics and VIF.
reg <- agent |> select(csat,aht_min,tenure_months,shift) |> na.omit()
lm_fit <- lm(csat ~ aht_min + tenure_months + shift, data=reg)
print(summary(lm_fit))
if (length(coef(lm_fit)) > 1) print(car::vif(lm_fit))
print(lmtest::bptest(lm_fit))
png("outputs/figures/05_lm_diagnostics.png",width=1200,height=1000,res=150)
par(mfrow=c(2,2)); plot(lm_fit); par(mfrow=c(1,1)); dev.off()

# Logistic regression: QA flag is the binary target. Split before fitting.
cls <- agent |> filter(!is.na(qa_flag), qa_flag %in% c("Yes","No")) |>
  select(qa_flag,aht_min,tenure_months,calls_per_hour,shift,training) |>
  na.omit() |> mutate(qa_flag=factor(qa_flag,levels=c("No","Yes")),
                      shift=factor(shift),training=factor(training))
if (nrow(cls) < 30 || nlevels(droplevels(cls$qa_flag)) != 2)
  stop("Insufficient complete cases or target classes for logistic regression.")
set.seed(20261216)
idx <- sample(seq_len(nrow(cls)), floor(.70*nrow(cls)))
train <- cls[idx,]; test <- cls[-idx,]
if (nlevels(droplevels(train$qa_flag)) != 2) stop("Training split does not contain both QA classes.")
logit <- glm(qa_flag ~ aht_min + tenure_months + calls_per_hour + shift + training,
             data=train, family=binomial())
prob <- predict(logit,newdata=test,type="response")
pred <- factor(ifelse(prob >= .5,"Yes","No"),levels=c("No","Yes"))
cm <- table(Predicted=pred,Actual=test$qa_flag)
print(summary(logit)); print(exp(coef(logit))); print(cm)
tp <- cm["Yes","Yes"]; tn <- cm["No","No"]; fp <- cm["Yes","No"]; fn <- cm["No","Yes"]
safe_div <- function(a,b) ifelse(b==0, NA_real_, a/b)
metrics <- data.frame(
  accuracy=safe_div(tp+tn,sum(cm)),
  precision=safe_div(tp,tp+fp),
  recall=safe_div(tp,tp+fn),
  F1=safe_div(2*safe_div(tp,tp+fp)*safe_div(tp,tp+fn),
              safe_div(tp,tp+fp)+safe_div(tp,tp+fn))
)
print(metrics); write.csv(metrics,"outputs/logistic_metrics.csv",row.names=FALSE)
write.csv(as.data.frame.matrix(cm),"outputs/logistic_confusion_matrix.csv")

# ANCOVA: training group adjusted for tenure. Interpret only if group/covariate structure is adequate.
anc <- agent |> select(calls_per_hour,training,tenure_months) |> na.omit()
anc_fit <- lm(calls_per_hour ~ training + tenure_months, data=anc)
anc_interaction <- lm(calls_per_hour ~ training * tenure_months, data=anc)
print(anova(anc_interaction,anc_fit)) # non-significant interaction supports common-slope ANCOVA
print(car::Anova(anc_fit,type=2))

# Time series: annual BSP employment series has only 10 observations.
# Chronological holdout: last 2 years. Compare naive baseline with drift.
tsdat <- industry |> arrange(year)
if (anyDuplicated(tsdat$year) || any(diff(tsdat$year) != 1))
  stop("Annual series must have unique consecutive years.")
y <- ts(tsdat$contact_center_employment, start=min(tsdat$year), frequency=1)
train_ts <- window(y, end=max(tsdat$year)-2)
test_ts <- tail(y,2)
naive_fc <- forecast::naive(train_ts,h=2)
drift_fc <- forecast::rwf(train_ts,h=2, drift=TRUE)
err <- function(fc, actual) c(MAE=mean(abs(as.numeric(actual)-as.numeric(fc$mean))),
                               RMSE=sqrt(mean((as.numeric(actual)-as.numeric(fc$mean))^2)))
forecast_errors <- rbind(Naive=err(naive_fc,test_ts), Drift=err(drift_fc,test_ts))
print(forecast_errors)
write.csv(as.data.frame(forecast_errors),"outputs/forecast_holdout_errors.csv")
# Refit selected simple baseline on all observations; show 3-year illustrative forecast.
final_fc <- forecast::rwf(y,h=3,drift=TRUE)
png("outputs/figures/06_employment_forecast.png",width=1100,height=700,res=130)
plot(final_fc, main="Illustrative 3-year forecast: contact-center employment",
     xlab="Year",ylab="Reported employment")
dev.off()
print(final_fc)

cat("\\nAnalysis complete. Review outputs and documented limitations before defense.\\n")
