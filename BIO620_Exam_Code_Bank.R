# ======================================================================
# BIO 620 STATISTICAL MODELING — EXAM CODE BANK
# ======================================================================
# Run ONLY the relevant sections. This is a reference, not one executable
# analysis. Search for NAME to locate dataset-specific placeholders.
# Replace NAME with your chosen imported data frame name (or keep NAME).
# Replace RESPONSE_NAME, PREDICTOR1_NAME, CATEGORY_NAME, etc. with
# actual column names. Newly created columns ending in _NAME can be
# kept as written or renamed consistently. D, model, best, m0, etc.
# are fixed working object names; leave them unchanged.
# SHIFT_VALUE is a numerical placeholder, not a name.
# NAME = data frame; RESPONSE_NAME = dependent variable; PREDICTOR1_NAME, etc. =
# explanatory variables; CATEGORY_NAME = factor; GROUP_NAME = clustering variable.
# Names inside quotes are strings; names in formulas are unquoted.
# If a column contains spaces, use backticks in formulas.
# NUMBER OF VARIABLES: + adds terms; * adds main effects and interaction;
# : adds interaction alone; (1 | GROUP_NAME) specifies a random intercept.
# A factor with k levels normally contributes k-1 coefficients.
# Do not treat arbitrary identifiers as continuous predictors.

# 00 PACKAGE SETUP -----------------------------------------------------
# Run installation BEFORE the exam, once, not every time you knit.
# install.packages(c("car", "lme4", "MASS", "DHARMa", "AICcmodavg",
#   "emmeans", "broom", "broom.mixed", "ggplot2", "ggeffects",
#   "knitr", "rmarkdown", "sandwich", "lmtest", "glmmTMB"))
# Verify packages and Word knitting before exam.
# Most commands below use package::function, so library() is unnecessary.

# 01 IMPORT AND INSPECT DATA -------------------------------------------
getwd()
list.files()
# setwd("FOLDER_PATH_NAME") # optional; use correct directory, not filename
NAME <- read.csv("FILENAME_NAME.csv", header=TRUE)
head(NAME)
str(NAME)
summary(NAME)
names(NAME)
dim(NAME)
nrow(NAME)
colSums(is.na(NAME))
sapply(NAME, function(x) length(unique(x[!is.na(x)])))
anyDuplicated(NAME)
# NOTE: Duplicate rows are not necessarily erroneous; inspect design.
# NOTE: R Markdown normally resolves relative paths from its own folder.
# Put the CSV and Rmd together, or use an explicit correct path.

# 02 VARIABLE TYPES AND DATA PREPARATION -------------------------------
NAME$CATEGORY_NAME <- factor(NAME$CATEGORY_NAME)
levels(NAME$CATEGORY_NAME)
NAME$CATEGORY_NAME <- relevel(NAME$CATEGORY_NAME, ref="CONTROL_NAME")
# NUMBER OF VARIABLES: repeat the factor/relevel lines for each category.
NAME$GROUP_NAME <- factor(NAME$GROUP_NAME)
# Numeric conversion: do not use as.numeric() directly on a factor.
# Inspect any newly created NAs after conversion.
NAME$PREDICTOR1_NAME <- as.numeric(as.character(NAME$PREDICTOR1_NAME))
# Binary response: explicitly choose which observed label means success.
# Only use this after checking that exactly two valid labels exist.
table(NAME$RESPONSE_NAME, useNA="ifany")
NAME$BINARY_RESPONSE_NAME <- as.integer(NAME$RESPONSE_NAME == "SUCCESS_LABEL_NAME")
# Dates: select the format matching the file.
NAME$DATE_NAME <- as.Date(NAME$DATE_NAME, format="%B %d, %Y")
# Alternative ISO date: as.Date(NAME$DATE_NAME, format="%Y-%m-%d")
NAME$YEAR_NAME <- factor(format(NAME$DATE_NAME, "%Y"))
NAME$DAY_NAME <- as.numeric(NAME$DATE_NAME - min(NAME$DATE_NAME, na.rm=TRUE))
# Local clock time (e.g., 6:55:00 AM): hours since midnight.
tm <- strptime(NAME$TIME_NAME, format="%I:%M:%S %p", tz="UTC")
NAME$TIME_NUM_NAME <- tm$hour + tm$min/60 + tm$sec/3600
# Same complete cases for ALL models being compared.
# NUMBER OF VARIABLES: list response, every candidate predictor, grouping
# variable, and any exposure/weight variables. Remove unused placeholders.
vars <- c("RESPONSE_NAME", "PREDICTOR1_NAME", "PREDICTOR2_NAME", "CATEGORY_NAME", "GROUP_NAME")
stopifnot(all(vars %in% names(NAME)))
D <- droplevels(NAME[complete.cases(NAME[, vars, drop=FALSE]), , drop=FALSE])
nrow(NAME) - nrow(D)
# From here, D is the analysis data frame. Do not switch back to NAME
# within a model comparison. Rebuild D if variables or transformations change.
# Optional transformations, ONLY when scientifically justified:
D$LOG_RESPONSE_NAME <- log(D$RESPONSE_NAME) # requires strictly positive response
D$LOG_PREDICTOR_NAME <- log(D$PREDICTOR1_NAME) # strictly positive predictor
D$SCALED_PREDICTOR_NAME <- as.numeric(scale(D$PREDICTOR1_NAME))
D$CENTERED_PREDICTOR_NAME <- D$PREDICTOR1_NAME - mean(D$PREDICTOR1_NAME)
# If using a documented shift for a bounded response, use a justified
# constant (not an arbitrary automatic fix for nonnormal residuals).
# D$SHIFTED_RESPONSE_NAME <- D$RESPONSE_NAME + SHIFT_VALUE
# A shift changes interpretation and does not guarantee Gamma fit.

# 03 EXPLORATORY PLOTS -------------------------------------------------
hist(D$RESPONSE_NAME, main="Response distribution", xlab="Response")
boxplot(D$RESPONSE_NAME, main="Response distribution")
plot(RESPONSE_NAME ~ PREDICTOR1_NAME, data=D)
lines(lowess(D$PREDICTOR1_NAME, D$RESPONSE_NAME), col="red", lwd=2)
boxplot(RESPONSE_NAME ~ CATEGORY_NAME, data=D)
table(D$CATEGORY_NAME)
table(D$GROUP_NAME)
table(D$GROUP_NAME, D$CATEGORY_NAME)
# NUMBER OF VARIABLES: pairs() can contain any number of numeric columns.
pairs(D[, c("RESPONSE_NAME", "PREDICTOR1_NAME", "PREDICTOR2_NAME")])
cor(D[, c("PREDICTOR1_NAME", "PREDICTOR2_NAME")], use="complete.obs")
# Repeat automatically for all selected continuous predictors.
continuous <- c("PREDICTOR1_NAME", "PREDICTOR2_NAME")
for (v in continuous) {
  plot(D[[v]], D$RESPONSE_NAME, xlab=v, ylab="RESPONSE_NAME")
  lines(lowess(D[[v]], D$RESPONSE_NAME), col="red")
}
# NUMBER OF VARIABLES: add/remove quoted categorical names as necessary.
categorical <- c("CATEGORY_NAME", "CATEGORY2_NAME")
for (v in categorical) {
  boxplot(D$RESPONSE_NAME ~ D[[v]], xlab=v, ylab="RESPONSE_NAME")
}
# NOTE: Counts as predictors do not imply a Poisson response model.
# The RESPONSE_NAME distribution and design determine model family.

# 04 ORDINARY LINEAR MODELS --------------------------------------------
# WHEN TO USE: continuous response with suitable conditional residuals.
model <- lm(RESPONSE_NAME ~ PREDICTOR1_NAME, data=D)
# NUMBER OF VARIABLES: one predictor, two predictors, three predictors:
model <- lm(RESPONSE_NAME ~ PREDICTOR1_NAME + PREDICTOR2_NAME, data=D)
model <- lm(RESPONSE_NAME ~ PREDICTOR1_NAME + PREDICTOR2_NAME + CATEGORY_NAME, data=D)
# Categorical-only model (ANOVA is a linear model):
model <- lm(RESPONSE_NAME ~ CATEGORY_NAME, data=D)
# Two categorical factors, additive versus interaction:
model <- lm(RESPONSE_NAME ~ CATEGORY_NAME + CATEGORY2_NAME, data=D)
model <- lm(RESPONSE_NAME ~ CATEGORY_NAME * CATEGORY2_NAME, data=D)
# Continuous-by-category interaction (different slopes):
model <- lm(RESPONSE_NAME ~ PREDICTOR1_NAME * CATEGORY_NAME, data=D)
# Three-way interaction ONLY if justified and sufficient data:
model <- lm(RESPONSE_NAME ~ PREDICTOR1_NAME * CATEGORY_NAME * CATEGORY2_NAME, data=D)
# Quadratic relationship (retain lower-order term):
model <- lm(RESPONSE_NAME ~ PREDICTOR1_NAME + I(PREDICTOR1_NAME^2) + CATEGORY_NAME, data=D)
summary(model)
# NUMBER OF VARIABLES: do not add interactions indiscriminately; sparse
# factor combinations and excessive parameters can make fits unreliable.

# 05 LM ASSUMPTIONS ----------------------------------------------------
# Fit an appropriate multivariable model first; assess its residuals.
# Repeat these diagnostics after selecting the final model.
par(mfrow=c(2,2))
plot(model)
par(mfrow=c(1,1))
# Linearity: residuals vs fitted should show no systematic curvature.
plot(model, which=1)
# Partial residual plots: useful for additive continuous predictors.
car::crPlots(model)
# Normality: check RESIDUALS, not whether each predictor is normal.
plot(model, which=2)
if (nobs(model) >= 3 && nobs(model) <= 5000) shapiro.test(residuals(model))
# p < .05: evidence against normality; p >= .05: insufficient evidence.
# Inspect QQ plots and severity; rejection alone does not dictate GLM family.
# Homoscedasticity: residual spread should be reasonably constant.
plot(model, which=3)
car::ncvTest(model)
# Levene's test: variance across groups, useful for simple group comparisons.
car::leveneTest(RESPONSE_NAME ~ CATEGORY_NAME, data=D)
# Independence: evaluate repeated subjects, sites, songs, blocks, dates.
# No residual test can establish independence by itself.
table(D$GROUP_NAME)
# ONLY for a meaningful single time-ordered series:
# acf(residuals(model))
# Multicollinearity: applies to multiple explanatory terms, not single term.
if (length(attr(terms(model), "term.labels")) > 1) car::vif(model)
# For multi-level factors inspect adjusted GVIF^(1/(2*Df)); not raw GVIF
# against ordinary VIF thresholds. Interactions require extra care.
# Influential points: flag and investigate, never automatically delete.
plot(model, which=4)
plot(model, which=5)
which(abs(rstandard(model)) > 3)
which(cooks.distance(model) > 4/nobs(model))
# Optional heteroscedasticity-robust inference for an appropriate LM:
lmtest::coeftest(model, vcov.=sandwich::vcovHC(model, type="HC3"))
lmtest::coefci(model, vcov.=sandwich::vcovHC(model, type="HC3"), level=.95)
# Robust SEs do not fix nonlinearity, dependence, or an unsuitable mean model.

# 06 GENERALIZED LINEAR MODELS -----------------------------------------
# CHOOSE ONE appropriate family; do not execute all alternatives.
# NUMBER OF VARIABLES: each formula may use one, two, or more predictors.
# Add terms with +; remove unused terms; interactions use *.
# Gaussian (equivalent mean structure to ordinary LM):
model <- glm(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME, family=gaussian(), data=D)
# Binary response (0/1), logit link:
model <- glm(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME, family=binomial(link="logit"), data=D)
# Grouped binomial data: successes and failures, NOT total trials in second column.
model <- glm(cbind(SUCCESS_NAME, FAILURE_NAME) ~ PREDICTOR1_NAME + CATEGORY_NAME, family=binomial(), data=D)
# If given proportions and known number of trials:
model <- glm(PROPORTION_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME, weights=TRIALS_NAME, family=binomial(), data=D)
# Poisson: nonnegative integer response counts.
model <- glm(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME, family=poisson(link="log"), data=D)
# Count RATE with unequal positive exposure:
model <- glm(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME + offset(log(EXPOSURE_NAME)), family=poisson(), data=D)
# Negative binomial: suitable alternative for overdispersed counts.
model <- MASS::glm.nb(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME, data=D)
# Gamma: strictly positive continuous response; variance grows with mean.
model <- glm(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME, family=Gamma(link="log"), data=D)
# Practice rubric uses Gamma's default inverse link (not log).
model <- glm(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME, family=Gamma(link="inverse"), data=D)
# NOTE: inverse-link negative coefficients may imply increasing response.
# Quasipoisson: overdispersed counts; cannot use ordinary likelihood AIC/AICc.
model <- glm(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME, family=quasipoisson(), data=D)
summary(model)
# Check convergence and fitted values; do not trust warning-laden fits.
model$converged
range(fitted(model))

# 07 MIXED MODELS ------------------------------------------------------
# WHEN TO USE: justified grouping/dependence (e.g., repeated subjects).
# GROUP_NAME must have meaningful replication. A unique row ID is not a
# conventional random intercept for repeated measurements.
# LMM: continuous response with Gaussian conditional errors.
model <- lme4::lmer(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME + (1 | GROUP_NAME), data=D, REML=FALSE)
# NUMBER OF VARIABLES: add/remove fixed predictors before random terms.
# Two crossed grouping variables, e.g., subject and stimulus:
model <- lme4::lmer(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME + (1 | GROUP1_NAME) + (1 | GROUP2_NAME), data=D, REML=FALSE)
# Nested groups, e.g., plot within site:
model <- lme4::lmer(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME + (1 | GROUP1_NAME/GROUP2_NAME), data=D, REML=FALSE)
# Random slope: predictor must vary within groups with sufficient replication.
model <- lme4::lmer(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME + (1 + PREDICTOR1_NAME | GROUP_NAME), data=D, REML=FALSE)
# GLMM binary:
model <- lme4::glmer(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME + (1 | GROUP_NAME), family=binomial(), data=D)
# GLMM grouped binomial:
model <- lme4::glmer(cbind(SUCCESS_NAME, FAILURE_NAME) ~ PREDICTOR1_NAME + CATEGORY_NAME + (1 | GROUP_NAME), family=binomial(), data=D)
# GLMM Poisson:
model <- lme4::glmer(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME + (1 | GROUP_NAME), family=poisson(), data=D)
# GLMM negative binomial:
model <- lme4::glmer.nb(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME + (1 | GROUP_NAME), data=D)
# GLMM Gamma:
model <- lme4::glmer(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME + (1 | GROUP_NAME), family=Gamma(link="log"), data=D)
# OPTIONAL: zero-inflated count model if excess zeros have a plausible mechanism.
model <- glmmTMB::glmmTMB(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME + (1 | GROUP_NAME), ziformula=~1, family=glmmTMB::nbinom2(), data=D)
summary(model)
# For lme4 models only:
lme4::isSingular(model)
lme4::VarCorr(model)
# A singular fit suggests an unsupported random-effect structure.
# Inspect design and variance; simplify only with justification.
# For Gaussian LMM fixed-effect comparison use REML=FALSE (ML).
# After selection, optionally refit Gaussian LMM with REML=TRUE for estimates.
# best <- update(best, REML=TRUE)

# 08 MODEL DIAGNOSTICS: LMM / GLM / GLMM -------------------------------
# Gaussian LMM: conditional residual plots and QQ plot.
plot(fitted(model), residuals(model)); abline(h=0, lty=2)
qqnorm(residuals(model)); qqline(residuals(model))
# For supported GLMs/GLMMs (not quasi families), use simulated residuals.
set.seed(123)
sim <- DHARMa::simulateResiduals(fittedModel=model, n=500)
plot(sim)
DHARMa::testUniformity(sim)
DHARMa::testDispersion(sim)
# Count model only when zero counts are possible:
DHARMa::testZeroInflation(sim)
DHARMa::testOutliers(sim)
# NUMBER OF VARIABLES: repeat plotResiduals for every predictor of interest.
DHARMa::plotResiduals(sim, D$PREDICTOR1_NAME)
DHARMa::plotResiduals(sim, D$CATEGORY_NAME)
# p < .05 suggests evidence of a diagnostic problem; evaluate graphical patterns.
# GLM residuals need not be normally distributed or constant variance on
# the original scale. Do not apply ordinary LM assumptions mechanically.
# Approximate dispersion for ordinary Poisson GLM only:
sum(residuals(model, type="pearson")^2) / df.residual(model)
# Much greater than 1 suggests overdispersion; assess with DHARMa.
# If lme4 convergence warnings occur, inspect fit and simplify if appropriate.
# Optional optimizer retry for a glmer model:
# model <- update(model, control=lme4::glmerControl(optimizer="bobyqa", optCtrl=list(maxfun=200000)))

# 09 MODEL SELECTION: AICc ----------------------------------------------
# Use same analysis rows, same response and comparable likelihoods.
# Never compare ordinary AICc for quasi models, REML models with different
# fixed effects, or naively compare models on different response transforms.
# Keep required design covariates and offsets in every candidate model.
# STEP 1: choose ONE baseline model from the appropriate family below.
m0 <- lm(RESPONSE_NAME ~ 1, data=D)
m0 <- glm(RESPONSE_NAME ~ 1, family=Gamma(link="log"), data=D)
m0 <- glm(RESPONSE_NAME ~ 1, family=Gamma(link="inverse"), data=D)
m0 <- glm(RESPONSE_NAME ~ 1, family=binomial(), data=D)
m0 <- glm(RESPONSE_NAME ~ 1, family=poisson(), data=D)
m0 <- MASS::glm.nb(RESPONSE_NAME ~ 1, data=D)
m0 <- lme4::lmer(RESPONSE_NAME ~ 1 + (1 | GROUP_NAME), data=D, REML=FALSE)
m0 <- lme4::glmer(RESPONSE_NAME ~ 1 + (1 | GROUP_NAME), family=binomial(), data=D)
m0 <- lme4::glmer(RESPONSE_NAME ~ 1 + (1 | GROUP_NAME), family=poisson(), data=D)
# STEP 2: bottom-up selection. update preserves family and random effects.
# NUMBER OF VARIABLES: create one candidate per predictor; add/delete lines
# and matching list entries. Each candidate can include multiple terms.
m1 <- update(m0, . ~ . + PREDICTOR1_NAME)
m2 <- update(m0, . ~ . + PREDICTOR2_NAME)
m3 <- update(m0, . ~ . + CATEGORY_NAME)
candidates <- list(null=m0, predictor1=m1, predictor2=m2, category=m3)
stopifnot(length(unique(sapply(candidates, nobs))) == 1)
AICcmodavg::aictab(cand.set=candidates, modnames=names(candidates))
# STEP 3: replace m1 with best supported starting model from step 2.
# Add remaining variables one at a time; do not add the same term twice.
m4 <- update(m1, . ~ . + PREDICTOR2_NAME)
m5 <- update(m1, . ~ . + CATEGORY_NAME)
candidates <- list(base=m1, add_predictor2=m4, add_category=m5)
AICcmodavg::aictab(cand.set=candidates, modnames=names(candidates))
# STEP 4: repeat with best supported model; test justified interactions.
m6 <- update(m5, . ~ . + PREDICTOR2_NAME)
m7 <- update(m5, . ~ . + PREDICTOR1_NAME:CATEGORY_NAME)
candidates <- list(base=m5, extra=m6, interaction=m7)
AICcmodavg::aictab(cand.set=candidates, modnames=names(candidates))
# TOP-DOWN ALTERNATIVE: start from a justified full additive model.
full <- update(m0, . ~ . + PREDICTOR1_NAME + PREDICTOR2_NAME + CATEGORY_NAME)
a <- update(full, . ~ . - PREDICTOR1_NAME)
b <- update(full, . ~ . - PREDICTOR2_NAME)
c <- update(full, . ~ . - CATEGORY_NAME)
candidates <- list(full=full, drop1=a, drop2=b, dropcategory=c)
AICcmodavg::aictab(cand.set=candidates, modnames=names(candidates))
# NUMBER OF VARIABLES: repeat for each removable term. Preserve interaction
# hierarchy: remove interaction before a main effect involved in it.
# Optional automatic AIC stepwise (AIC, NOT AICc; ordinary LM/GLM only):
# step(full, direction="backward")
# Compare nested models if specifically requested:
# anova(m1, m4)               # ordinary LM, F test
# anova(m1, m4, test="Chisq") # nested likelihood GLMs (not quasi)
# Interpretation: smallest AICc is best supported among tested candidates.
# Delta <= 2 indicates close competition, not proof of equivalence.
# Check convergence, assumptions and scientific plausibility before selecting.
# Report competing models and avoid claiming an exhaustive global optimum
# from a greedy bottom-up search.
# STEP 5: choose actual winner (replace m5).
best <- m5
summary(best)
# IMPORTANT: re-run model-specific diagnostic section on best.

# 10 EFFECT SIZES AND 95% CONFIDENCE LIMITS -----------------------------
# Ordinary LM or GLM (coefficients on model/link scale):
coef_table <- broom::tidy(best, conf.int=TRUE, conf.level=.95)
knitr::kable(coef_table, digits=3, caption="Coefficient estimates and 95% confidence intervals")
# For lme4 mixed models (fixed effects; Wald intervals):
coef_table <- broom.mixed::tidy(best, effects="fixed", conf.int=TRUE, conf.level=.95, conf.method="Wald")
knitr::kable(coef_table, digits=3, caption="Fixed-effect estimates and 95% confidence intervals")
# NUMBER OF VARIABLES: automatically includes ALL coefficients, no editing
# needed even for many predictors or multi-level factors.
# For log or logit links ONLY: exponentiate coefficients and intervals.
ratio_table <- transform(coef_table, ratio=exp(estimate), lower95=exp(conf.low), upper95=exp(conf.high))
knitr::kable(ratio_table[, c("term", "ratio", "lower95", "upper95")], digits=3)
# LM: coefficient is response-unit change per predictor unit, adjusted for others.
# Log link: exp(beta) is expected mean/rate ratio per unit.
# Logit link: exp(beta) is odds ratio, not probability ratio.
# Inverse link: do NOT exponentiate. Use response-scale predictions/contrasts.
# CI crossing zero (difference) or one (ratio): insufficient evidence of
# nonzero effect at corresponding level; not proof of no effect.
# Optional CSV export:
write.csv(coef_table, "effect_sizes.csv", row.names=FALSE)

# 11 POST HOC AND MARGINAL MEANS ---------------------------------------
# WHEN TO USE: interpret categorical predictors or interactions.
# One categorical variable (any number of levels):
emm <- emmeans::emmeans(best, ~ CATEGORY_NAME)
summary(emm, type="response", infer=c(TRUE, FALSE), level=.95)
# All pairwise comparisons, Tukey multiplicity adjustment:
summary(pairs(emm, adjust="tukey"), infer=c(TRUE, TRUE), type="response", level=.95)
# Response-scale differences rather than ratios or link-scale differences:
emm_response <- emmeans::regrid(emm, transform="response")
contrasts <- summary(pairs(emm_response, adjust="tukey"), infer=c(TRUE, TRUE), level=.95)
knitr::kable(as.data.frame(contrasts), digits=3)
# Treatment versus control (ensure reference level is correct):
emmeans::contrast(emm, method="trt.vs.ctrl", ref=1)
# NUMBER OF VARIABLES: for two interacting factors, condition on second.
emm2 <- emmeans::emmeans(best, ~ CATEGORY_NAME | CATEGORY2_NAME)
summary(emm2, type="response", infer=c(TRUE, FALSE))
summary(pairs(emm2, adjust="tukey"), infer=c(TRUE, TRUE))
# Three factors: condition on the other two, if justified.
# emmeans::emmeans(best, ~ CATEGORY_NAME | CATEGORY2_NAME * CATEGORY3_NAME)
# Continuous predictor slope by category (link-scale for GLM):
trends <- emmeans::emtrends(best, ~ CATEGORY_NAME, var="PREDICTOR1_NAME")
summary(trends, infer=c(TRUE, TRUE))
pairs(trends, adjust="tukey")
# Predictions at specified numeric values; replace 1, 2, 3 with meaningful values.
emmeans::emmeans(best, ~ CATEGORY_NAME | PREDICTOR1_NAME, at=list(PREDICTOR1_NAME=c(1,2,3)), type="response")
# NOTE: emmeans averages over some variables and holds others at reference
# values; inspect output and report these choices. Mixed-model predictions
# generally represent fixed-effect estimates, not individual random effects.

# 12 VISUALIZE FITTED EFFECTS WITH 95% CIs ------------------------------
# Continuous predictor:
p <- ggeffects::ggpredict(best, terms="PREDICTOR1_NAME [all]", ci_level=.95)
plot(p) + ggplot2::labs(x="PREDICTOR_LABEL_NAME (units)", y="RESPONSE_LABEL_NAME (units)") + ggplot2::theme_classic()
# Categorical predictor:
p <- ggeffects::ggpredict(best, terms="CATEGORY_NAME", ci_level=.95)
plot(p) + ggplot2::labs(x="Treatment", y="Predicted response") + ggplot2::theme_classic()
# Two variables: first is x-axis, second is grouping/color.
p <- ggeffects::ggpredict(best, terms=c("PREDICTOR1_NAME [all]", "CATEGORY_NAME"), ci_level=.95)
plot(p) + ggplot2::theme_classic()
# Two categorical predictors:
p <- ggeffects::ggpredict(best, terms=c("CATEGORY_NAME", "CATEGORY2_NAME"), ci_level=.95)
plot(p) + ggplot2::theme_classic()
# Three variables: first x, second grouping, third typically panels.
p <- ggeffects::ggpredict(best, terms=c("PREDICTOR1_NAME [all]", "CATEGORY_NAME", "CATEGORY2_NAME"), ci_level=.95)
plot(p) + ggplot2::theme_classic()
# NUMBER OF VARIABLES: for additive models plot each retained predictor
# separately; for interactions plot jointly. Do not cram all predictors
# into one plot. Use meaningful values/units and label response scale.
# Raw exploratory figures (NOT a replacement for fitted-effect plots):
ggplot2::ggplot(D, ggplot2::aes(x=PREDICTOR1_NAME, y=RESPONSE_NAME)) + ggplot2::geom_point() + ggplot2::theme_classic()
ggplot2::ggplot(D, ggplot2::aes(x=CATEGORY_NAME, y=RESPONSE_NAME)) + ggplot2::geom_boxplot() + ggplot2::theme_classic()
# If response was shifted, subtract documented shift from response-scale
# predictions AND limits; if log-transformed Gaussian, naive exp gives
# geometric mean/median under assumptions, not arithmetic mean.

# 13 OPTIONAL PREDICTIVE VALIDATION ------------------------------------
# AICc assesses relative expected information loss, not held-out accuracy.
# If asked for predictive accuracy: example independent-row Gaussian LM.
# Do not randomly split rows from the same dependent group across sets.
set.seed(123)
idx <- sample(seq_len(nrow(D)), size=floor(.8*nrow(D)))
train <- D[idx, , drop=FALSE]
test <- D[-idx, , drop=FALSE]
fit <- lm(RESPONSE_NAME ~ PREDICTOR1_NAME + CATEGORY_NAME, data=train)
pred <- predict(fit, newdata=test)
sqrt(mean((test$RESPONSE_NAME-pred)^2)) # RMSE
mean(abs(test$RESPONSE_NAME-pred)) # MAE
# NOTE: all test factor levels must occur in training. Select models
# on training data only when estimating held-out performance.

# 14 INTERPRETATION CHECKLIST ------------------------------------------
# Write YOUR OWN interpretation on the exam. Address:
# - Response and biological question; sample size and exclusions.
# - Chosen model family/link and design-based random effects.
# - Which assumptions appear met, violated, or cannot be established.
# - Model comparison method, AICc, delta AICc and close competitors.
# - Selected predictors; direction, magnitude, units, 95% CIs.
# - Reference category; adjusted pairwise comparisons if appropriate.
# - For interaction, describe conditional slopes/contrasts.
# - Biological meaning; do not confuse association with causation.
# - Model limitations and any warning or unresolved diagnostic issue.

# 15 R MARKDOWN / WORD SUBMISSION --------------------------------------
# Create an R Markdown document in RStudio with Word output.
# YAML header (remove leading # signs when placing in Rmd):
# ---
# title: "BIO 620 Exam"
# author: "YOUR NAME"
# output: word_document
# ---
# Add code inside R chunks, with interpretations between chunks.
# Example chunk markers (remove leading #):
# ```{r setup, include=FALSE}
# knitr::opts_chunk$set(echo=TRUE, error=FALSE)
# ```
# Knit early to catch errors. A clean knit starts a new R session.
# Do not rely on objects created only in the console.
# Put selected code in correct execution order. Do not paste all alternative
# models into a single executable chunk. Use unique chunk labels.
# rmarkdown::render("RMD_NAME.Rmd", output_format="word_document")

# 16 DEBUGGING --------------------------------------------------------
# object not found: check spelling, capitalization, data frame, chunk order.
# could not find function: install/load package or use package::function.
# cannot open file: getwd(), list.files(), correct file path.
# contrasts can be applied only to factors with 2 or more levels:
# inspect levels after filtering and droplevels(); remove constant factor.
# missing values / different nobs: rebuild common complete-case data D.
# non-positive values for Gamma: check response range and family choice.
# non-integer counts: reconsider count model or inspect data entry.
# fitted probabilities 0 or 1: investigate separation in logistic model.
# singular/convergence warnings: inspect design, scale, simplify as justified.
# aliased coefficients: inspect redundancy, sparse cells, rank deficiency.
# alias(model) # ordinary LM
# model selection failure: check comparable likelihoods, nobs, convergence,
# and sufficient sample size relative to estimated parameters.
# ggpredict/emmeans failure: check term is present in final model and spelling.
# Rmd knit failure: read first error, run chunks in order in fresh session.
# ======================================================================

# 17 QUICK GUIDE: HOW TO CREATE AND SUBMIT THE RMD -----------------------
# 1. In RStudio: File > New File > R Markdown.
#    Enter title and author, select Word, then click OK.
# 2. Save as RMD_NAME.Rmd in the same folder as the CSV file.
#    Delete the sample text/code below the YAML header.
#    Your header should look like this (without the leading #):
# ---
# title: "BIO 620 Exam"
# author: "YOUR NAME"
# output: word_document
# ---
# 3. Insert an R code chunk with Ctrl+Alt+I (Windows/Linux) or
#    Cmd+Option+I (Mac), or type the chunk markers manually.
#    Example (remove the leading # from each of the next three lines):
# ```{r setup, include=FALSE}
# knitr::opts_chunk$set(echo=TRUE, error=FALSE)
# ```
#    Put selected code from this bank inside R chunks, not the entire bank.
#    Use a separate chunk for each step; chunk labels must be unique.
#    Write section headings and your own interpretations OUTSIDE chunks.
# 4. Suggested Rmd order:
#    ## Data import and preparation
#    ## Exploratory plots
#    ## Initial model and assumption tests
#    ## Model selection
#    ## Final model and assumption tests
#    ## Effect sizes and 95% confidence intervals
#    ## Post hoc comparisons (if applicable)
#    ## Effect plots
#    ## Interpretation and conclusion
# 5. Include library() calls where needed, or use package::function().
#    Install required packages before the exam, not in the Rmd.
#    Include the data import and all object definitions in the Rmd itself.
#    Objects created only in the console will not be available on knitting.
#    Keep echo=TRUE for analysis chunks so the submitted Word shows code.
# 6. Click Knit > Knit to Word. If it fails, fix the first reported error
#    and check that chunks run in order. Knit again.
#    Alternatively run in the console:
#    rmarkdown::render("RMD_NAME.Rmd", output_format="word_document")
# 7. Open the resulting RMD_NAME.docx and verify code, output, tables, plots,
#    and written interpretations are present. Submit the DOCX on Moodle.
#    Retain the .Rmd source and submit it too if instructed.
# ======================================================================
