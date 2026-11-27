### ##################################################
### LITHUANIA SEABIRD BYCATCH ANALYSIS - GLMM EVALUATION OF KITES AND NIGHT FISHING
### written by steffen.oppel@vogelwarte.ch
### ##################################################

## goal: test whether kites and night fishing reduce seabird bycatch, using a GLMM
## that respects the experimental design (2-4 sets per trip, treatments mostly
## assigned WITHIN trips) and an error distribution chosen from the data.
##
## WHY A GLMM (and not the GLMs in LTU_bycatch_analysis_GLM_comparison.R):
##  - sets from the same trip share weather, location, bird density and skipper,
##    so they are not independent. Ignoring this inflates apparent overdispersion
##    and zero-inflation and makes SEs too small/large depending on the term.
##  - kites vary within trips for 269 of 274 trips, so a trip random intercept turns
##    the analysis into an (approximately) paired comparison, which is the strongest
##    inference the design allows.
##  - in exploratory fits, adding (1|Trip_ID) reduced AIC by ~60 units relative to the
##    equivalent NB GLM, and removed most of the "overdispersion" in the Poisson model.
##
## KNOWN DATA ISSUE - COMPLETE SEPARATION:
##  - no bycatch was recorded in any of the 48 sets that were both night AND kite.
##    A night*kite interaction is therefore not estimable by maximum likelihood
##    (estimate -> -Inf, SE ~ 6000). We (a) test the interaction by likelihood ratio,
##    (b) fit it with a weakly informative normal(0, 3) prior on fixed effects as a
##    penalised check, and (c) use the additive model (night + kite) for inference,
##    which estimates the combined effect as the product of the two effects.
##
## REQUIRES: glmmTMB >= 1.1.10 (for the 'priors' argument), DHARMa, emmeans, MASS, performance
## NB: DHARMa's plotResiduals() may print harmless 'newton ... step failure' warnings (from qgam)


I've written a new script, LTU_bycatch_analysis_GLMM.R, and run it end to end on the current data. The model it picks is a negative binomial (NB2) GLMM with a random intercept for Trip_ID: bycatch ~ night + kite + scaled log(Effort) + (1|Trip_ID).

Why this model
The trip random effect matters most. There are 274 trips with 2–4 sets each, and in 269 of them kites were used in some sets and not others. The random effect therefore turns the analysis into a near-paired comparison. Adding it improves AIC by about 68 units over the same model without it. Much of the overdispersion and zero-inflation you saw in the plain GLMs comes from bycatch being concentrated in a few trips: only 45 of 274 trips had any bycatch.
How the error distribution is chosen. The script compares Poisson, NB2, NB1, zero-inflated Poisson, zero-inflated NB2, hurdle NB2 and a Poisson-lognormal model, all with the trip random effect. It keeps the lowest AIC among models that pass the DHARMa dispersion and uniformity tests. I didn't use AIC alone because the Poisson-lognormal has the lowest AIC (ΔAIC −21) but fails both the uniformity and zero tests: its per-observation random effect absorbs nearly everything. With the random effect in, the zero-inflated and hurdle models are not needed.
The night × kite interaction can't be estimated normally. None of the 48 sets that were both at night and with kites caught any birds, so the interaction estimate runs off to −17 with SE ≈ 6000. The likelihood ratio test gives p = 0.22, and refitting with a weakly informative normal(0, 3) prior gives an interaction of −1.6 ± 1.9. So the main model is additive: the combined effect is the night effect times the kite effect.
Season isn't needed (likelihood ratio test p = 0.94). An effort offset in place of the effort covariate gives almost the same AIC and is included as a sensitivity check.
Results (NB2 GLMM)
Effect	Bycatch reduction	95% CI	p
Kites	75%	53–87%	<0.001
Night setting	75%	1–94%	0.048
Kites + night	94%	70–99%	<0.001
Kites: the result is strong and stable across every model variant.
Night setting: the effect is just significant and imprecise. Night only varies within a trip for 56 trips, so the estimate relies mostly on comparing different trips. It is the result most sensitive to how the model is set up: p = 0.054 under the Poisson GLMM and 83% reduction with the effort offset.
Outputs
The script saves to output/GLMM_*:

the table comparing distributions
effect sizes
the sensitivity table and plot
DHARMa diagnostics
predicted bycatch per set, shown against the raw means
The predicted means are averaged over all sets, so they can be compared with the raw means and your bootstrap estimates. The "typical trip" predictions from emmeans are much lower and shouldn't be compared directly with them.

Things to know
R version workaround: your glmmTMB (1.1.15) needs R ≥ 4.4 for its summary() to work, and you're on R 4.3.2. I added a one-line fix at the top of the script so it runs.
Harmless warnings: DHARMa's residual plots print some "newton … step failure" warnings, which you can ignore.
Narrower confidence intervals than the bootstrap: the intervals on the predicted means only include uncertainty in the fixed effects. Resampling whole trips, as your bootstrap script does, would capture the full uncertainty.
Night definition: I kept the same night and kite definitions as your GLM script (night = TrialType2hSS). You could re-run it with the 3-hour night definition as a robustness check.


### Load libraries
library(tidyverse)
library(data.table)
library(glmmTMB)
library(DHARMa)
library(emmeans)
filter<-dplyr::filter
select<-dplyr::select

## glmmTMB >= 1.1.13 uses base R's `%||%`, which only exists from R 4.4.0 onwards.
## On older R versions summary() fails with 'could not find function "%||%"'.
if (!exists("%||%", baseenv())) `%||%` <- function(a, b) if (is.null(a)) b else a



# 1.    DATA IMPORT AND MANIPULATION -------------------------------

try(setwd("C:\\STEFFEN\\RSPB\\Marine\\Bycatch\\GillnetBycatch\\Analysis\\Lithuania"), silent=T)
try(setwd("C:\\STEFFEN\\OneDrive - THE ROYAL SOCIETY FOR THE PROTECTION OF BIRDS\\STEFFEN\\RSPB\\Marine\\Bycatch\\GillnetBycatch\\Analysis\\Lithuania"), silent=T)

data<-readRDS("data/LIT_bycatch_data_formatted.rds")

## same treatment definitions as in LTU_bycatch_analysis_GLM_comparison.R
## night = set during darkness (2 hrs after sunset definition), kite = kite deployed
data <- data %>%
  mutate(night = factor(if_else(TrialType2hSS=="Night",1,0)),
         kite  = factor(if_else(Trial_type_by_fishermen=="Kites",1,0)),
         treatment = factor(case_when(night=="0" & kite=="0" ~ "control",
                                      night=="1" & kite=="0" ~ "night",
                                      night=="0" & kite=="1" ~ "kite",
                                      TRUE ~ "night_kite"),
                            levels = c("control","kite","night","night_kite")),
         Trip_ID = factor(Trip_ID),
         Season  = factor(Season),
         obs     = factor(seq_len(n())),             ## observation-level RE (Poisson-lognormal)
         logEffort = log(Effort),                     ## for offset sensitivity analysis
         sc_logEffort = as.numeric(scale(log(Effort))) ## centred & scaled covariate
  )

## keep scaling constants so that predictions can be made at any effort
logEffort_mean <- mean(log(data$Effort))
logEffort_sd   <- sd(log(data$Effort))



# 2.    EXPLORE DESIGN AND RESPONSE -------------------------------

## 2.1. replication and clustering -------
table(table(data$Trip_ID))                   ## number of sets per trip
table(data$Season, data$treatment)

## is the treatment varied within trips? (2 = varies within trip)
table(tapply(as.numeric(as.character(data$kite)),  data$Trip_ID, function(x) length(unique(x))))
table(tapply(as.numeric(as.character(data$night)), data$Trip_ID, function(x) length(unique(x))))
## -> kite is almost always within-trip (paired); night is within-trip for ~1/5 of trips,
##    so the night effect relies partly on between-trip comparisons and will be less precise.

## 2.2. bycatch by treatment - note zero bycatch in night_kite (complete separation) -------
data %>%
  group_by(treatment) %>%
  summarise(n_sets = n(),
            sets_with_bycatch = sum(bycatch > 0),
            total_bycatch = sum(bycatch),
            mean_bycatch = mean(bycatch))

## 2.3. how clustered is bycatch among trips? -------
trip_sums <- tapply(data$bycatch, data$Trip_ID, sum)
cat("Trips with any bycatch:", sum(trip_sums > 0), "of", length(trip_sums), "\n")
cat("Mean =", mean(data$bycatch), " Variance =", var(data$bycatch),
    " Proportion zeros =", mean(data$bycatch == 0), "\n")



# 3.    SELECT ERROR DISTRIBUTION -------------------------------
## All candidate models share the same fixed effects (additive treatment effects +
## effort) and a trip random intercept, so only the error distribution differs.
## Fixed-effect structure is examined afterwards (Section 4) with the chosen family.

f_base <- bycatch ~ night + kite + sc_logEffort + (1|Trip_ID)

candidates <- list(
  NB2_GLM_noRE  = glmmTMB(bycatch ~ night + kite + sc_logEffort, family = nbinom2, data = data),  ## reference: no trip RE
  Poisson       = glmmTMB(f_base, family = poisson,  data = data),
  NB2           = glmmTMB(f_base, family = nbinom2,  data = data),   ## variance = mu + mu^2/theta
  NB1           = glmmTMB(f_base, family = nbinom1,  data = data),   ## variance = mu * (1 + phi)
  PoisLogNormal = glmmTMB(update(f_base, . ~ . + (1|obs)), family = poisson, data = data),
  ZIP           = glmmTMB(f_base, ziformula = ~1, family = poisson,  data = data),
  ZINB2         = glmmTMB(f_base, ziformula = ~1, family = nbinom2,  data = data),
  HurdleNB2     = glmmTMB(f_base, ziformula = ~1, family = truncated_nbinom2, data = data)
)


## 3.1. AIC and simulation-based (DHARMa) residual diagnostics for each candidate -------
diagnose <- function(m, name, nsim = 1000) {
  res <- simulateResiduals(m, n = nsim, seed = 1234)
  zi  <- testZeroInflation(res, plot = FALSE)
  data.frame(
    model        = name,
    df           = attr(logLik(m), "df"),
    AIC          = AIC(m),
    converged    = m$fit$convergence == 0,
    pdHess       = isTRUE(m$sdr$pdHess),
    disp_ratio   = unname(testDispersion(res, plot = FALSE)$statistic),
    disp_p       = testDispersion(res, plot = FALSE)$p.value,
    unif_p       = testUniformity(res, plot = FALSE)$p.value,
    zero_ratio   = unname(zi$statistic),   ## observed / simulated zeros
    zero_p       = zi$p.value
  )
}

DIST_TABLE <- imap_dfr(candidates, diagnose) %>%
  mutate(dAIC = AIC - min(AIC),
         passes_checks = converged & pdHess & disp_p > 0.05 & unif_p > 0.05) %>%
  arrange(AIC)
DIST_TABLE
fwrite(DIST_TABLE, "output/GLMM_distribution_comparison.csv")


## 3.2. choose the distribution -------
## Rule: lowest AIC among models that converged and pass the DHARMa dispersion
## and uniformity (KS) tests. AIC alone is NOT sufficient here: in exploratory runs
## the Poisson-lognormal model had the lowest AIC, but its observation-level RE
## (SD ~ 4.7) absorbs nearly all variation, and its residuals fail the uniformity
## and zero tests, i.e. it overfits rather than describes the data better.
## The no-RE GLM is a reference only and is excluded from selection.
## Expected outcome with the 2019-2024 data: NB2 GLMM (Poisson GLMM ~7 AIC units worse).

best_family <- DIST_TABLE %>%
  filter(passes_checks, model != "NB2_GLM_noRE") %>%
  slice_min(AIC, n = 1) %>%
  pull(model)
cat("Selected error distribution:", best_family, "\n")

## inspect the residuals of the main contenders visually
for (nm in unique(c(best_family, "Poisson", "NB2", "PoisLogNormal"))) {
  plot(simulateResiduals(candidates[[nm]], n = 1000, seed = 1234), title = nm)
}

## helper: refit any formula with the selected family
fit_best <- function(formula, ...) {
  switch(best_family,
         Poisson       = glmmTMB(formula, family = poisson, data = data, ...),
         NB2           = glmmTMB(formula, family = nbinom2, data = data, ...),
         NB1           = glmmTMB(formula, family = nbinom1, data = data, ...),
         PoisLogNormal = glmmTMB(update(formula, . ~ . + (1|obs)), family = poisson, data = data, ...),
         ZIP           = glmmTMB(formula, ziformula = ~1, family = poisson, data = data, ...),
         ZINB2         = glmmTMB(formula, ziformula = ~1, family = nbinom2, data = data, ...),
         HurdleNB2     = glmmTMB(formula, ziformula = ~1, family = truncated_nbinom2, data = data, ...))
}



# 4.    SELECT FIXED-EFFECT STRUCTURE -------------------------------

m_add     <- fit_best(bycatch ~ night + kite + sc_logEffort + (1|Trip_ID))
m_int     <- fit_best(bycatch ~ night * kite + sc_logEffort + (1|Trip_ID))
m_season  <- fit_best(bycatch ~ night + kite + sc_logEffort + Season + (1|Trip_ID))
m_offset  <- fit_best(bycatch ~ night + kite + offset(logEffort) + (1|Trip_ID))

## 4.1. interaction: not estimable by ML (separation) - LRT and penalised fit -------
summary(m_int)$coefficients$cond       ## night1:kite1 estimate ~ -17, SE in the 1000s
anova(m_add, m_int)                    ## LRT for the interaction

## weakly informative prior (normal(0,3) on log scale = 95% of mass within a
## factor of ~360 up or down) regularises the separated term without dominating data
m_int_prior <- fit_best(bycatch ~ night * kite + sc_logEffort + (1|Trip_ID),
                        priors = data.frame(prior = "normal(0,3)", class = "fixef"))
summary(m_int_prior)$coefficients$cond
## -> interaction is small relative to its uncertainty: no evidence that the
##    combination differs from the product of the separate effects -> use additive model

## 4.2. season (4 levels, too few for a random effect -> fixed) -------
anova(m_add, m_season)

## 4.3. effort as estimated covariate vs fixed offset -------
## an offset assumes bycatch is exactly proportional to net area x soak time.
## Because soak time is partly altered by the night treatment, the estimated
## covariate is the default; the offset model is reported as a sensitivity check.
AIC(m_add, m_offset)
fixef(m_add)$cond["sc_logEffort"] / logEffort_sd   ## slope on log(Effort); 1 = proportional

AIC(m_add, m_int, m_season, m_offset) %>% mutate(dAIC = AIC - min(AIC)) %>% arrange(AIC)



# 5.    FINAL MODEL AND VALIDATION -------------------------------

m_final <- m_add
summary(m_final)

## 5.1. residual diagnostics -------
res_final <- simulateResiduals(m_final, n = 1000, seed = 1234)
plot(res_final)
testDispersion(res_final)
testZeroInflation(res_final)
testOutliers(res_final, type = "bootstrap")
plotResiduals(res_final, form = data$treatment)    ## residuals by treatment
plotResiduals(res_final, form = data$Season)       ## no residual season pattern?
plotResiduals(res_final, form = data$sc_logEffort)

## temporal autocorrelation within seasons (aggregated by trip)
res_trip <- recalculateResiduals(res_final, group = data$Trip_ID)
trip_month <- tapply(data$Month, data$Trip_ID, function(x) x[1])
plotResiduals(res_trip, form = factor(trip_month))

jpeg("output/GLMM_final_model_DHARMa.jpg", width = 1100, height = 550)
plot(res_final)
dev.off()

## 5.2. random-effect variance (how clustered is bycatch among trips?) -------
VarCorr(m_final)
performance::icc(m_final)   ## may warn for NB models - interpret with care



# 6.    EFFECT SIZES: PERCENT REDUCTION IN BYCATCH -------------------------------
## exp(beta) = multiplicative change in expected bycatch for a given trip;
## % reduction = (1 - exp(beta)) * 100. Combined effect = exp(b_night + b_kite).

effect_table <- function(m, model_name) {
  b <- fixef(m)$cond
  V <- vcov(m)$cond
  L <- rbind(kite       = as.numeric(names(b) == "kite1"),
             night      = as.numeric(names(b) == "night1"),
             night_kite = as.numeric(names(b) %in% c("kite1","night1")))
  est <- drop(L %*% b)
  se  <- sqrt(diag(L %*% V %*% t(L)))
  data.frame(model = model_name,
             effect = rownames(L),
             rate_ratio = exp(est),
             rr_lcl = exp(est - 1.96 * se),
             rr_ucl = exp(est + 1.96 * se),
                      p_value = 2 * pnorm(-abs(est / se)),
             row.names = NULL) %>%
    mutate(pct_reduction = (1 - rate_ratio) * 100,
           pct_red_lcl   = (1 - rr_ucl) * 100,
           pct_red_ucl   = (1 - rr_lcl) * 100)
}

EFFECTS <- effect_table(m_final, paste(best_family, "GLMM"))
EFFECTS

## profile-likelihood CIs as a check on the Wald intervals (slower)
exp(confint(m_final, parm = c("night1","kite1"), method = "profile"))



# 7.    PREDICTED BYCATCH PER SET -------------------------------
## Two kinds of prediction - they answer different questions:
##  (a) CONDITIONAL: expected bycatch for a 'typical' trip (trip RE = 0) at mean effort.
##      Because bycatch is heavily concentrated in a few trips (large RE variance),
##      this is much lower than the raw mean - it is NOT comparable to raw means.
##  (b) AVERAGE (counterfactual): every observed set is predicted under each treatment,
##      including its own trip RE, and averaged. This is comparable to the raw means
##      and to the bootstrap estimates in LTU_bycatch_analysis_bootstrap_comparison.R.

## 7.1. conditional predictions -------
PRED_COND <- emmeans(m_final, ~ night + kite, type = "response",
                     at = list(sc_logEffort = 0)) %>%
  as.data.frame()
PRED_COND

## 7.2. average counterfactual predictions -------
newdat_cf <- map_dfr(levels(data$treatment), function(tr) {
  data %>% mutate(night = factor(if_else(tr %in% c("night","night_kite"), "1", "0"), levels = c("0","1")),
                  kite  = factor(if_else(tr %in% c("kite","night_kite"),  "1", "0"), levels = c("0","1")),
                  cf_treatment = tr)
})
## CIs by simulating fixed effects from their sampling distribution (keeps all
## predictions positive, unlike delta-method CIs on the response scale)
beta_hat <- fixef(m_final)$cond
X_cf     <- model.matrix(~ night + kite + sc_logEffort, data = newdat_cf)
re_part  <- predict(m_final, newdata = newdat_cf, type = "link", re.form = NULL) -
            drop(X_cf %*% beta_hat)                         ## each set's trip RE
set.seed(1234)
beta_sim <- MASS::mvrnorm(4000, mu = beta_hat, Sigma = vcov(m_final)$cond)
mu_sim   <- exp(X_cf %*% t(beta_sim) + re_part)              ## sets x simulations
avg_sim  <- apply(mu_sim, 2, function(x) tapply(x, newdat_cf$cf_treatment, mean))

PRED_AVG <- data.frame(treatment = rownames(avg_sim),
                       mean = tapply(exp(X_cf %*% beta_hat + re_part), newdat_cf$cf_treatment, mean)[rownames(avg_sim)],
                       lcl  = apply(avg_sim, 1, quantile, 0.025),
                       ucl  = apply(avg_sim, 1, quantile, 0.975)) %>%
  left_join(data %>% group_by(treatment) %>% summarise(raw_mean = mean(bycatch), n = n()) %>%
              mutate(treatment = as.character(treatment)),
            by = "treatment")
rownames(PRED_AVG) <- NULL
PRED_AVG
## NB: these CIs propagate fixed-effect uncertainty only (trip REs held at their
## estimates). For full uncertainty use a parametric bootstrap (simulate + refit)
## or resample whole trips, as in LTU_bycatch_analysis_bootstrap_comparison.R.

fwrite(EFFECTS,  "output/GLMM_effect_sizes.csv")
fwrite(PRED_AVG, "output/GLMM_predicted_bycatch_per_set.csv")



# 8.    SENSITIVITY: ARE CONCLUSIONS ROBUST TO MODEL CHOICES? -------------------------------
## compare kite / night / combined effects across distributions and specifications

SENS <- bind_rows(
  effect_table(m_final,                    paste(best_family, "GLMM (final)")),
  effect_table(candidates$Poisson,         "Poisson GLMM"),
  effect_table(candidates$NB2,             "NB2 GLMM"),
  effect_table(candidates$NB2_GLM_noRE,    "NB2 GLM (no trip RE)"),
  effect_table(m_offset,                   paste(best_family, "GLMM, effort offset")),
  effect_table(m_season,                   paste(best_family, "GLMM + season")),
  effect_table(m_int_prior,                paste(best_family, "GLMM, interaction + N(0,3) prior"))
) %>%
  ## the interaction model's 'night_kite' row omits the interaction term - drop it
  filter(!(grepl("interaction", model) & effect == "night_kite"))
rownames(SENS) <- NULL
SENS
fwrite(SENS, "output/GLMM_sensitivity_effects.csv")



# 9.    PLOTS -------------------------------

plot_theme <- theme(panel.background=element_rect(fill="white", colour="black"),
                    axis.text.x=element_text(size=14, color="black"),
                    axis.text.y=element_text(size=14, color="black"),
                    axis.title=element_text(size=18),
                    axis.title.y=element_text(margin=margin(0,15,0,0)),
                    axis.title.x=element_text(margin=margin(15,0,0,0)),
                    strip.text=element_text(size=16, color="black"),
                    strip.background=element_rect(fill="white", colour="black"),
                    panel.grid.major = element_blank(),
                    panel.grid.minor = element_blank())

## 9.1. percent reduction relative to control -------
ggplot(EFFECTS, aes(x = factor(effect, levels = c("kite","night","night_kite")),
                    y = pct_reduction)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = pct_red_lcl, ymax = pct_red_ucl), width = 0.15) +
  scale_y_continuous(limits = c(NA, 100)) +
  labs(x = "Mitigation measure", y = "Reduction in bycatch rate (%)") +
  plot_theme
ggsave("output/GLMM_percent_reduction.jpg", width = 8, height = 6)

## 9.2. sensitivity of effect sizes across model choices -------
ggplot(SENS, aes(x = model, y = rate_ratio)) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_point(size = 2.5) +
  geom_errorbar(aes(ymin = rr_lcl, ymax = rr_ucl), width = 0.2) +
  scale_y_log10() +
  coord_flip() +
  facet_wrap(~ effect) +
  labs(x = "", y = "Rate ratio relative to control (log scale)") +
  plot_theme
ggsave("output/GLMM_sensitivity_effects.jpg", width = 13, height = 6)

## 9.3. predicted vs raw mean bycatch per set -------
ggplot(PRED_AVG, aes(x = treatment)) +
  geom_point(aes(y = mean), size = 3) +
  geom_errorbar(aes(ymin = lcl, ymax = ucl), width = 0.15) +
  geom_point(aes(y = raw_mean), shape = 4, size = 3, colour = "red") +
  labs(x = "Treatment", y = "Mean bycatch per set\n(points = GLMM, red x = raw mean)") +
  plot_theme
ggsave("output/GLMM_predicted_bycatch.jpg", width = 8, height = 6)
