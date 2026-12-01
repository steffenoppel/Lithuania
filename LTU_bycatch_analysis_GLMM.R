### ##################################################
### LITHUANIA SEABIRD BYCATCH ANALYSIS - GLMM EVALUATION OF KITES AND NIGHT FISHING
### written by steffen.oppel@vogelwarte.ch
### ##################################################

## testing whether kites and night fishing reduce seabird bycatch and affect fish catch
## error distribution chosen from the data to fit a GLMM with captain and season as random effects to account for repeated measurements
## Trip_ID as random intercept does not work with night fishing because trips can not include night and other sets
## KNOWN DATA ISSUE: no bycatch was recorded in any of the 48 sets that were both night AND kite.  A night*kite interaction is therefore not estimable by maximum likelihood
## test the interaction by likelihood ratio, then fit it with a weakly informative normal(0, 3) prior on fixed effects as a penalised check, and use the additive model (night + kite) for inference

# The script compares Poisson, NB2, NB1, zero-inflated Poisson, zero-inflated NB2, hurdle NB2 and a Poisson-lognormal model, all with captain and season random effects.
# Assumptions are checked with DHARMa to test for dispersion and uniformity
# With a random Trip_ID effect, the zero-inflated and hurdle models are not needed
# Narrower confidence intervals than the bootstrap: the intervals on the predicted means only include uncertainty in the fixed effects


### Load libraries
rm(list=ls())
gc()
library(tidyverse)
library(data.table)
library(glmmTMB)
library(DHARMa)
library(emmeans)
filter<-dplyr::filter
select<-dplyr::select

## glmmTMB >= 1.1.13 uses base R's `%||%`, which only exists from R 4.4.0 onwards
if (!exists("%||%", baseenv())) `%||%` <- function(a, b) if (is.null(a)) b else a



# 1.    DATA IMPORT AND MANIPULATION -------------------------------
# data have been prepared in 'LTU_bycatch_data_prep.r', where captains are assigned random numbers to preserve anonymity

try(setwd("C:\\STEFFEN\\RSPB\\Marine\\Bycatch\\GillnetBycatch\\Analysis\\Lithuania"), silent=T)
try(setwd("C:\\STEFFEN\\OneDrive - THE ROYAL SOCIETY FOR THE PROTECTION OF BIRDS\\STEFFEN\\RSPB\\Marine\\Bycatch\\GillnetBycatch\\Analysis\\Lithuania"), silent=T)
data<-readRDS("data/LIT_bycatch_data_formatted.rds")

## fix the data to have 4 factor level treatments using the night definition of 2 hrs after sunset definition
data <- data %>%
  mutate(night = factor(if_else(TrialType2hSS=="Night",1,0)),
         kite  = factor(if_else(Trial_type_by_fishermen=="Kites",1,0)),
         treatment = factor(case_when(night=="0" & kite=="0" ~ "control",
                                      night=="1" & kite=="0" ~ "night",
                                      night=="0" & kite=="1" ~ "kite",
                                      TRUE ~ "night_kite"),
                            levels = c("control","kite","night","night_kite")),
         Trip_ID = factor(Trip_ID),
         CAPT_ID = factor(CAPT_ID),
         Season  = factor(Season),
         logEffort = log(Effort),                     ## for offset sensitivity analysis
         sc_logEffort = as.numeric(scale(log(Effort))) ## centred & scaled covariate of effort to help with numerical integration
  )

## save the scaling constants so that predictions can be converted back into estimated bycatch at real effort levels
logEffort_mean <- mean(log(data$Effort))
logEffort_sd   <- sd(log(data$Effort))



# 2.    EXPLORE DATA DISTRIBUTION AND SAMPLE SIZES -------------------------------

## 2.1. clustering by captain and season -------
table(data$CAPT_ID)                   ## number of sets per captain
table(data$Season, data$CAPT_ID)  ## some captains only collaborated in some seasons
table(data$treatment, data$CAPT_ID) ## most captains performed all treatments
table(data$Season, data$treatment) ## all treatments occurred in all seasons


## 2.2. checking where bycatch occurs by treatment -------
# raw data summary shows massive difference in mean bycatch per set - now we need to show that statistically
data %>%
  group_by(treatment) %>%
  summarise(n_sets = n(),
            sets_with_bycatch = sum(bycatch > 0),
            total_bycatch = sum(bycatch),
            mean_bycatch = mean(bycatch))

# raw data summary shows little difference in fish catch
data %>%
  group_by(treatment) %>%
  summarise(n_sets = n(),
            mean_bycatch = mean(catch))

## 2.3. how clustered is bycatch among captains? -------
tapply(data$bycatch, data$CAPT_ID, sum)




# 3.    SELECT ERROR DISTRIBUTION -------------------------------
## All candidate models share the same fixed effects (additive treatment effects + effort) and captain and season random intercepts, so only the error distribution differs.
## Fixed-effect structure is selected in Section 4 with the most supported distribution

f_base <- bycatch ~ night + kite + sc_logEffort + (1|CAPT_ID/Season) #+ (1|Trip_ID)  a random trip effect obviates the need for zero-inflation but leads to overfitting

candidates <- list(
  NB2_GLM_noRE  = glmmTMB(bycatch ~ night + kite + sc_logEffort, family = nbinom2, data = data),  ## reference: no captain random effect
  Poisson       = glmmTMB(f_base, family = poisson,  data = data),
  NB2           = glmmTMB(f_base, family = nbinom2,  data = data),   ## variance = mu + mu^2/theta
  NB1           = glmmTMB(f_base, family = nbinom1,  data = data),   ## variance = mu * (1 + phi)
  PoisLogNormal = glmmTMB(f_base, family = poisson, data = data),  ## without trip level random effect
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
fwrite(DIST_TABLE, "output/GLMM_error_distribution_comparison.csv")

## inspect the residuals of the main contenders visually - all pass
for (nm in unique(c("NB2", "ZINB2", "NB1","NB2_GLM_noRE"))) {
  plot(simulateResiduals(candidates[[nm]], n = 1000, seed = 1234), title = nm)
}


## 3.2. choose the distribution -------
## Rule: lowest AIC among models that converged and pass the DHARMa dispersion and uniformity (KS) tests. AIC alone is NOT sufficient here: in exploratory runs
## Poisson-lognormal model has the lowest AIC, but its trip-level random effect absorbs nearly all variation, i.e. it overfits rather than describes the data better.

DIST_TABLE %>%
  filter(passes_checks, model != "NB2_GLM_noRE") %>%
  arrange(AIC)




# 4.    SELECT FIXED-EFFECT STRUCTURE -------------------------------

m_add     <- glmmTMB(bycatch ~ night + kite + sc_logEffort  + (1|CAPT_ID/Season), family = nbinom2, data = data)
m_int     <- glmmTMB(bycatch ~ night * kite + sc_logEffort  + (1|CAPT_ID/Season), family = nbinom2, data = data)
m_season  <- glmmTMB(bycatch ~ night + kite + sc_logEffort + Season  + (1|CAPT_ID), family = nbinom2, data = data)
m_offset  <- glmmTMB(bycatch ~ night + kite + offset(logEffort)  + (1|CAPT_ID/Season), family = nbinom2, data = data)

## 4.1. interaction not estimable by ML (separation) - check whether it is much better than additive model (NO) -------
summary(m_int)$coefficients$cond       ## night1:kite1 estimate ~ -15, SE in the 1000s
anova(m_add, m_int)                    ## LRT for the interaction

## try a weakly informative prior to regularise the interaction term without dominating data
m_int_prior <- glmmTMB(bycatch ~ night * kite + sc_logEffort + (1|CAPT_ID) + (1|Season),
                        family = nbinom2, data = data,
                        priors = data.frame(prior = "normal(0,3)", class = "fixef"))
anova(m_add, m_int_prior)                    ## LRT for the interaction - not supported
## no evidence that the combination differs from the product of the separate effects -> use additive model

## 4.2. season (4 levels, too few for a random effect -> fixed) -------
anova(m_add, m_season)

## 4.3. should effort be estimated as covariate or fixed offset? -------
## an offset assumes bycatch is exactly proportional to effort - may not be true because night setting changes that relationship (no bird activity at night)
## covariate is the default - offset appears to not meet all residual assumptions
AIC(m_add, m_offset)
fixef(m_add)$cond["sc_logEffort"] / logEffort_sd   ## slope on log(Effort); 1 = proportional
AIC(m_add, m_int, m_season, m_offset) %>% mutate(dAIC = AIC - min(AIC)) %>% arrange(AIC)
res_offset <- simulateResiduals(m_offset, n = 1000, seed = 1234)
plotResiduals(res_offset, form = data$sc_logEffort)


# 5.    FINAL MODEL CHOSEN FOR BYCATCH: NB2 with additive effects - FULL VALIDATION -------------------------------

summary(m_add)

## 5.1. residual diagnostics to check whether assumptions are met -------
res_final <- simulateResiduals(m_add, n = 1000, seed = 1234)
plot(res_final)
testDispersion(res_final)
testZeroInflation(res_final)
testOutliers(res_final, type = "bootstrap")
plotResiduals(res_final, form = data$treatment)    ## residuals by treatment
plotResiduals(res_final, form = data$Season)       ## no residual season pattern?

plotResiduals(res_final, form = data$CAPT_ID)


jpeg("output/GLMM_bycatch_model_assumption_checks.jpg", width = 1100, height = 550)
plot(res_final)
dev.off()

## 5.2. random-effect variance (how clustered is bycatch among trips?) -------
VarCorr(m_add)
performance::icc(m_add)   ## may warn for NB models - interpret with care



# 6.    EFFECT SIZES: PERCENT REDUCTION IN BYCATCH -------------------------------
## exp(beta) = multiplicative change in expected bycatch for a given trip;
## % reduction = (1 - exp(beta)) * 100. Combined effect = exp(b_night + b_kite).
## uses the fact that control is baseline of fixed effect, so the difference to the control is the effective reduction
b <- fixef(m_add)$cond
V <- vcov(m_add)$cond
L <- rbind(kite       = as.numeric(names(b) == "kite1"),
             night      = as.numeric(names(b) == "night1"),
             night_kite = as.numeric(names(b) %in% c("kite1","night1")))
est <- drop(L %*% b)
se  <- sqrt(diag(L %*% V %*% t(L)))
EFFECTS <- data.frame(model = "NB2_GLMM",
           effect = rownames(L),
           rate_ratio = exp(est),
           rr_lcl = exp(est - 1.96 * se),
           rr_ucl = exp(est + 1.96 * se),
                      p_value = 2 * pnorm(-abs(est / se)),
           row.names = NULL) %>%
    mutate(pct_reduction = (1 - rate_ratio) * 100,
           pct_red_lcl   = (1 - rr_ucl) * 100,
           pct_red_ucl   = (1 - rr_lcl) * 100)

EFFECTS





# 7.    PREDICTED BYCATCH PER TREATMENT -------------------------------
##      every observed set is predicted under each treatment, including its own captain and season
## This is comparable to the bootstrap estimates in LTU_bycatch_analysis_bootstrap_comparison.R

## 7.1. create fake dataset where each set is assigned to all treatments -------
newdat_cf <- map_dfr(levels(data$treatment), function(tr) {
  data %>% mutate(night = factor(if_else(tr %in% c("night","night_kite"), "1", "0"), levels = c("0","1")),
                  kite  = factor(if_else(tr %in% c("kite","night_kite"),  "1", "0"), levels = c("0","1")),
                  cf_treatment = tr)
})

## 7.2. average counterfactual predictions -------
## calculate CIs by simulating fixed effects from their sampling distribution (keeps all predictions positive, unlike delta-method CIs on the response scale)
## these CIs propagate fixed-effect uncertainty - would need to resample trips to also account for trip-level uncertainty

beta_hat <- fixef(m_add)$cond
X_cf     <- model.matrix(~ night + kite + sc_logEffort, data = newdat_cf)
re_part  <- predict(m_add, newdata = newdat_cf, type = "link", re.form = NULL) -
            drop(X_cf %*% beta_hat)                         ## each sets captain and season random effect
set.seed(1234)
beta_sim <- MASS::mvrnorm(4000, mu = beta_hat, Sigma = vcov(m_add)$cond)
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


# ## 7.3. PLOT percent reduction in bycatch relative to control -------
# ggplot(EFFECTS, aes(x = factor(effect, levels = c("kite","night","night_kite")),
#                     y = pct_reduction)) +
#   geom_hline(yintercept = 0, linetype = "dashed") +
#   geom_point(size = 3) +
#   geom_errorbar(aes(ymin = pct_red_lcl, ymax = pct_red_ucl), width = 0.15) +
#   scale_y_continuous(limits = c(NA, 100)) +
#   labs(x = "Mitigation measure", y = "Reduction in bycatch rate (%)") +
#   theme(panel.background=element_rect(fill="white", colour="black"),
#                     axis.text.x=element_text(size=14, color="black"),
#                     axis.text.y=element_text(size=14, color="black"),
#                     axis.title=element_text(size=18),
#                     axis.title.y=element_text(margin=margin(0,15,0,0)),
#                     axis.title.x=element_text(margin=margin(15,0,0,0)),
#                     strip.text=element_text(size=16, color="black"),
#                     strip.background=element_rect(fill="white", colour="black"),
#                     panel.grid.major = element_blank(),
#                     panel.grid.minor = element_blank())
# ggsave("output/GLMM_percent_reduction.jpg", width = 8, height = 6)



# ## 7.4. PLOT predicted vs raw mean bycatch per set -------
# ggplot(PRED_AVG, aes(x = treatment)) +
#   geom_point(aes(y = mean), size = 3) +
#   geom_errorbar(aes(ymin = lcl, ymax = ucl), width = 0.15) +
#   geom_point(aes(y = raw_mean), shape = 4, size = 3, colour = "red") +
#   labs(x = "Bycatch mitigation measure", y = "Mean seabird bycatch per average set") +
#   theme(panel.background=element_rect(fill="white", colour="black"),
#                     axis.text.x=element_text(size=14, color="black"),
#                     axis.text.y=element_text(size=14, color="black"),
#                     axis.title=element_text(size=18),
#                     axis.title.y=element_text(margin=margin(0,15,0,0)),
#                     axis.title.x=element_text(margin=margin(15,0,0,0)),
#                     strip.text=element_text(size=16, color="black"),
#                     strip.background=element_rect(fill="white", colour="black"),
#                     panel.grid.major = element_blank(),
#                     panel.grid.minor = element_blank())
# ggsave("output/GLMM_predicted_bycatch.jpg", width = 8, height = 6)




# 8.    SIMILAR MODEL FOR FISH CATCH  -------------------------------
# catch is the sum of the mass of caught fish - not an integer but a decimal value in kg
# far fewer 0s than in bycatch, but some 0s do occur
hist(data$catch)
summary(data$catch)
table(data$catch)


## 8.1. selecting the proper error distribution and checking model residuals -------
f_base_fish <- catch ~ night + kite + sc_logEffort + (1|CAPT_ID/Season)
candidates_fish <- list(
  Poisson       = glmmTMB(f_base_fish, family = poisson,  data = data),
  #Gamma           = glmmTMB(f_base_fish, ziformula = ~1, family = ziGamma,  data = data),   ## zero-inflated gamma, as gamma allows no zeros
  Tweedie = glmmTMB(f_base_fish, family = tweedie, data = data)  ##  first choice for fisheries catch handles exact zeros and positive skewed values in one model
)

DIST_TABLE_FISH <- imap_dfr(candidates_fish, diagnose) %>%
  mutate(dAIC = AIC - min(AIC),
         passes_checks = converged & pdHess & disp_p > 0.05 & unif_p > 0.05) %>%
  arrange(AIC)
DIST_TABLE_FISH


m_add_fish     <- glmmTMB(catch ~ night + kite + sc_logEffort + (1|CAPT_ID/Season), family = tweedie, data = data)
m_int_fish     <- glmmTMB(catch ~ night * kite + sc_logEffort + (1|CAPT_ID/Season), family = tweedie, data = data)
AIC(m_add_fish, m_int_fish) %>% mutate(dAIC = AIC - min(AIC)) %>% arrange(AIC)

res_final_fish <- simulateResiduals(m_add_fish, n = 1000, seed = 1234)
plot(res_final_fish)
testDispersion(res_final_fish)
testZeroInflation(res_final_fish)
testOutliers(res_final_fish, type = "bootstrap")
plotResiduals(res_final_fish, form = data$treatment)    ## residuals by treatment

VarCorr(m_add_fish)
performance::icc(m_add_fish)



## 8.2.    EFFECT SIZES: PERCENT REDUCTION IN FISH CATCH -------------------------------
b <- fixef(m_add_fish)$cond
V <- vcov(m_add_fish)$cond
L <- rbind(kite       = as.numeric(names(b) == "kite1"),
             night      = as.numeric(names(b) == "night1"),
             night_kite = as.numeric(names(b) %in% c("kite1","night1")))
est <- drop(L %*% b)
se  <- sqrt(diag(L %*% V %*% t(L)))
EFFECTS_FISH <- data.frame(model = "Tweedie_GLMM",
           effect = rownames(L),
           rate_ratio = exp(est),
           rr_lcl = exp(est - 1.96 * se),
           rr_ucl = exp(est + 1.96 * se),
                      p_value = 2 * pnorm(-abs(est / se)),
           row.names = NULL) %>%
    mutate(pct_reduction = (1 - rate_ratio) * 100,
           pct_red_lcl   = (1 - rr_ucl) * 100,
           pct_red_ucl   = (1 - rr_lcl) * 100)

EFFECTS_FISH


## 8.3.    PREDICTED BYCATCH PER TREATMENT -------------------------------
## calculate CIs by simulating fixed effects from their sampling distribution 

## adjusting effort of fake dataset because nights will always have lower effort -------
month_night_dur<-data %>% filter(night==1) %>% group_by(Month) %>% summarise(dur=mean(Hours_deployed))
newdat_cf<-newdat_cf %>%
  mutate(Hours_deployed=if_else(night==1,
    min(Hours_deployed,month_night_dur$dur[match(Month,month_night_dur$Month)]),  ## adjust the max duration of night deployments to monthly mean
    Hours_deployed)) %>%
  mutate(Effort=Hours_deployed*Total_net_area,
         logEffort = log(Effort),                     ## for offset sensitivity analysis
         sc_logEffort = as.numeric(scale(log(Effort)))) ## centred & scaled covariate of effort to help with numerical integration) %>%


beta_hat <- fixef(m_add_fish)$cond
X_cf     <- model.matrix(~ night + kite + sc_logEffort, data = newdat_cf)
re_part  <- predict(m_add_fish, newdata = newdat_cf, type = "link", re.form = NULL) -
            drop(X_cf %*% beta_hat)                         ## each sets captain and season random effect
set.seed(1234)
beta_sim <- MASS::mvrnorm(4000, mu = beta_hat, Sigma = vcov(m_add_fish)$cond)
mu_sim   <- exp(X_cf %*% t(beta_sim) + re_part)              ## sets x simulations
avg_sim  <- apply(mu_sim, 2, function(x) tapply(x, newdat_cf$cf_treatment, mean))

PRED_AVG_FISH <- data.frame(treatment = rownames(avg_sim),
                       mean = tapply(exp(X_cf %*% beta_hat + re_part), newdat_cf$cf_treatment, mean)[rownames(avg_sim)],
                       lcl  = apply(avg_sim, 1, quantile, 0.025),
                       ucl  = apply(avg_sim, 1, quantile, 0.975)) %>%
  left_join(data %>% group_by(treatment) %>% summarise(raw_mean = mean(catch), n = n()) %>%
              mutate(treatment = as.character(treatment)),
            by = "treatment")
rownames(PRED_AVG_FISH) <- NULL
PRED_AVG_FISH



# 9.    COMBINE SEABIRD AND BIRD BYCATCH DATA AND CREATE TABLES 3 and FIG 2  -------------------------------

## 9.1. MANUSCRIPT OUTPUT TABLE

TABLE3<-bind_rows(PRED_AVG, PRED_AVG_FISH) %>%
  mutate(Type=c(rep("Seabird bycatch",4),rep("Fish catch",4))) %>%
  mutate(catch=paste(round(mean,2)," (",round(lcl,2)," - ",round(ucl,2),")", sep="")) %>%
  select(Type,treatment,n,catch) %>%
  spread(key=Type,value=catch)
write.table(TABLE3, sep="\t", "clipboard")
kableExtra::kable(TABLE3)


## 9.2. PLOT predicted PERCENTAGE CHANGE FOR FISH AND SEABIRDS ###


bind_rows(EFFECTS, EFFECTS_FISH) %>% 
  mutate(Type=c(rep("Seabird bycatch",3),rep("Fish catch",3))) %>%
  mutate(treatment=ifelse(effect=="night_kite","night + kite", effect)) %>%
  ggplot(aes(y=`pct_reduction`, x=treatment, col=Type)) +
  geom_point(size=3)+
  geom_errorbar(aes(ymin=`pct_red_lcl`, ymax=`pct_red_ucl`), width=.07, linewidth=1)+
  facet_wrap(~Type, ncol=1,scales="fixed",strip.position = "left") +
  geom_hline(aes(yintercept=0), linetype='dashed', col="grey", linewidth=1) +
  xlab("") +
  ylab("Reduction compared to control nets (%)") +
  theme(panel.background=element_rect(fill="white", colour="black"), 
        axis.text=element_text(size=14, color="black"), 
        axis.title=element_text(size=18),
        axis.text.y.right = element_blank(),
        strip.text=element_text(size=18, color="black"),
        title=element_text(size=16),
        legend.position="none",
        strip.background = element_blank(),
        strip.placement = "outside",
        panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(), 
        panel.border = element_blank())

ggsave("output/FIGURE2.jpg", width=11, height=9)


## 9.3. SAVE PREDICTED EFFECTS OUTPUT TABLES

out<-bind_rows(EFFECTS, EFFECTS_FISH) %>% 
  mutate(Type=c(rep("Seabird bycatch",3),rep("Fish catch",3))) 

fwrite(TABLE3,  "output/GLMM_predicted_catch_per_treatment.csv")
fwrite(out, "output/GLMM_catch_reduction_effect_sizes_per_treatment.csv")