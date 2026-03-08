rm(list=ls)
df = read.csv("project_data.csv", header=TRUE)
# F-Tests and Partial F-Tests and anova and summaries and shit
# Ultimate Goal: Make a model that predicts obesity rate in a county
# based on various factors
# but first, forward selection then backward elimination
df_numerical = data.frame (
  #obesityRate = df$obesityRate, # wait this is our response variable
  natWalkInd = df$natWalkInd,
  pctLowWage = df$pctLowWage,
  pctMidWage = df$pctMidWage,
  pctHighWage = df$pctHighWage,
  popDensity = df$popDensity,
  pedeOrientedLinks = df$pedeOrientedLinks,
  isMetroDummy = df$isMetro
)

df_numerical_metro = data.frame (
  metroNatWalkInd = df$isMetro*df$natWalkInd,
  metroPctLowWage = df$isMetro*df$pctLowWage,
  metroPctMidWage = df$isMetro*df$pctMidWage,
  metroPctHighWage = df$isMetro*df$pctHighWage,
  metroPopDensity = df$isMetro*df$popDensity,
  metroPedeOrientedLinks = df$isMetro*df$pedeOrientedLinks
)

isMetro = df$isMetro

isNonMetro = 1 - isMetro

df_numerical_non_metro = data.frame (
  nonMetroNatWalkInd = isNonMetro*df$natWalkInd,
  nonMetroPctLowWage = isNonMetro*df$pctLowWage,
  nonMetroPctMidWage = isNonMetro*df$pctMidWage,
  nonMetroPctHighWage = isNonMetro*df$pctHighWage,
  nonMetroPopDensity = isNonMetro*df$popDensity,
  nonMetroPedeOrientedLinks = isNonMetro*df$pedeOrientedLinks
)

# are we correlated
cor(df_numerical)
pairs(df_numerical)

# now for metro exclusive vars
cor(df_numerical_metro)
pairs(df_numerical_metro)

# now for non metro exclusive vars
cor(df_numerical_non_metro)
pairs(df_numerical_non_metro)

attach(df_numerical)
attach(df_numerical_metro)
attach(df_numerical_non_metro)

model_all = lm(df$obesityRate ~ natWalkInd + pctLowWage + pctMidWage + pctHighWage + popDensity + pedeOrientedLinks + isMetroDummy)
model_metro  = lm(df$obesityRate ~ metroNatWalkInd + metroPctLowWage + metroPctMidWage + metroPctHighWage + metroPopDensity + metroPedeOrientedLinks)
model_non_metro = lm(df$obesityRate ~ nonMetroNatWalkInd + nonMetroPctLowWage + nonMetroPctMidWage + nonMetroPctHighWage + nonMetroPopDensity + nonMetroPedeOrientedLinks)

install.packages("car")
library(car)

summary(model_all)
vif(model_all)

summary(model_metro)
vif(model_metro)

summary(model_non_metro)
vif(model_non_metro)

# automatic variable selection for all vars including dummy variable

model0=lm(df$obesityRate ~ 1)

### Forward Selection
MSEk = anova(model_all)["Residuals", "Mean Sq"]
step(model0, scope=list(lower=~1, upper=model_all), direction="forward", scale=MSEk)

# selected model is everything except pctHighWage
model_all_post_forward = lm(df$obesityRate ~ natWalkInd + pctLowWage + pctMidWage + popDensity + pedeOrientedLinks + isMetroDummy)
### Backward Elimination
step(model_all_post_forward, scope=list(lower=~1, upper=model_all_post_forward), direction="backward", scale=MSEk)

#reduced model is everything but pctHighWage
model_all_reduced = model_all_post_forward

# automatic variable selection for all variables + interaction variables with dummy variable

model_all_interactions = lm(df$obesityRate ~ natWalkInd + pctLowWage + pctMidWage + pctHighWage + popDensity + pedeOrientedLinks + isMetroDummy + 
                              metroNatWalkInd + metroPctLowWage + metroPctMidWage + metroPctHighWage + metroPopDensity + metroPedeOrientedLinks)

### Forward Selection
step(model0, scope=list(lower=~1, upper=model_all_interactions), direction="forward", scale=MSEk)

# selected model is everything except ................
model_all_interactions_post_forward = lm(df$obesityRate ~ natWalkInd + pctLowWage + pctMidWage + pctHighWage + pedeOrientedLinks + 
                              metroPctLowWage + metroPctMidWage + metroPctHighWage + metroPopDensity + metroPedeOrientedLinks)

### Backward Elimination
step(model_all_interactions_post_forward, scope=list(lower=~1, upper=model_all_interactions_post_forward), direction="backward", scale=MSEk)

### Run a partial f-test on our selected model and full model
anova(model_all_reduced, model_all)
vif(model_all_reduced)
summary(model_all_reduced)

avPlots(model_all_reduced)

### muck about with residuals on all variables, (Q-Q, shapirowilk, residuals vs fitted values, etc) on all y.hat and all x's
### check for independence??? w
### would it be wise to remove outliers, and influential/high leverage observations?-+-+++++
### F test shit?
### maybe then make the prediction model?