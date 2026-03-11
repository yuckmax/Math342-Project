rm(list=ls())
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

#install.packages("car")
library(car)

summary(model_all)
vif(model_all)

summary(model_metro)
vif(model_metro)

summary(model_non_metro)
vif(model_non_metro)

# automatic variable selection for all vars including dummy variable

model0=lm(df$obesityRate ~ 1)

### Stepwise regression
MSEk = anova(model_all)["Residuals", "Mean Sq"]
model_all_reduced = step(model0, scope=list(lower=~1, upper=model_all), direction="both", scale=MSEk)

# automatic variable selection for all variables + interaction variables with dummy variable

df_interactions = data.frame(
  natWalkInd = df$natWalkInd,
  pctLowWage = df$pctLowWage,
  pctMidWage = df$pctMidWage,
  pctHighWage = df$pctHighWage,
  popDensity = df$popDensity,
  pedeOrientedLinks = df$pedeOrientedLinks,
  metroNatWalkInd = df$natWalkInd*df$isMetro,
  metroPctLowWage = df$pctLowWage*df$isMetro,
  metroPctMidWage = df$pctMidWage*df$isMetro,
  metroPctHighWage = df$pctHighWage*df$isMetro,
  metroPopDensity = df$popDensity*df$isMetro,
  metroPedeOrientedLinks = df$pedeOrientedLinks*df$isMetro
)

model_all_interactions = lm(df$obesityRate ~ natWalkInd + pctLowWage + pctMidWage + pctHighWage + popDensity + pedeOrientedLinks + 
                              metroNatWalkInd + metroPctLowWage + metroPctMidWage + metroPctHighWage + metroPopDensity + metroPedeOrientedLinks)

### Stepwise regression
MSEk_interactions = anova(model_all_interactions)["Residuals", "Mean Sq"]
model_all_interactions_reduced = step(model0, scope=list(lower=~1, upper=model_all_interactions), direction="both", scale=MSEk_interactions)

### Stepwise regression
MSEk_metro = anova(model_metro)["Residuals", "Mean Sq"]
model_metro_reduced = step(model0, scope=list(lower=~1, upper=model_metro), direction="both", scale=MSEk_metro)

### Stepwise regression
MSEk_non_metro = anova(model_non_metro)["Residuals", "Mean Sq"]
model_non_metro_reduced = step(model0, scope=list(lower=~1, upper=model_non_metro), direction="both", scale=MSEk_non_metro)

### Run a partial f-test on our selected model and full model for all models
#model_all reduced
anova(model_all_reduced, model_all)
vif(model_all_reduced)
summary(model_all_reduced)

#model_all_interactions
anova(model_all_interactions_reduced, model_all_interactions)
vif(model_all_interactions_reduced)
summary(model_all_interactions_reduced)

#model_metro_reduced
anova(model_metro_reduced, model_metro)
vif(model_metro_reduced)
summary(model_metro_reduced)

#model_nonmetro_reduced
anova(model_non_metro_reduced, model_non_metro)
vif(model_non_metro_reduced)
summary(model_non_metro_reduced)

# avPlots(model_all_reduced)

# I want to experiment with model_all_interactions)reduced
model_all_interactions_reduced_2 = lm(df$obesityRate ~ pctMidWage+metroPopDensity +pctLowWage + pedeOrientedLinks+ natWalkInd+metroPedeOrientedLinks +metroPctLowWage + pctHighWage)
vif(model_all_interactions_reduced_2)
summary(model_all_interactions_reduced_2)
#cp score
MSEk_mair2 = anova(model_all_interactions_reduced_2)["Residuals", "Mean Sq"]
cp = function(model, MSEk){
  p = summary(model)$df[1]
  n = summary(model)$df[1] + summary(model)$df[2]
  return(anova(model)["Residuals", "Sum Sq"]/MSEk + 2*(p + 1) - n)
}
cp(model_all_interactions_reduced_2, MSEk_mair2)

model_all_interactions_reduced_3 = lm(df$obesityRate ~ pctMidWage+metroPopDensity +pctLowWage + pedeOrientedLinks+ natWalkInd+metroPedeOrientedLinks +metroPctLowWage)
cp(model_all_interactions_reduced_3, anova(model_all_interactions_reduced_3)["Residuals", "Mean Sq"])
vif(model_all_interactions_reduced_3)
summary(model_all_interactions_reduced_3)
anova(model_all_interactions_reduced_3, model_all_interactions_reduced_2)

# we are sticking with model_all)interactions_reduced_3. This is because model_all_interactions_reduced has a very very low cp score, indicating overfitting. So we're choosing a
# less complex model with less multicolinear variables.

# we are going to experiment with LASSO on model_all
# install.packages("leaps")
library(leaps)
best.subset.cp=leaps(x=cbind(natWalkInd, pctLowWage,pctMidWage, pctHighWage, popDensity, pedeOrientedLinks), y=df$obesityRate, method="Cp")
best.subset.cp
min.cp.value=min(best.subset.cp$Cp)
min.cp.location=which.min(best.subset.cp$Cp)
min.cp.location
best.subset.cp$which[min.cp.location,]
model_all_lasso_cp = lm(df$obesityRate ~ natWalkInd + pctLowWage+ pctMidWage+ popDensity+ pedeOrientedLinks)
cp(model_all_lasso_cp, anova(model_all_lasso_cp)["Residuals", "Mean Sq"])
summary(model_all_lasso_cp)

best.subset.aR2=leaps(x=cbind(natWalkInd, pctLowWage,pctMidWage, pctHighWage, popDensity, pedeOrientedLinks), y=df$obesityRate, method="adjr2")
best.subset.aR2
max.aR2.value=max(best.subset.aR2$adjr2)
max.aR2.location=which.max(best.subset.aR2$adjr2)
max.aR2.location
best.subset.aR2$which[max.aR2.location,]
# the model with the maximum adjr2 is the same as the one with the smallest cp score.

# lasso-ing the interaction term model
best.subset_interactions.adjr2=leaps(x=cbind(natWalkInd, pctLowWage, pctMidWage,pctHighWage, popDensity, pedeOrientedLinks, isMetroDummy, 
                                            metroNatWalkInd, metroPctLowWage, metroPctMidWage, + metroPctHighWage, metroPopDensity, metroPedeOrientedLinks), 
                                  y=df$obesityRate, method="adjr2")
best.subset_interactions.adjr2
max.adjr2.value=max(best.subset_interactions.adjr2$adjr2)
max.adjr2.location=which.max(best.subset_interactions.adjr2$adjr2)
max.adjr2.location
best.subset_interactions.adjr2$which[max.adjr2.location,]
model_all_interactions_lasso_adjr2 = lm(df$obesityRate ~ natWalkInd + pctLowWage + pctMidWage + pctHighWage + popDensity + pedeOrientedLinks + 
                                          metroPctLowWage + metroPctHighWage + metroPedeOrientedLinks)
cp(model_all_interactions_lasso_adjr2, MSEk = anova(model_all_interactions)["Residuals", "Mean Sq"])
summary(model_all_interactions_lasso_adjr2)

# I think we got the ame models from stepwise regression and LASSO. So, our best models are model_all_reduced and model_all_interactions_reduced_3. 

### muck about with residuals on all variables, (Q-Q, shapirowilk, residuals vs fitted values, etc) on all y.hat and all x's

### Studentized Residuals
library(MASS)
y.hat = predict(model_all_reduced)
e.star = studres(model_all_reduced)
plot(e.star~y.hat, ylim=c(-3,3), ylab="Studentized Residuals", 
     xlab="Fitted Values", main="Plot of Studentized Residuals vs. Fitted Values")
abline(h=2, col="blue", lty=2)
abline(h=-2, col="blue", lty=2)
abline(h=0)
plot(e.star, ylim=c(-3,3), ylab="Studentized Residuals", 
     xlab="Time Order", main="Plot of Studentized Residuals vs. Time Order")
abline(h=2, col="blue", lty=2)
abline(h=-2, col="blue", lty=2)
abline(h=0)

summary(influence.measures(model_all_reduced))
par(mfrow = c(1,1))
cook.d.model = influence.measures(model_all_reduced)$infmat[,"cook.d"]
cook.index = which.max(cook.d.model)
cook.index
plot(cook.d.model)

par(mfrow = c(1, 2))
resid=model_all_reduced$residuals
hist(resid, main="Histogram of Residuals", xlab="Residuals")
qqnorm(resid, main="Normal Probability Plot of Residuals")
qqline(resid)
#shapiro.test(resid) #very bad and unreliable at our n and lame and stupid

### Confidence and Prediction intervals in both models
# Model_all_reduced

#1. Barnstable County US-MA-1
#2. a made up county/city
#3. Boulder county US-CO-13 (almost lowest obesity)
#4. Oktibbeha county US-MS-105 (middle obesity)
#5. Thurston County US-NE-173 (highest obesity)

prediction_ex = data.frame( 
  pctMidWage = c(0.2868, 0.3048, 0.2636, 0.3655, 0.4319),
  isMetroDummy = c(1, 1, 1, 0, 0),
  popDensity = c(1.432, 2.317, 6.505, 0.8954, 0.0457),
  pctLowWage = c(0.2393, 0.2468, 0.2178, 0.2908, 0.2706),
  pedeOrientedLinks = c(9.394, 7.304, 17.03, 2.583, 1.809),
  natWalkInd = c(7.833, 7.167, 13.25, 5.667, 5.917)
)

pred.conf=predict(model_all_reduced, interval="confidence", level=0.95)
pred.conf
pred.conf.fit = pred.conf[,"fit"]
pred.conf.upper = pred.conf[,"upr"]
pred.conf.lower = pred.conf[,"lwr"]


#Predictions
pred.future = predict(model_all_reduced, prediction_ex, interval="predict", level=0.95)
pred.future

#install.packages("ggplot2")
library(ggplot2)

ggplot(df, aes(x = natWalkInd, y = obesityRate)) + geom_point() + geom_smooth(method = "lm", formula = y ~ x, color = "blue", fill = "blue", alpha = 0.2) +
  theme_minimal()
ggplot(df, aes(x = pctLowWage, y = obesityRate)) + geom_point() + geom_smooth(method = "lm", formula = y ~ x, color = "blue", fill = "blue", alpha = 0.2) +
  theme_minimal()
ggplot(df, aes(x = pctMidWage, y = obesityRate)) + geom_point() + geom_smooth(method = "lm", formula = y ~ x, color = "blue", fill = "blue", alpha = 0.2) +
  theme_minimal()
ggplot(df, aes(x = pctHighWage, y = obesityRate)) + geom_point() + geom_smooth(method = "lm", formula = y ~ x, color = "blue", fill = "blue", alpha = 0.2) +
  theme_minimal()
ggplot(df, aes(x = popDensity, y = obesityRate)) + geom_point() + geom_smooth(method = "lm", formula = y ~ x, color = "blue", fill = "blue", alpha = 0.2) +
  theme_minimal()
ggplot(df, aes(x = pedeOrientedLinks, y = obesityRate)) + geom_point() + geom_smooth(method = "lm", formula = y ~ x, color = "blue", fill = "blue", alpha = 0.2) +
  theme_minimal()
## I think we should maybe modify data somehow for popdensity and pedeOriented Links, and also look over plots for the interaction model.
## also, do the residual and diagnostics stuff for mair3

###Diagnostics for model_all_interactions_reduced_3
### Studentized Residuals
par(mfrow = c(1,1))
mair3 = model_all_interactions_reduced_3
y.hat_mair3 = predict(mair3)
e.star_mair3 = studres(mair3)
plot(e.star_mair3~y.hat_mair3, ylim=c(-3,3), ylab="Studentized Residuals", 
     xlab="Fitted Values", main="Plot of Studentized Residuals vs. Fitted Values")
abline(h=2, col="blue", lty=2)
abline(h=-2, col="blue", lty=2)
abline(h=0)
plot(e.star_mair3, ylim=c(-3,3), ylab="Studentized Residuals", 
     xlab="Time Order", main="Plot of Studentized Residuals vs. Time Order")
abline(h=2, col="blue", lty=2)
abline(h=-2, col="blue", lty=2)
abline(h=0)

summary(influence.measures(mair3))
par(mfrow = c(1,1))
cook.d.model_mair3 = influence.measures(mair3)$infmat[,"cook.d"]
cook.index_mair3 = which.max(cook.d.model_mair3)
cook.index_mair3
plot(cook.d.model_mair3) #smaller cook distances than in model_all_reduced. 

par(mfrow = c(1, 2))
resid_mair3=mair3$residuals
hist(resid_mair3, main="Histogram of Residuals", xlab="Residuals")
qqnorm(resid_mair3, main="Normal Probability Plot of Residuals")
qqline(resid_mair3)
#everything's about the same as model_all_reduced

pred.future = predict(mair3, interval="predict", level=0.95)
pred.future[1950,] #pred for Barnstable County
pred.future[3078,] #pred for Boulder county
pred.future[1453,] #pred for Oktibbeha county
pred.future[1687,] #pred for Thurston county

#plot between obesity rate and residual between predicted obesity rate and actual obesity rate
par(mfrow=c(1,2))
plot(x = df$obesityRate, y = abs(df$obesityRate - pred.future[,"fit"]))
plot(x = df$obesityRate, y = pred.future[,"fit"])
par(mfrow=c(2,3))
plot(x = df$pctLowWage, y = pred.future[,"fit"])
plot(x = df$pctMidWage, y = pred.future[,"fit"])
plot(x = df$pctHighWage, y = pred.future[,"fit"])
plot(x = df$popDensity, y = pred.future[,"fit"])
plot(x = df$pedeOrientedLinks, y = pred.future[,"fit"])
plot(x = df$natWalkInd, y = pred.future[,"fit"])
whichmin(pred.future[,"fit"])
