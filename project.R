rm(list=ls)
df = read.csv("project_data.csv", header=TRUE)
# F-Tests and Partial F-Tests and anova and summaries and shit
# Ultimate Goal: Make a model that predicts obesity rate in a county
# based on various factors
# but first, forward selection then backward elimination