# Topic: AI Exposure, wages and employment in US healthcare occupations
# Data: BLS OEWS May 2025 (wages, employment) and Felten AIOE (AI exposure) and BLS typical entry-level education
# Research question: are US healthcare occupations with higher AI exposure associated
# with higher or lower average annual wages and employment?

data = read.csv('data/healthcare_ai.csv')

str(data)
n = nrow(data)
n
# n = 66 occupations

library(lmtest)


# log of employment (employment is very skewed: from 870 to 3.4 million jobs)
data$log_emp = log(data$employment)



# making group a factor
data$group = factor(data$group)
data$group



# typical entry level education as a factor with short labels
# edu_years: 12 = high school, 13 = post secondary award, 14 = associate's, 16 = bachelor's
# 18 = master's and 20 = doctoral
data$edu_level = factor(data$edu_years, levels = c(12, 13, 14, 16, 18, 20), 
                        labels = c('High school', 'Postsec. award', 'Associate', 'Bachelor', 'Master', 'Doctoral/prof.'))
table(data$edu_level)
# INTERPRETATION: 11 high school, 13 post secondary award, 12 associate, 4 bachelor's,
# 9 master's and 17 doctoral/professional occupations. Every level has observations


# PART 1: DESCRIPTIVE ANALYSIS:
# overall summary of the main variables:

# wage_k
summary(data$wage_k)
mean(data$wage_k)
median(data$wage_k)
sd(data$wage_k)
range(data$wage_k)
# INTERPRATION: wage: mean 109.78 vs median 80.44 thousand dollars, sd 80.53,
# range 36.43 (physical therapist aides) to 360.57 (anesthesiologists)
# the mean is far above the median: the distribution is right skewed because a few specialists
# earn very high wages 


# aioe
summary(data$aioe)
mean(data$aioe)
median(data$aioe)
sd(data$aioe)
range(data$aioe)
# INTERPRETATION: aioe: mean 0.017, median -0.053, sd 0.62, range -1.68 to 1.53
# the sample is close to the average US occupation (0) and spans about 3 standard deviations


# employment
summary(data$employment)
mean(data$employment)
median(data$employment)
sd(data$employment)
range(data$employment)
# INTERPRETATION: employment: mean 184,477, median 69,080 jobs, range 870 to 3,379,720
# very skewed (a few huge occupations such as Registered Nurses), which is why I use log(employment) later on


# total employment covered by the sample
sum(data$employment)
# 12,175,490 jobs, about 69% of the 17.7 million jobs in SOC 29 and 31


# mean, median, and standard deviation by group
# wage
mean_wage_group = tapply(data$wage_k, data$group, mean)
mean_wage_group

median_wage_group = tapply(data$wage_k, data$group, median)
median_wage_group

sd_wage_group = tapply(data$wage_k, data$group, sd)
sd_wage_group

n_group = tapply(data$wage_k, data$group, length)
n_group
# INTERPRETATION: mean AIOE is 0.18 for practitioners and -0.5 for support workers:
# practitioner jobs are more exposed to AI, but the spread is arge in both groups


# aioe
mean_aioe_group = tapply(data$aioe, data$group, mean)
mean_aioe_group

median_aioe_group = tapply(data$aioe, data$group, median)
median_aioe_group

sd_aioe_group = tapply(data$aioe, data$group, sd)
sd_aioe_group

# employment
mean_employment_group = tapply(data$employment, data$group, mean)
mean_employment_group

median_employment_group = tapply(data$employment, data$group, median)
median_employment_group

sd_employment_group = tapply(data$employment, data$group, sd)
sd_employment_group

employment_group = tapply(data$employment, data$group, sum)
employment_group

# share of the sample employment in each group (%)
employment_group / sum(data$employment) * 100
# INTERPRETATION: practitioners  hold 8.58 million jobs (70.5%), support 3.6 million (29.5%)
# Support occupations are larger on average (mean 224,741 vs 171,593 jobs)


# mean wage, AI exposure and employment by typical entry-level education
n_edu = tapply(data$wage_k, data$edu_level, length)
n_edu

mean_wage_edu = tapply(data$wage_k, data$edu_level, mean)
mean_wage_edu

mean_aioe_edu = tapply(data$aioe, data$edu_level, mean)
mean_aioe_edu

employment_edu = tapply(data$employment, data$edu_level, sum)
employment_edu
# INTERPRETATION: mean wage raises from 46.7 thousand (high school) to 212 thousand
# (doctoral). Mean AIOE is negative below the bachelor's level (-0.42 to -0.19)
# and about +0.4 from the bachelor's level up. Education moves with BOTH wages and exposure
# so it is a potential confounder. 


# percentage difference in mean wage between practitioners and support
pct_gap = (mean_wage_group[1] - mean_wage_group[2]) / mean_wage_group[2] * 100
pct_gap
# practitioners earn about 166% more than support workers on average


# highest and lowest paid, most and least exposed occupations
data$title[which.max(data$wage_k)]
data$title[which.min(data$wage_k)]
data$title[which.max(data$aioe)]
data$title[which.min(data$aioe)]
data$title[which.max(data$employment)]
data$title[which.min(data$employment)]
# INTERPRETATION: highest paid = anesthesiologists and lowest paid = physical therapist aides
# most exposed = genetic counselors, least exposed = orderlies
# largest = registered nurses, smallest = prosthodontists


# PART 2: VISUALIZATIONS

# FIGURE 1: scatter plot of the main relationship and regression line
png('figures/fig1_scatter_aioe_wage.png', width = 800, height = 600)
plot(data$aioe, data$wage_k, main = 'AI exposure and mean annual wage, US healthcare occupations May 2025',
    xlab = 'AI Occupational Exposure (AIOE, standardized score)',
    ylab = 'Mean annual wage (thousands of US dollars)', 
    col = ifelse(data$support==1, 'red', 'blue'), pch = 19)
abline(lm(wage_k~aioe, data = data))
legend('topleft', legend = c('Practitioners (SOC 29)', 'Support (SOC 31)'), col = c('blue', 'red'), pch = 19)
dev.off()
# INTERPRETATION: the regression line slopes upward: more exposed occupations
# tend to earn more. Support occupations (red) sit in the bottom-left corner (low wage, low
# exposure), so part of the slope is the gap between the two groups. Among practitioners,
# wages are very dispersed at every exposure level. Outlier: medical transcriptionists
# (high exposure 1.06, low wage 41.7).




# FIGURE 2: boxplot representing wage by group
png('figures/fig2_box_wage_group.png', width = 800, height = 600)
plot(data$group, data$wage_k, main = 'Mean annual wage by occupation group May 2025',
     xlab = 'Occupation group', ylab = 'Mean annual wage (in thousands of US dollars)')
points(1:2, mean_wage_group, pch = '*', cex = 2)
abline(h=mean(data$wage_k), col = 'red')
dev.off()
# INTERPRETATION: practitioners earn much more and their wages are far more
# spread out; support wages are concentrated between about 36 and 71 thousand.



# FIGURE 3: AI exposure by group
png('figures/fig3_box_aioe_group.png', width = 800, height = 600)
plot(data$group, data$aioe, main = 'AI Exposure (AIOE) by occupation group', 
     xlab = 'Occupation group', ylab = 'AIOE (standardized score)')
points(1:2, mean_aioe_group, pch='*', cex=2)
abline(h = mean(data$aioe), col = 'red')
dev.off()
# INTEPRETATION: practitioners are more exposed on average, but the boxes overlap
# same support jobs (medical transcriptionists, medical assistants) are more exposed than 
# many practitioner jobs




# FIGURE 4: AI exposure by typical entry-level education
png('figures/fig4_box_aioe_education.png', width = 900, height = 600)
plot(data$edu_level, data$aioe, main = 'AI Exposure (AIOE) by typical entry level education, 66 healthcare occupations',
     xlab = 'Typical education needed for entry (BLS 2025)',
     ylab = 'AIOE (standardized scores)')
points(1:6, mean_aioe_edu, pch = '*', cex = 2)
abline(h=mean(data$aioe), col='red')
dev.off()
# INTERPRETATION: exposure is low below the bachelor's level and jumps from the bachelor's
# level up. Education is linked to AI exposure, so a raw link between exposure and wages may only reflect education



# FIGURE A1 (appendix): histogram of wages
png('figures/figA1_hist_wages.png', width = 800, height = 600)
hist(data$wage_k, breaks = 15, main = 'Distribution of mean annual wages, 66 healthcare occupations May 2025',
     xlab = 'Mean annual wage (thousands of US dollars)',
     ylab = 'Number of occupations')
dev.off()
# INTERPRETATION: right skewed: most occupations earn between 40 and 100 thousand,
# with a long tail of high paid specialists up to 360 thousand



# FIGURE 5: AI Exposure and employment
png('figures/fig5_scatter_aioe_employment.png', width = 800, height = 600)
plot(data$aioe, data$log_emp, main = 'AI exposure and employment, US healthcare occupations May 2025', 
     xlab = 'AI Occupational Exposure (AIOE, standardized scores)', 
     ylab = 'Employment (log of number of jobs)', col = ifelse(data$support==1, 'red', 'blue'),
     pch = 19)
abline(lm(log_emp~aioe, data = data))
legend('topleft', legend = c('Practitioners (SOC 29)', 'Support (SOC 31)'), col = c('blue', 'red'), pch = 19)
dev.off()
# INTERPRETATION: the line is almost flat and the points are very scattered
# no clear relationship betweem AI exposure and the size of an occupation



# PART 3: CORRELATIONS
cor(data$aioe, data$wage_k)
# correlation inside each group
cor(data$aioe[data$support == 0], data$wage_k[data$support == 0])
cor(data$aioe[data$support == 1], data$wage_k[data$support == 1])
# INTERPRATION: overall r = 0.39 (moderate positive). Inside practitioners r = 0.28
# inside support r = -0.05 (no link). Part of the overall correlation comes from the gap between the groups

# correlation matrix of the numeric variables
cor(data[, c('wage_k', 'aioe', 'support', 'edu_years', 'log_emp')])
# INTERPRATION: education is very strongly correlated with wage and moderately with
# AIOE. Support and AIOE: -0.48. Log employment is weakly and negatively correlated with
# everything (-0.34 with wage and -0.18 with AIOE)


# is education a confounder? it must be linked to both AI exposure and wages

# H0: rho(AIOE,edu_years) = 0 or rho(wage_k, edu_years) = 0
# H1: rho(AIOE, edu_year) != 0 and rho(wage_k, edu_years) != 0

cor.test(data$aioe, data$edu_years)
cor.test(data$edu_years, data$wage_k)
# INTERPRETATION: education is significantly correlated with AIOE (r=0.51, p < 0.001)
# and with wages (r = 0.78, p < 0.001), so it is a confounder and must be controlled
# on the regression


# H0: rho(AIOE, wage) = 0
# H1: rho(AIOE, wage) != 0
cor.test(data$aioe, data$wage_k)
# INTERPRETATION: r = 0.39, t = 3.39 > t(0.975; 64) = 2.00, 95% CI [0.16 ; 0.58].
# There is a significant positive linear association between AI exposure and wages.
# Correlation is not causation: the AIOE is fixed in time and education drives both variables


# test inside the practitioners group
cor.test(data$aioe[data$support == 0], data$wage_k[data$support == 0])
# INTERPRETATION: among practitioners only, r = 0.28, p = 0.046: just significant at 5%


# correlation between AI exposure and employment 
cor(data$aioe, data$log_emp)
cor.test(data$aioe, data$log_emp)
# rank (Spearman) correlation is less sensitive to extreme values
cor(data$aioe, data$wage_k, method = 'spearman')
# INTERPRETATION: AIOE and log employment r = -0.18, p = 0.149 > 0.05: not significant,
# we cannot reject rho = 0. Spearman rank correlation AIOE-wage = 0.51: the positive link
# is not driven only by the extreme salaries


# PART 4: REGRESSION

# MODEL 1: simple regression: wage = beta0 + beta1 * aioe + errors
model1 = lm(wage_k~aioe, data = data)
coef(model1)
summary(model1)
confint(model1)
anova(model1)
qf(0.95, 1, n-2)
# INTERPRETATION (model 1): wage = 108.93 + 50.40 * aioe.
# One more AIOE point (one standard deviation across US occupations) is associated with a
# 50,400 dollars higher mean annual wage. t = 3.39, p = 0.001, 95% CI [20.7 ; 80.1]:
# we reject H0: beta1 = 0. F = 11.46 > qf = 3.99. R2 = 0.152: AIOE alone explains 15% of
# wage differences. The intercept 108.9 is the predicted wage at average US exposure (AIOE = 0).



# MODEL 2: extended regression: wage = beta0 + beta1 * aioe + beta2 * support + errors
model2 = lm(wage_k~aioe+support, data = data)
coef(model2)
summary(model2)
confint(model2)
anova(model2)
# INTERPRETATION (model 2): wage = 123.70 + 30.67 * aioe - 59.55 * support.
# Holding the group constant, the AIOE effect falls to 30,670 dollars per point and becomes
# borderline: p = 0.064, CI [-1.8 ; 63.2] contains 0, so not significant at 5%.
# At equal exposure, support jobs earn 59,550 dollars less (p = 0.014). R2 = 0.231.



# MODEL 3: does the AIOE effect differ between the 2 groups?
model3 = lm(wage_k~aioe+support+(aioe:support), data = data)
coef(model3)
summary(model3)
confint(model3)
anova(model3)
# INTERPRETATION (model 3): AIOE slope for practitioners = 45.58 (p = 0.023); for support
# workers = 45.58 - 46.44 = -0.87. The interaction (-46.44) is not significant (p = 0.185):
# the AIOE effect does not differ significantly between the two groups. R2 = 0.252.



# MODEL 4: adding a typical entry-level education (year of schooling) as a control
# wage = beta0 + beta1 * aioe + beta2 * support + beta3 * edu_years + errors
model4 = lm(wage_k~aioe+support+edu_years, data = data)
coef(model4)
summary(model4)
confint(model4)
anova(model4)
# INTERPRETATION (model 4, preferred): wage = -202.71 - 0.91*aioe - 0.85*support + 19.94*edu_years.
# Once education is controlled, the AIOE coefficient is -0.91 (p = 0.942, CI [-25.8 ; 24.0]):
# we cannot reject H0: beta1 = 0. Among occupations with the same entry education and group,
# more exposed jobs do not earn more.
# One more year of required schooling = +19,940 dollars (p < 0.001, CI [14.7 ; 25.2]).
# Support is no longer significant (p = 0.964): the group gap was an education gap.
# R2 = 0.604 (adjusted 0.585). The intercept (-202.7 at 0 years of schooling) is outside the
# data and has no economic meaning.
# The AIOE coefficient falls 50.4 -> 30.7 -> -0.9: omitted variable bias. The AI "premium"
# was a return to education.


# COLLINEARITY: is AIOE too correlated with the other explanatory variables of model 4?
# correlation between the explanatory variables
cor(data[, c("aioe", "support", "edu_years")])
# variance inflation factor VIF_j = 1 / (1 - R2_j), where R2_j comes from regressing
# variable j on the other explanatory variables (same result as car::vif(model4))
vif_aioe = 1/(1 - summary(lm(aioe~support+edu_years, data = data))$r.squared)
vif_support = 1/(1 - summary(lm(support~aioe+edu_years, data = data))$r.squared)
vif_edu = 1/(1 - summary(lm(edu_years~aioe+support, data = data))$r.squared)
c(aioe = vif_aioe, support = vif_support, edu_years = vif_edu)
# INTERPRETATION: AIOE is correlated with education (r = 0.51) and with support (r = -0.48),
# but the VIFs are only about 1.5 to 1.6 (far below the usual warning level of 5 or 10).
# Collinearity is moderate: the estimates are stable, but it widens the AIOE confidence interval.


# STATISTICAL POWER: how large would the AIOE effect need to be for model 4 to detect it?
# minimum detectable effect (5% two-sided test, 80% power) = (t_0.975 + t_0.80) * standard error
se_aioe = summary(model4)$coefficients["aioe", "Std. Error"]
df_model4 = model4$df.residual
se_aioe
df_model4
mde_aioe = (qt(0.975, df_model4) + qt(0.80, df_model4)) * se_aioe
mde_aioe
# INTERPRETATION: the standard error of AIOE is about 12.5 thousand dollars with 62 degrees of
# freedom, so a true effect would need to be about 35 thousand dollars per AIOE point to be
# detected 80% of the time. "Not significant" means "no large effect", not "zero effect".


# comparing the models with partial F tests
anova(model1, model2)
qf(0.95, 1, n-2-1)

anova(model2, model3)
qf(0.95, 1, n-3-1)

anova(model2, model4)
qf(0.95, 1, n-3-1)
# INTERPRETATION: M1 vs M2: F = 6.45 > 3.99 (p = 0.014): adding the group improves the model.
# M2 vs M3: F = 1.80 < 4.00 (p = 0.185): the interaction does not improve it.
# M2 vs M4: F = 58.55 > 4.00 (p < 0.001): adding education improves it strongly.



# comparing the models with AIC and BIC
AIC(model1)
AIC(model2)
AIC(model3)
AIC(model4)

BIC(model1)
BIC(model2)
BIC(model3)
BIC(model4)

# INTERPRETATION: model4 is the best one overall since it has the smallest AIC and BIC values among the models


# assumptions of model2
shapiro.test(residuals(model2))
bptest(model2)
# INTERPRETATION: p = 0.104 > 0.05 -> we cannot reject H0 of constant variance for model 2.
# Model 2 has non-normal errors (Shapiro p < 0.001) but no significant heteroscedasticity.



# assumptions of model4
mean(residuals(model4))
shapiro.test(residuals(model4))
bptest(model4)
# INTERPRETATION (model 4 assumptions): mean of residuals = 0 (2.3e-15): satisfied.
# Shapiro-Wilk W = 0.941, p = 0.004 < 0.05: residuals NOT normal.
# Breusch-Pagan BP = 23.58, p < 0.001: variance NOT constant (heteroscedasticity).
# Coefficients stay unbiased, but p-values may be unreliable -> robustness checks below.



png('figures/fig6_diagnostics_model4.png', width = 1000, height = 500)
par(mfrow = c(1, 2))
plot(fitted(model4), residuals(model4), main = 'Model 4: residuals vs. fitted values',
     xlab = 'Fitted wage (thousands of US dollars)', ylab = 'Residuals')
abline(h=0, col='red')
qqnorm(residuals(model4), main = 'Model 4: normal QQ plot of residuals')
qqline(residuals(model4))
par(mfrow=c(1,1))
dev.off()
# INTERPRETATION: the spread of the residuals widens as the fitted wage grows
# (funnel shape): doctoral-level wages range from 90.5 (chiropractors) to 360.6
# (anesthesiologists). The QQ plot bends away from the line at both ends (heavy tails).


# unusual influential observations
data$title[which.max(residuals(model4))]
data$title[which.min(residuals(model4))]


hii = hatvalues(model4)
sum(hii)
p = 3
threshold = 2*((p+1) / n)
high_leverage_indices = which(hii > threshold)
data$title[high_leverage_indices]
# INTERPRETATION: sum(hii) = 4 = p + 1, as expected. Threshold 2*4/66 = 0.121.
# High leverage: Orderlies and medical transcriptionists (AI exposure unusual for their
# education level). Leverage alone does not mean influence.


internally_studentized_residuals = rstandard(model4)
internal_suspected_points = which(abs(internally_studentized_residuals) > 2)
data$title[internal_suspected_points]

externally_studentized_residuals = rstudent(model4)
external_suspected_points = which(abs(externally_studentized_residuals) > 2)
data$title[external_suspected_points]
# INTERPRETATION: chiropractors, oral and maxillofacial surgeons and anesthesiologists have
# studentized residuals above 2 in absolute value (outliers in wage).



cooks_distance = cooks.distance(model4)
influential = which(cooks_distance > 4/n)
data$title[influential]
cooks_distance[influential]
# INTERPRETATION: Cook's distance > 4/n = 0.061 for chiropractors (0.079), oral and
# maxillofacial surgeons (0.169), physical therapists (0.073) and anesthesiologists (0.130).
# None is above 1, so no single occupation dominates the fit.


# robustness check 1: re-estimating model 4 without influential observations
data_no_influential = data[-influential, ]
nrow(data_no_influential)

model4_robust = lm(wage_k~aioe+support+edu_years, data = data_no_influential)

summary(model4_robust)                   
confint(model4_robust)
# INTERPRETATION: without the 4 influential occupations (n = 62), AIOE = -0.42 (p = 0.968)
# and education = 18.82 (p < 0.001), R2 = 0.676. Same conclusion: the result is not driven
# by influential occupations.



# robustness check 2: log wage instead of wage
data$log_wage = log(data$mean_wage)
model2_log = lm(log_wage~aioe+support, data = data)
summary(model2_log)
confint(model2_log)
shapiro.test(residuals(model2_log))
bptest(model2_log)

# percentage effect of +1 AIOE point on the wage
(exp(coef(model2_log)[2]) - 1) * 100
# INTERPRETATION (log model without education): AIOE = 0.246 (p = 0.037): +1 AIOE point is
# associated with (exp(0.246) - 1) * 100 = +27.8% higher wages. Support = -0.65 (about -48%).
# Residuals are normal (Shapiro p = 0.167) but BP p = 0.038 (some heteroscedasticity).



# same log model with the education control
model4_log = lm(log_wage~aioe+support+edu_years, data = data)
summary(model4_log)
confint(model4_log)
shapiro.test(residuals(model4_log))
bptest(model4_log)

# percentage effect of one more year of required education on the wage
(exp(coef(model4_log)[4])-1)*100
# INTERPRETATION (log model with education): AIOE = -0.0015 (p = 0.985): no effect.
# One more year of required education = (exp(0.156) - 1) * 100 = +16.9% wage (p < 0.001).
# R2 = 0.740 and residuals are normal (Shapiro p = 0.76). Same conclusion as model 4.



# robustness check 3: non-constant variance in model 4
# solution: weighted least squares method wls
model4_wls = lm(wage_k~aioe+support+edu_years, data = data, weights = 1/fitted(model4)^2)
summary(model4_wls)
bptest(model4_wls)
# INTERPRETATION (WLS): giving less weight to high-wage occupations removes the
# heteroscedasticity (BP p = 1.00). AIOE = -0.01 (p = 0.998), education = 16.21 (p < 0.001).
# The conclusion is the same with every specification: with education, AIOE is about 0.



# EMPLOYMENT REGRESSIONS: log(employment) = beta0 + beta1*aioe (+beta2*support + beta3 * edu_years) + errors
model_emp1 = lm(log_emp~aioe, data = data)
summary(model_emp1)
confint(model_emp1)
# INTERPRETATION (E1): AIOE = -0.43 (p = 0.149): not significant. R2 = 0.032.


model_emp2 = lm(log_emp~aioe+support, data = data)
summary(model_emp2)
confint(model_emp2)
anova(model_emp1, model_emp2)
shapiro.test(residuals(model_emp2))
bptest(model_emp2)
# INTERPRETATION (E2): AIOE = -0.33 (p = 0.326, CI [-1.00 ; 0.34]), support = 0.29 (p = 0.547).
# Adding the group does not help (F = 0.37, p = 0.548). R2 = 0.038.
# All assumptions hold: Shapiro p = 0.965 (normal), BP p = 0.831 (constant variance).



model_emp3 = lm(log_emp~aioe+support+edu_years, data = data)
summary(model_emp3)
confint(model_emp3)
anova(model_emp2, model_emp3)
# INTERPRETATION (E3): AIOE = -0.12 (p = 0.728). Education = -0.13 (p = 0.074): more educated
# occupations tend to be smaller, but only at the 10% level (F = 3.29, p = 0.074). R2 = 0.086.


# percentage effect of +1 AIOE point on employment
(exp(coef(model_emp2)[2]) - 1) * 100
# INTERPRETATION: (exp(-0.33) - 1) * 100 = -28.2% jobs per AIOE point, but p = 0.326, so this
# is NOT significantly different from 0. AI exposure is not related to employment.


# one way ANOVA of wage by group
model_aov = aov(wage_k~group, data = data)
summary(model_aov)
bartlett.test(wage_k~group, data = data)
# INTERPRETATION: F = 14.74, p < 0.001: mean wages differ between the two groups.
# Bartlett p < 0.001: the variances also differ (support wages are much more homogeneous).



# PART 5: PREDICTIVE MODELING: LEAVE-ONE-OUT CROSS VALIDATION
# each occupation is left out once, the model is estimated on the other 65 occupations
# it then predicts the wage and the log employment of the occupation that was left out

pred_baseline = rep(0, n)
pred_model1 = rep(0, n)
pred_model2 = rep(0, n)
pred_model3 = rep(0, n)
pred_model4 = rep(0, n)
pred_education  = rep(0, n)
pred_emp_baseline = rep(0,n)
pred_emp_model2 = rep(0, n)
pred_emp_model3 = rep(0, n)


for(i in 1:n){
  train = data[-i, ]
  test = data[i, ]
  pred_baseline[i] = mean(train$wage_k)
  pred_model1[i] = predict(lm(wage_k~aioe, data = train), newdata = test)
  pred_model2[i] = predict(lm(wage_k~aioe+support, data = train), newdata = test)
  pred_model3[i] = predict(lm(wage_k~aioe+support+(aioe:support), data = train), newdata=test)
  pred_model4[i] = predict(lm(wage_k~aioe+support+edu_years, data = train), newdata = test)
  # benchmark without AI exposure: does AI add anything once group and education are known?
  pred_education[i] = predict(lm(wage_k~support + edu_years, data = train), newdata = test)
  pred_emp_baseline[i] = mean(train$log_emp)
  pred_emp_model2[i] = predict(lm(log_emp~aioe+support, data = train), newdata = test)
  pred_emp_model3[i] = predict(lm(log_emp~aioe+support+edu_years, data = train), newdata = test)
  
}
# INTERPRETATION: each model is fitted without occupation i and then predicts occupation i,
# so the evaluation data are never used to fit the model (no leakage). log_emp is computed
# row by row, so it uses no information from other occupations.



# error measures: RMSE and MAE in thousands of dollars
RMSE_baseline = sqrt(mean((data$wage_k - pred_baseline)^2))
RMSE_model1 = sqrt(mean((data$wage_k - pred_model1)^2))
RMSE_model2 = sqrt(mean((data$wage_k - pred_model2)^2))
RMSE_model3 = sqrt(mean((data$wage_k - pred_model3)^2))
MAE_baseline = mean(abs(data$wage_k - pred_baseline))
MAE_model1 = mean(abs(data$wage_k - pred_model1))
MAE_model2 = mean(abs(data$wage_k - pred_model2))
MAE_model3 = mean(abs(data$wage_k - pred_model3))
RMSE_model4 = sqrt(mean((data$wage_k - pred_model4)^2))
RMSE_education = sqrt(mean((data$wage_k - pred_education)^2))
MAE_model4 = mean(abs(data$wage_k - pred_model4))
MAE_education = mean(abs(data$wage_k - pred_education))

cv_results = data.frame(model = c('Baseline (mean wage)', 'Model 1: AIOE', 'Model 2: AIOE + support', 'Model 3: AIOE * support',
                                  'Model 4: AIOE + support + education', 'Benchmark: support + education (no AIOE)'),
                        RMSE = c(RMSE_baseline, RMSE_model1, RMSE_model2, RMSE_model3, RMSE_model4, RMSE_education),
                        MAE = c(MAE_baseline, MAE_model1, MAE_model2, MAE_model3, MAE_model4, MAE_education))
cv_results
# INTERPRETATION (wages, thousands of dollars):
# baseline RMSE 81.1 / MAE 61.7; M1 75.8 / 54.8; M2 72.7 / 52.6; M3 72.1 / 49.5;
# M4 53.3 / 37.4; benchmark without AIOE 52.4 / 36.8.
# AIOE alone beats the mean, but education cuts the error much more (MAE 52.6 -> 37.4), and
# REMOVING AIOE from model 4 makes predictions slightly better: once education is known,
# AI exposure adds no predictive information. A typical error of about 37 thousand dollars
# remains (specialty, licensing and market power among doctoral occupations).



# employment (log scale)
RMSE_emp_baseline = sqrt(mean((data$log_emp - pred_emp_baseline)^2))
RMSE_emp_model2 = sqrt(mean((data$log_emp - pred_emp_model2)^2))
RMSE_emp_model3 = sqrt(mean((data$log_emp - pred_emp_model3)^2))
RMSE_emp_baseline
RMSE_emp_model2
RMSE_emp_model3
# INTERPRETATION (log employment): baseline 1.496, E2 1.507, E3 1.494. No model beats the
# baseline in a meaningful way: AI exposure does not help predict occupation size.


png('figures/fig7_cross_validation_errors.png', width = 900, height = 600)
barplot(cv_results$RMSE, names.arg = c('Baseline', 'Model 1', 'Model 2', 'Model 3', 'Model 4', 'No AIOE'), 
        main = 'Leave-one-out cross-validation error (66 occupations)',
        xlab = 'Model', ylab = 'RMSE (thousands of US dollars)')
dev.off()
# INTERPRETATION: the bars drop sharply for model 4 and the no-AIOE benchmark,
# which is the lowest bar.

# Saving the main tables 
cv_results$RMSE_log_employment = c(RMSE_emp_baseline, NA, RMSE_emp_model2, NA, RMSE_emp_model3, NA)
write.csv(cv_results, 'output/table_cross_validation.csv', row.names = FALSE)
write.csv(round(cor(data[, c('wage_k', 'aioe', 'support', 'edu_years', 'log_emp')]), 3), 'output/table_correlation.csv')
write.csv(data.frame(education = names(n_edu), n = n_edu, mean_wage_k = mean_wage_edu,
                     mean_aioe = mean_aioe_edu, employment = employment_edu),
          'output/table_descriptive_education.csv', row.names = FALSE)
write.csv(data.frame(group = names(mean_wage_group), n = n_group, mean_wage_k = mean_wage_group,
                     median_wage_k = median_wage_group, sd_wage_k = sd_wage_group,
                     mean_aioe = mean_aioe_group, sd_aioe = sd_aioe_group, employment = employment_group),
          'output/table_descriptive_group.csv', row.names = FALSE)

