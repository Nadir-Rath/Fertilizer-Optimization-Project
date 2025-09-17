# Fertilizer analysis

rm(list = ls())
library(desk)
library(stats)
library(stargazer)
library(lmtest)

data.fer = data.fertilizer # this is educational data from Prof. Auer's Books 
# (1) L. v.Auer (2023) Ökonometrie - Eine Einführung, 8th ed.
# (2) L. v.Auer, S. Hoffmann & T. Kranz (2023) Ökonometrie - 
# Das R-Arbeitsbuch, 2nd ed.

phos = data.fer$phos
nit = data.fer$nit
barley = data.fer$barley

# this is data detailing the output of barley in a single "unit" of soil 
# according to varying inputs of phosphorus and nitrate.

# Our goal is to observe the nature of the relationship between the two fertilizers
# and make a statistically robust analysis.

# We'll derive concrete advice for the theoretical farmer.

# EDA (exploratory data analysis) ####

summary(data.fer)

# generally, lower amounts of phosphorus are used than nitrate. At the same time
# the interquartile range of nitrate is comparatively high.

# What this implies to me, is that either phosphorus or nitrate might have a 
# strong leverage effect, but I'll let the analysis speak for itself.

# Drawing histograms of every variable to get a better overview
# the scales are normed accross variables for better comparability

hist(phos,
     main = "Amounts of Phosphorus used",
     xlim = c(0, 120),
     xlab = "amount of phosphorus",
     col = "#2B78ED",
     border = "#0E4295")

hist(nit,
     main = "Amounts of nitrate used",
     xlim = c(0, 120),
     xlab = "amount of nitrate",
     col = "#2B78ED",
     border = "#0E4295")

hist(barley,
     main = "Amounts of barley produced",
     xlim = c(0, 120),
     xlab = "amount of barley",
     col = "#2B78ED",
     border = "#0E4295")

# scatterplots

# Nitrate's effect on Barley

plot(barley, nit,
     pch = 20,
     cex = 0.8,
     col = "#2B78ED",
     ylim = c(0, 120),
     xlim = c(0, 70),
     main = "Barley plotted against nitrate")

plot(barley, phos,
     pch = 20,
     cex = 0.8,
     col = "#2B78ED",
     ylim = c(0, 120),
     xlim = c(0, 70),
     main = "Barley plotted against phosphorus") # very low slope, clear linearity

# the visualizations back up my earlier statement about the IQR, 
# meaning that only small changes in phos, but big changes in nitrate input
# were made. We'll keep that in mind moving forward.

# model fitting, robustness checks ####

fer.est = ols(barley ~ phos + nit) # building the basic lm

stargazer(fer.est, type = "text")
# the following stargazer output evaluates our model at the basic level:

# phosphorus and nitrate both have highly significant impact on the barley yield.

# The intercept is not significant with this amount of data,
# meaning that depending on outer conditions, yield could vary strongly.
# examples include climate, weather, use of pesticides, soil quality, sicknesses or parasites.

# R^2 and adjusted R^2 both essentially explain 69% / 67% of variance in yield respectively,
# meaning there is a remaining 30% - 33% variance attributable to other factors,
# such as the previously discussed ones and/or randomness.

# creating alternate models for variables:

linloglog = lm(barley ~ I(log(phos)) + I(log(nit)))
linloglin = lm(barley ~ I(log(phos)) + nit)

# we'll actually be taking a bit of a shortcut here:
# The yield of barley can be modeled with the Cob-Doughlas-function
# its basically barley = Nit^alpha * Phos^beta
# by doing a log tranformation (ln, so base e), we can linearize the model.

y = log(barley)
x.1 = log(nit)
x.2 = log(phos)

# we're basically deciding to build a logloglog model, because of domain knowledge

cd.est = lm(y ~ x.1 + x.2)

summary(linloglog); summary(linloglog); summary(cd.est)             

# comparing by adj. R.squ we already have a strong argument for the cd.est - model

# checking the log plots:

plot(y, x.1,
     pch = 20,
     cex = 0.8,
     col = "#2B78ED",
     ylim = c(0, 6),
     xlim = c(0, 6),
     ylab = "Logarithm of Nitrate",
     xlab = "Logarithm of Barley",
     main = "Logarithms of barley plotted against nitrate") 
# seems like a pretty linear relationship

plot(y, x.2,
     pch = 20,
     cex = 0.8,
     col = "#2B78ED",
     ylim = c(0, 5),
     xlim = c(0, 6),
     ylab = "Logarithm of phosphorus",
     xlab = "Logarithm of barley",
     main = "Logarithms of barley plotted against phosphorus") 
# seems roughly linear too. Zooming in underlines that assumption.

# last evaluation between models: 
AIC(fer.est); AIC(linloglin); AIC(linloglog); AIC(cd.est)

# The cob-douglas-model is overwhelmingly better, according to Akaikes infromation criteria.
# BUT! we actually can't compare between log(barley) and barley, so this is pointless

# we'll now perfrom a reset test to check for omitted variable bias:

# the lmtest package has just the right function for this (I'm lazy and refuse to do too much unnecessary work)

resettest(cd.est)

# the results show us, that the model is still significantly misspecified. While the
# Theory proposes that the Cob-Douglas function explains thsi type of model well, the 
# reality shows us that we're breaking the limits of engineered data.
# the real relationship must have another functional form

# introducing the translog model ####

translog.est = lm(y ~ x.1 + x.2 + I(x.1^2) + I(x.2^2))

AIC(translog.est); AIC (cd.est)

# the cob douglas model is still supposedly better.

resettest(translog.est)

# we get a way lower F value, and higher p value, meaning that the functional form works a lot better!

# I have a looming suspicion, that there is actually interaction between phos and nit goiong on.

# lets model and compare uehehehe

translog.inter.est = lm(y ~ x.1 + x.2 + I(x.1^2) + I(x.2^2) + I(x.1 * x.2))

AIC (translog.inter.est); resettest(translog.inter.est)

# p-value of 0.3, F-Value of 1.2. Our model is functionally very likely to be correct. 
# Even more than translog.est!

# AIC of -73.54 seems to say that explanation value drops though, which is due to me limiting the pool of 
# data with too many variables. My experience tells me, that the translog.inter.est
# would be the best contender at higher amounts of data.

# due to limited data I select the translog model for now, while keeping the cd.est
# in the back of my hand in case my datapool shrinks too much.

# statistical robustness testing####

# looking back at the scatterplots there isn't much reason to believe that either
# heteroscedasticity, nor autocorrelation play an effect in here, but we'll diligently make tests,
# to give everyone peace of mind.

lmtest::bptest(translog.est) # yay, no heteroscedasticity!

lmtest::bgtest(translog.est, order = 1 ) # no first order autocorrelation!
# (higher orders make zero sense in this situation!)

shapiro.test(resid(translog.est)) # Residuals are also pretty much normally distributed!

# These are amazing, and largely owed due to the fact that this was an experiment.
# autocorrelation tests bulletproof against sickness or bugs spreading bewteen tests,
# but are only relevant accross multiple samples.

# heteroscedasticity would imply changes in variance accross changes in inputs.
# this doesn't happen, our prediction remain accurate!

# Normality of residuals means that there is no bias, or hidden component influencing randomness.
# meaning the unexplainable part of R.squ is actually almost perfectly random.

# setting up residual plots to see whether I've missed anything important:

par(mfrow = c(2,2))
plot(translog.est,
     pch = 20,
     cex = 0.8)
par(mfrow = c(1,1))

summary(translog.est)

# we have a problem. The p-values are too high!
# the alternative would be going back to the cd.model

summary(cd.est)

# both coefficients are highly significant, my conclusion is that I forgot to handle
# multicolinearity, and ended up overparameterizing this model.

# running the robustness analysis on the cd model:

lmtest::bptest(cd.est) # yay, no heteroscedasticity!

lmtest::bgtest(cd.est, order = 1 ) # no first order autocorrelation!
# (higher orders make zero sense in this situation!)

shapiro.test(resid(cd.est)) # Residuals are also pretty much normally distributed!

# cool, the cd.model is still robust!

par(mfrow = c(2,2))
plot(cd.est,
     pch = 20,
     cex = 0.8)
par(mfrow = c(1,1))

# still looking good enough over here!


# Results! ####

# We have got a functionally sound model, have numbers for our coefficients,
# and our analysis is oficially statistically robust.

summary(cd.est)

# since this is a classic log-log model, the coefficients are elasticities!

# holding phosphorus constant, a 1% increase in nitrate, leads to a 0.26% increase in Barley.
# holding nitrate constant, a 1% increase in phosphorus, leads to a 0.60% increase in Barley.

# This illustrates, that there is a point of diminishing returns for the farmer.
# Overapplying any Fertilizer leads to them approaching a point loss.

# The Final task would be to pinpoint the ideal mix of Nitrate and Phosphorus to
# maximize their return.
# since we don't know the costs of the fertilizers in this experiment, I'll 
# instead forecast how to maximize yield.

# If i already had the skills, I'd then make a dashboard that accounts for price fluctuations,
# advising them on whether to buy more fertilizer x, or fertilizer y.

# I ended up making some calculations about cob douglas optimization Obsidian and
# in my notes.

# Function for optimal yield:

# profit.optimal = (alpha * (price.barley * beta.1 (alpha * nitrate ^ beta.1 * phosphorus ^ beta.2))^beta1) / price.nit
#                  * (alpha * (price.barley * beta.2 (alpha * nitrate ^ beta.1 * phosphorus ^ beta.2))^beta.2) / price.phos

# Cobb-Douglas coefficients

alpha = exp(cd.est$coefficients[1]) # exponating alpha, since its not an elasticity
beta.1 = cd.est$coefficients[2] # Elasticity of Nitrate
beta.2 = cd.est$coefficients[3] # Elasticity of Phosphorus

# Prices of commodities (100% Phos / Nitrate)
p.y = 0.18   # price of barley $/kg 
p.n = 0.857  # price of nitrogen $/kg
p.p = 1.463  # price of phosphorus $/kg

# fixing unit discrepancies:

p.y.per.unit = p.y * 100 

# p.n and p.p ratio calculation

# nit.ratio = (beta.1 * p.y) / p.n
# phos.ratio = (beta.2 * p.y) / p.p

# alternative prices for actual fertilizer components####
# p.y = 0.18   # price of barley $/kg 
# p.n = 0.3998 # price of nitrogen $/kg
# p.p = 0.6732 # price of phosphorus $/kg

# formulae ####
# y.star = alpha * (n.star ^ beta.1) * (p.star ^ beta.2)
# n.star = p.y * beta.1 * y.star / p.n 
# p.star = p.y * beta.2 * y.star / p.p 

# masterformula

# y.star = alpha * ((p.y * beta.1 * y.star / p.n) ^ beta.1) * ((p.y * beta.2 * y.star / p.p) ^ beta.2)

# simplifies into:

# y.star = alpha * ((beta.1 * p.y / p.n) ^ beta.1) * ((beta.2 * p.y / p.p) ^ beta.2) * (y.star ^ beta.1) * (y.star ^ beta.2)
# y.star = alpha * ((beta.1 * p.y) ^ beta.1) * ((beta.2 * p.y ) ^ beta.2) * (p.n ^ (-beta.1)) * (p.p ^ (-beta.2)) * (y.star ^ (beta.1 + beta.2))

# here's the actual thinking:

C = alpha * ((beta.1 * p.y.per.unit) ^ beta.1) * ((beta.2 * p.y.per.unit ) ^ beta.2) * (p.n ^ (-beta.1)) * (p.p ^ (-beta.2))
# y.star = C * ( y.star ^ (beta.1 + beta.2))
# y.star ^ (1 - beta.1 - beta.2) = C # taking the (1 - beta.1 - beta.2)-th root of C

y.star = C ^ (1 / (1 - beta.1 - beta.2))
n.star = p.y.per.unit * beta.1 * y.star / p.n 
p.star = p.y.per.unit * beta.2 * y.star / p.p 

# this solves the recursion and allows us to get numbers to solve 
# the linear system from the # formulae section

cat("The results imply that Barley output is optimized at:", 
    round(n.star, 1), 
    "kilograms of nitrate, and", 
    round(p.star, 1), 
    "kilograms of phosphorus for one hectare.",
    "This leads to an output of", 
    round(y.star, 1), 
    "kilograms of barley per hectare.")

# These numbers make no sense at all. Why?
# The answer is that the math most likely optimizes output towards maximum achievable output for the acre,
# doing this from a purely mathematical point of view.

# in reality we'll be working with a budget constraint, which makes life so much
# easier.

budget = 300 # examplatory budget

# core formula:

alpha * N ^ beta.1 * P ^ beta.2 + lambda * (p.n * N + p.p * P - 300) = 0

p.n * N + p.p * P - 300 = 0 # budget constraint "lambda"

# partial derivatives: (derivation = 0 leads to maximum quant in the root function)

# deltaN:

beta.1 * alpha * N ^ (beta.1 - 1) * P ^ beta.2 + p.n * lambda = 0

# deltaP:

beta.2 * alpha * N ^ beta.1 * P ^ (beta.2 - 1) + p.p * lambda = 0

# deltaLambda:

p.n * N + p.p * P -300

# eliminating lambda:

# deltaN:
beta.1 * alpha * N ^ (beta.1 - 1) * P ^ beta.2 = - p.n * lambda # / (-p.n)

- (beta.1 * alpha * N ^ (beta.1 - 1) * P ^ beta.2) / p.n = lambda

# deltaP:

beta.2 * alpha * N ^ beta.1 * P ^ (beta.2 - 1) = - p.p * lambda # / (-p.p)

- (beta.2 * alpha * N ^ beta.1 * P ^ (beta.2 - 1)) / p.p = lambda # / (-p.p)

# solving lambda

- (beta.2 * alpha * N ^ beta.1 * P ^ (beta.2 - 1)) / p.p = - (beta.1 * alpha * N ^ (beta.1 - 1) * P ^ beta.2) / p.n 

# This will lead to a relative expression of N being a certain amount of P's (or vice versa)
# This is commonly referred to as "optimal ratio"
# derived via Lagrange method.

P / N = (beta.2 * p.n) / (beta.1 * p.p)
N / P = (beta.1 * p.n) / (beta.2 * p.n)

# plugging this into the budget constraint derivative:

p.star = (B / p.n) * (beta.2 / (beta.1 + beta.2))
n.star = (B / p.p) * (beta.1 / beta.1 + beta.2))

# knowing prices and budget constraint, we can advise the optimal applications
# of Phosphorus and Nitrate.

