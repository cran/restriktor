## ----setup, include=FALSE-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
knitr::opts_chunk$set(
  warning = FALSE,
  message = FALSE,
  tidy = FALSE
)
library(restriktor)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
DATA <- subset(ZelazoKolb1972, Group != "Control")
fit.lm <- lm(Age ~ -1 + Group, data = DATA)
coef(fit.lm)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
myConstraints <- ' GroupActive < GroupPassive < GroupNo '
out <- iht_joint(fit.lm, constraints = myConstraints)
out

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
fit.con <- restriktor(fit.lm, constraints = myConstraints)
wt <- iht_joint(fit.con)$wt.bar    # chi-bar-square weights
q  <- nrow(fit.con$constraints)    # number of constraints
df2 <- fit.con$df.residual

# marginal 5% critical values for both tests: setting one argument of
# pfbar_joint() to 0 gives the marginal tail probability of the other test
cA <- uniroot(function(c) {
  pfbar_joint(0, c, df_total = q, df2 = df2, wt.bar = wt) - 0.05
}, c(1e-8, 500))$root
cB <- uniroot(function(c) {
  pfbar_joint(c, 0, df_total = q, df2 = df2, wt.bar = wt) - 0.05
}, c(1e-8, 500))$root

# joint probability of exceeding BOTH critical values under Rb = r:
pfbar_joint(cB, cA, df_total = q, df2 = df2, wt.bar = wt)

# the naive product suggests:
0.05 * 0.05

