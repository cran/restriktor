## ----setup, include=FALSE-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
knitr::opts_chunk$set(
  warning = FALSE,
  message = FALSE,
  tidy = FALSE,
  fig.width  = 8,
  fig.height = 5,
  dpi        = 96,
  fig.retina = 1,
  fig.align  = "center",
  out.width  = "100%",
  out.extra  = 'style="height:auto;"'
)

options(width = 200) 

## ----packages, include=FALSE--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Makes sure that the vignette also runs outside your own development setup
stopifnot(requireNamespace("restriktor", quietly = TRUE))
# bain is a suggested package: the bain examples are only run when it is installed
has_bain <- requireNamespace("bain", quietly = TRUE)
# for the bain results in the text
bf_bain <- function(x, digits) if (has_bain) round(x, digits) else "(not available)"

library(restriktor)
if (has_bain) library(bain)

## ----echo=FALSE, results = FALSE, message = FALSE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------
n.coef <- 3 # Number of dummy variables (model without intercept)

mu <- rep(0, n.coef)
intercept <- 0

r2 <- 0.15
samplesize <- 100

# Scale factors of the population means (population means = ratio of means *
# scale factor), for each ratio of population means used in this vignette.
# They are fixed values (originally found with a numerical search), such that
# the generated data, and thus all output below, are the same on every platform.
pop_scale <- c("3:2:1"       = 0.32589393877624839,
               "3:2.5:1"     = 0.29518637640316414,
               "3:2:3"       = 0.20620017986685427,
               "3:2:2"       = 0.23798559125577567,
               "3:3:1.5"     = 0.23225574612204047,
               "1.7:1.6:1.5" = 0.33345832326897185)

b.ratios <- c(3,2,1)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
## Check - in case of a constant difference of d in betas
## es = d * (sqrt(sum((2*i-1-k)^2)))/(2*sqrt(k))
# d = betas[1] - betas[2]
#k <- n.coef
#i = 1:k
#d * (sqrt(sum((2*i-1-k)^2)))/(2*sqrt(k))
# ES = 0.2660913
#
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))
# ES = 0.2660913

set.seed(123) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit


## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1 vs complement
H1 <- "D1 > D2 > D3" # Denoting mu1 > mu2 > mu3

# Apply GORIC #
set.seed(123) 
results_1c <- goric(fit, hypotheses = list(H1))
results_1c

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1 vs complement
H1 <- "D1 > D2 > D3" # mu1 > mu2 > mu3

# Apply GORIC #
set.seed(123) 
results_1c_eq <- goric(fit, hypotheses = list(H1),
                    Heq = T)
results_1c_eq

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1 vs unconstrained
H1 <- "D1 > D2 > D3" # mu1 > mu2 > mu3

# Apply GORIC #
set.seed(123) 
results_1u <- goric(fit, hypotheses = list(H1), comparison = "unconstrained")
results_1u

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1, H2, and unconstrained (default)
H1 <- "D1 > D2 > D3" # mu1 > mu2 > mu3
H2 <- "D1 < D2 < D3" # mu1 < mu2 < mu3

# Apply GORIC #
set.seed(123) 
results_12u <- goric(fit, hypotheses = list(H1, H2))

## ----message = FALSE, warning = FALSE-----------------------------------------------------------------------------------------------------------------------------------------------------------------
results_12u

## ----message = FALSE, warning = FALSE-----------------------------------------------------------------------------------------------------------------------------------------------------------------
round(results_12u$ratio.gw, 2)

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1 and H2 (no failsafe)
H1 <- "D1 > D2" # # => H1: D1 > D2, D3 # mu1 > mu2, mu3
H2 <- "D1 < D2" # # => H2: D1 < D2, D3 # mu1 < mu2, mu3

# Apply GORIC #
set.seed(123) 
results_12 <- goric(fit, hypotheses = list(H1, H2), comparison = "none")
results_12
round(results_12$ratio.gw, 2)

## ----echo = F, message = FALSE, warning = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
b.ratios <- c(3,2.5,1)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')
sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))
# ES = 0.2508602

set.seed(123) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# General hypothesis vs complement
H1g <- "D1 > D2 > D3" # mu1 >  mu2 > mu3

# Apply GORIC #
set.seed(123) 
results_1g <- goric(fit, hypotheses = list(H1g = H1g))
results_1g
round(results_1g$ratio.gw, 2)

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# More specific hypothesis vs complement
H1m <- "D1 - D2 > .1, D2 > D3" # mu1 - mu2 > .1, mu2 > mu3

# Apply GORIC #
set.seed(123) 
results_1m <- goric(fit, hypotheses = list(H1m = H1m))
results_1m
round(results_1m$ratio.gw, 2)

## ----results = FALSE----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Example hypothesis
Hm <- "(HC_Anx, HC_Valu) > (HC_UncCon, HC_StudProg, HC_SelBel) > (HC_Plan, HC_Diseng, HC_TaskMa) > (HC_Pers, HC_FaiAvoi, HC_SelSab, HC_LearFo), 
(FBB_Anx, FBB_StudProg, FBB_Plan) > (FBB_Valu, FBB_FaiAvoi) > (FBB_LearFo, FBB_SelBel, FBB_SelSab) > (FBB_UncCon, FBB_Pers, FBB_TaskMa, FBB_Diseng), 
(TIL_Valu) > (TIL_FaiAvoi, TIL_SelBel, TIL_Plan, TIL_Anx, TIL_LearFo) > (TIL_SelSab, TIL_UncCon, TIL_TaskMa, TIL_Pers) > (TIL_StudProg, TIL_Diseng)"
#
# Function to write abs() around the parameter names
add_abs_to_names <- function(hyp) {
  # a name starts with a letter or underscore and can contain letters, digits, underscores, and dots
  hyp <- gsub("(?<![A-Za-z0-9_.])([A-Za-z_][A-Za-z0-9_.]*)", "abs(\\1)", hyp, perl = TRUE)
  return(hyp)
}
#
# Apply function to hypothesis above
Hm_abs <- add_abs_to_names(Hm)

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
Hm_abs

## ----echo = F, message = FALSE, warning = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
b.ratios <- c(3,2,1)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)


# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
## Check - in case of a constant difference of d in betas
## es = d * (sqrt(sum((2*i-1-k)^2)))/(2*sqrt(k))
# d = betas[1] - betas[2]
#k <- n.coef
#i = 1:k
#d * (sqrt(sum((2*i-1-k)^2)))/(2*sqrt(k))
# ES = 0.2660913

set.seed(123) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1, H2, and unconstrained (default) - subset true
H1 <- "D1 > D2 > D3"               # mu1 > mu2 > mu3
H2 <- "D1 > D2" # H2: D1 > D2, D3  # mu1 > mu2,  mu3

# Apply GORIC #
set.seed(123) 
results_12u <- goric(fit, hypotheses = list(H1, H2))

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
results_12u

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
round(results_12u$ratio.gw, 3)

## ----echo = F, message = FALSE, warning = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
b.ratios <- c(3,2,3)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))
# ES = 0.0972037

set.seed(123) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1, H2, and unconstrained (default) - non-overlapping part true
H1 <- "D1 > D2 > D3"               # mu1 > mu2 > mu3
H2 <- "D1 > D2" # H2: D1 > D2, D3  # mu1 > mu2,  mu3

# Apply GORIC #
set.seed(123) 
results_12u <- goric(fit, hypotheses = list(H1, H2))

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
results_12u

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
round(results_12u$ratio.gw, 2)

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# non-overlapping part vs  its complement
Hn <- "D1 > D2 < D3" # mu1 > mu2 < mu3

# Apply GORIC #
set.seed(123) 
results_n <- goric(fit, hypotheses = list(Hn = Hn))
results_n

## ----echo = F, message = FALSE, warning = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
b.ratios <- c(3,2,2)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))
# ES = 0.1121875

set.seed(123) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1 vs complement
H1 <- "D1 > D2 > D3" # mu1 > mu2 > mu3

# Apply GORIC #
set.seed(123) 
results_1c <- goric(fit, hypotheses = list(H1))
results_1c
#
coef(fit)

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Check on three boundary hypotheses
Hb1 <- "D1 = D2 > D3" # mu1 = mu2 > mu3
Hb2 <- "D1 > D2 = D3" # mu1 > mu2 = mu3
Hb3 <- "D1 = D2 = D3" # mu1 = mu2 = mu3
  
# Apply GORIC #
set.seed(123) 
results_b123 <- goric(fit, hypotheses = list(Hb1 = Hb1, Hb2 = Hb2, Hb3 = Hb3))

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
results_b123

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1, H2, and unconstrained (default) - boundary true
H1 <- "D1 > D2 > D3" # mu1 > mu2 > mu3
H2 <- "D1 > D2 < D3" # mu1 > mu2 < mu3

# Apply GORIC #
set.seed(123) 
results_12u <- goric(fit, hypotheses = list(H1, H2))

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
results_12u

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
round(results_12u$ratio.gw, 2)
round(results_12u$ratio.pw, 2)

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# overlap H1 and H2 versus its complement
Hb <- "D1 > D2, -.1 < D2 - D3 < .1" # mu1 > mu2, -.1 < mu2 - mu3 < .1

# Apply GORIC #
set.seed(123) 
results_b <- goric(fit, hypotheses = list(Hb = Hb))
results_b

## ----echo = F, message = FALSE, warning = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
b.ratios <- c(3,3,1.5)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))
# ES = 0.1642296

set.seed(125) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Equality versus its complement, which is the unconstrained (see the message)
He <- "D1 = D2 > 0, D3 > 0" # mu1 = mu2 > 0, mu3 > 0

# Apply GORIC #
set.seed(123) 
results_e <- goric(fit, hypotheses = list(He = He))
results_e
round(results_e$ratio.lw, 2) # ratio of loglik weights
round(results_e$ratio.gw, 2) # ratio of GORIC weights

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# About-equality versus its complement
Hae <- "-0.2 < D1 - D2 < .2, D1 > 0, D2 > 0, D3 > 0"
# -0.2 < mu1 - mu2 < .2, mu1 > 0, mu2 > 0, mu3 > 0

# Apply GORIC #
set.seed(123) 
results_ae <- goric(fit, hypotheses = list(Hae = Hae))
results_ae
round(results_ae$ratio.lw, 2) # ratio of loglik weights
round(results_ae$ratio.gw, 2) # ratio of GORIC weights
coef(fit)

## ----echo = F, message = FALSE, warning = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
b.ratios <- c(1.7,1.6,1.5)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
#betas
#[1] 0.5668791 0.5335333 0.5001875
#> 0.5668791 - 0.5335333; 0.5335333 - 0.5001875
#[1] 0.0333458
#[1] 0.0333458
#d = betas[1] - betas[2]
#k <- n.coef
#i = 1:k
#d * (sqrt(sum((2*i-1-k)^2)))/(2*sqrt(k))
#[1] 0.02722676
#
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))

set.seed(124) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1 vs complement
H1 <- "D1 > D2 > D3" # mu1 > mu2 > mu3

# Apply GORIC #
set.seed(123) 
results_c <- goric(fit, hypotheses = list(H1 = H1))
results_c
round(results_c$ratio.gw, 2)

## ----echo = F, message = FALSE, warning = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
b.ratios <- c(3,2,1)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
## Check - in case of a constant difference of d in betas
## es = d * (sqrt(sum((2*i-1-k)^2)))/(2*sqrt(k))
# d = betas[1] - betas[2]
#k <- n.coef
#i = 1:k
#d * (sqrt(sum((2*i-1-k)^2)))/(2*sqrt(k))
# ES = 0.2660913
#
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))

set.seed(125) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# H1 vs complement
H1 <- "D1 - D2 > .5, D2 > D3" # mu1 - mu2 > .5, mu2 > mu3

# Apply GORIC #
set.seed(123) 
results_i <- goric(fit, hypotheses = list(H1 = H1))
results_i
round(results_i$ratio.gw, 3)

## ----echo = F, message = FALSE, warning = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
b.ratios <- c(3,3,1.5)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))
# ES = 0.1642296

set.seed(125) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## ----echo = F, message = FALSE, warning = FALSE, eval = has_bain--------------------------------------------------------------------------------------------------------------------------------------
#if (!require("bain")) install.packages("bain") # install this package first (once)
library(bain)

## ----message = TRUE, warning = FALSE, eval = has_bain-------------------------------------------------------------------------------------------------------------------------------------------------
# Equality versus its complement
H1 <- "D1 = D2 > 0 & D3 > 0" 

# Apply bain
set.seed(123)
bain_c_f1 <- bain(fit, H1)
bain_c_f1
set.seed(123)
bain_c_f2 <- bain(fit, H1, fraction = 2)     
bain_c_f2
set.seed(123)
bain_c_f3 <- bain(fit, H1, fraction = 3)     
bain_c_f3

## ----echo = F, message = FALSE, warning = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
b.ratios <- c(3,2.5,1)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))
# ES = 0.2508602

set.seed(125) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## ----message = TRUE, warning = FALSE, eval = has_bain-------------------------------------------------------------------------------------------------------------------------------------------------
# Equality versus its complement
H1 <- "D1 = D2 > 0 & D3 > 0" 

# Apply bain
set.seed(123)
bain_i_f1 <- bain(fit, H1)
bain_i_f1

# Apply GORIC #
# Note: in goric(), the complement of a hypothesis with an equality 
# is the unconstrained (see the message)
set.seed(123) 
results_i <- goric(fit, hypotheses = list(H1))
results_i

## ----message = TRUE, warning = FALSE, eval = !has_bain, include = !has_bain---------------------------------------------------------------------------------------------------------------------------
# # bain is not installed: only the GORIC part of the code above is run
# H1 <- "D1 = D2 > 0 & D3 > 0"
# set.seed(123)
# results_i <- goric(fit, hypotheses = list(H1))
# results_i

## ----echo = F, message = FALSE, warning = FALSE-------------------------------------------------------------------------------------------------------------------------------------------------------
samplesize <- 1000

b.ratios <- c(3,2.5,1)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))
# ES = 0.2508602

set.seed(125) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Equality versus its complement
H1 <- "D1 = D2 > 0 & D3 > 0" 

## ----message = TRUE, warning = FALSE, eval = has_bain-------------------------------------------------------------------------------------------------------------------------------------------------
# Apply bain
set.seed(123)
bain_i_f1_N1000 <- bain(fit, H1)
bain_i_f1_N1000

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Apply GORIC # (the complement of H1 is the unconstrained; see the message)
set.seed(123) 
results_i_N1000 <- goric(fit, hypotheses = list(H1))
results_i_N1000

## ----echo = F, message = TRUE, warning = FALSE--------------------------------------------------------------------------------------------------------------------------------------------------------
samplesize <- 10000

b.ratios <- c(3,2.5,1)

sample <- NULL

# Determine true / population beta coefficients in data generating process
D_ <- rep(1:n.coef, length.out = samplesize)
D <- as.factor(D_)
sample$D <- D
#install.packages('fastDummies')
#library(fastDummies)
#sample <- dummy_cols(sample, select_columns = 'D')

sample <- model.matrix(~sample$D-1)
colnames(sample) <- paste0("D_", 1:ncol(sample))
sample <- as.data.frame(sample)

# Define error variance (residual variance)
var.e <- 1 - r2

# Construct betas (population means): ratio of means times its scale factor
betas <- b.ratios * pop_scale[[paste(b.ratios, collapse = ":")]]
# k <- n.coef
# ES = (1/1) * sqrt((1/k) * sum((betas - mean(betas))^2))
# ES = 0.2508602

set.seed(125) # set seed: to obtain same results when you re-run it
epsilon <- rnorm(samplesize, sd=sqrt(var.e))
sample$y <- drop(as.matrix(sample[, 1:n.coef]) %*% matrix(betas, nrow = n.coef)) + epsilon

# Obtain fit
fit <- lm(y ~ 0 + D, data=sample)
#fit

## -----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Equality versus its complement
H1 <- "D1 = D2 > 0 & D3 > 0" 

## ----message = TRUE, warning = FALSE, eval = has_bain-------------------------------------------------------------------------------------------------------------------------------------------------
# Apply bain
set.seed(123)
bain_i_f1_N10000 <- bain(fit, H1)
bain_i_f1_N10000

## ----message = TRUE, warning = FALSE------------------------------------------------------------------------------------------------------------------------------------------------------------------
# Apply GORIC # (the complement of H1 is the unconstrained; see the message)
set.seed(123) 
results_i_N10000 <- goric(fit, hypotheses = list(H1))
results_i_N10000

