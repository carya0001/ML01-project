# Neural network for log(arrivals): tune the size with CV, compare with the LM,
# then look at the exchange-rate and covid effects.

# ---------------------------------data----------------------------------------

source("scripts/data_prep_eda.R")
# hotel: 2 NA rows dropped, text columns as factors, log_arrivals = log1p(arrivals)

library(nnet)

#same predictors as the linear model; origin_group is left out because it is
#fully determined by origin_country (the network can learn near/far itself)
ann.formula <- ~ canton + origin_country + covid_period + year +
  real_fx_index + gdp_growth_origin

#factors -> dummy columns (first level = reference)
X <- model.matrix(ann.formula, data = hotel)[, -1]
y <- hotel$log_arrivals
dim(X)   # 3118 rows, 41 inputs (25 cantons, 11 countries, 2 covid, 3 numeric)

#nnet needs inputs on a similar scale: rescale the numeric columns to [0, 1]
#min and max always come from the training data
num.cols <- c("year", "real_fx_index", "gdp_growth_origin")

scale01 <- function(X, ref) {
  for (v in num.cols) {
    X[, v] <- (X[, v] - min(ref[, v])) / (max(ref[, v]) - min(ref[, v]))
  }
  X
}

#one network; linout = TRUE because the response is continuous
fit_ann <- function(X.train, y.train, size, decay) {
  nnet(x = X.train, y = y.train, size = size, decay = decay,
       linout = TRUE, maxit = 1000, trace = FALSE)
}

# ------------------------------first network----------------------------------

set.seed(10)
X.s <- scale01(X, X)
ann.5 <- fit_ann(X.s, y, size = 5, decay = 0.01)
ann.5                                # 41-5-1 network with 216 weights
sqrt(mean((y - predict(ann.5))^2))   # training RMSE (too optimistic)

#-----------------------------cross validation---------------------------------

#same folds as the LM cross-validation in lm.R
set.seed(10)
n     <- nrow(hotel)
folds <- sample(rep(1:10, length.out = n))

#size = hidden units, decay = penalty on large weights (like ridge)
grid <- expand.grid(size = c(5, 10, 15), decay = c(0, 0.1))
rmse.ann <- matrix(NA, nrow = 10, ncol = nrow(grid))
rmse.lm  <- c()

for (k in 1:10) {
  X.train <- X[folds != k, ]
  X.test  <- X[folds == k, ]

  #scale test data with the training min/max
  X.test  <- scale01(X.test, X.train)
  X.train <- scale01(X.train, X.train)

  for (g in 1:nrow(grid)) {
    fit  <- fit_ann(X.train, y[folds != k], grid$size[g], grid$decay[g])
    pred <- predict(fit, newdata = X.test)
    rmse.ann[k, g] <- sqrt(mean((y[folds == k] - pred)^2))
  }

  #final LM (LM 2) on the same folds
  fit  <- lm(log_arrivals ~ canton + origin_country + year + covid_period +
               real_fx_index + gdp_growth_origin +
               origin_group:real_fx_index + origin_group:covid_period +
               canton:origin_group,
             data = hotel[folds != k, ])
  pred <- predict(fit, newdata = hotel[folds == k, ])
  rmse.lm[k] <- sqrt(mean((y[folds == k] - pred)^2))
}

cv.ann <- data.frame(grid, mean_RMSE = colMeans(rmse.ann))
cv.ann
mean(rmse.lm)

boxplot(cbind(rmse.ann, rmse.lm),
        names = c(paste0(grid$size, " / ", grid$decay), "LM 2"),
        xlab = "hidden units / decay", ylab = "Test RMSE (log arrivals)")

# ------------------------------final network----------------------------------

best <- grid[which.min(cv.ann$mean_RMSE), ]
best

#------------------------new years: train 2016-2023, test 2024-2025-------------

#same split as the GAM; random folds only test filling in a known year
train.t <- hotel$year <= 2023
X.tr.t  <- X[train.t, ]
X.te.t  <- scale01(X[!train.t, ], X.tr.t)
X.tr.t  <- scale01(X.tr.t, X.tr.t)

#a network depends on its random start: 5 starts, mean RMSE
rmse.time.ann <- sapply(1:5, function(s) {
  set.seed(s)
  fit <- fit_ann(X.tr.t, y[train.t], best$size, best$decay)
  sqrt(mean((y[!train.t] - predict(fit, newdata = X.te.t))^2))
})
round(rmse.time.ann, 3)   # about 0.63 to 0.88, depending on the start
mean(rmse.time.ann)       # about 0.74

fit <- lm(log_arrivals ~ canton + origin_country + year + covid_period +
            real_fx_index + gdp_growth_origin +
            origin_group:real_fx_index + origin_group:covid_period +
            canton:origin_group,
          data = hotel[train.t, ])
sqrt(mean((y[!train.t] - predict(fit, newdata = hotel[!train.t, ]))^2))   # LM 2: about 0.79
#the network is still a bit better, but most of its CV gain (0.45 vs 0.81) is gone

set.seed(10)
ann.final <- fit_ann(X.s, y, best$size, best$decay)

#----------------------------interpretation------------------------------------

#a network has no coefficients we can read, so we change one input for every
#row, keep all the others as observed and average the change in the prediction
predict_ann <- function(newdata) {
  X.new <- model.matrix(ann.formula, data = newdata)[, -1]
  as.vector(predict(ann.final, newdata = scale01(X.new, X)))
}

#exchange rate: +1 index point around each market's own value (no extrapolation
#to values a market never had); central difference over +-5 points for stability
d.up <- hotel; d.up$real_fx_index <- d.up$real_fx_index + 5
d.dn <- hotel; d.dn$real_fx_index <- d.dn$real_fx_index - 5
slope <- (predict_ann(d.up) - predict_ann(d.dn)) / 10

#covid: every row set to "during" or "post" compared with "pre"
pred_covid <- function(period) {
  d <- hotel
  d$covid_period <- factor(period, levels = levels(hotel$covid_period))
  predict_ann(d)
}
p.pre    <- pred_covid("pre")
p.during <- pred_covid("during")
p.post   <- pred_covid("post")

#average per near/far group, as % change in arrivals: 100 * (exp(diff) - 1)
pct <- function(diff) round(100 * (exp(tapply(diff, hotel$origin_group, mean)) - 1), 1)

ann.effects <- rbind(
  "fx index +1"   = pct(slope),
  "during covid"  = pct(p.during - p.pre),
  "post covid"    = pct(p.post - p.pre)
)
ann.effects   # columns: near, far

#same numbers from the final LM (lm.R) to compare
#  fx index +1:  near -1.5, far -0.5  (both not significant)
#  during covid: near -66.2, far -93.6
#  post covid:   near -45.8, far -66.5

#how well does the network fit? predicted vs observed (training data)
ggplot(data.frame(obs = y, pred = as.vector(predict(ann.final)),
                  group = hotel$origin_group),
       aes(obs, pred, colour = group)) +
  geom_abline(linetype = 2, colour = "grey50") +
  geom_point(alpha = 0.4, size = 1) +
  scale_colour_manual(values = group_cols) +
  labs(x = "Observed log(arrivals)", y = "Predicted log(arrivals)", colour = NULL)
