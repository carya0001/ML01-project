# Neural network for growth (1 = more arrivals than the year before):
# compare with the binomial GLM and with always guessing "growth".

# ---------------------------------data----------------------------------------

source("scripts/data_prep_eda.R")
# hotel: 2 NA rows dropped, text columns as factors

library(nnet)

#growth is NA in the 2 rows of 2023 that follow the hidden 2022 cells
#(no 2022 value to compare with); same rows as the GLM and the SVM
hotel.g <- hotel |> filter(!is.na(growth))
nrow(hotel.g)        # 3116
mean(hotel.g$growth) # 0.60: always guessing "growth" is right 60% of the time

#two sets of inputs:
#  econ = the predictors of the binomial GLM (economic and origin features)
#  full = econ + where (canton, country) and when (year, covid period)
f.econ <- ~ gdp_growth_origin + real_fx_index + rel_income + visa_required +
  origin_group
f.full <- ~ gdp_growth_origin + real_fx_index + rel_income + visa_required +
  canton + origin_country + year + covid_period
#origin_group is fixed per country, so it is left out when origin_country is in

X.econ <- model.matrix(f.econ, data = hotel.g)[, -1]
X.full <- model.matrix(f.full, data = hotel.g)[, -1]
y      <- hotel.g$growth
dim(X.econ)   # 5 inputs
dim(X.full)   # 43 inputs

#rescale numeric inputs to [0, 1] with the training min and max
num.cols <- c("gdp_growth_origin", "real_fx_index", "rel_income", "year")

scale01 <- function(X, ref) {
  for (v in intersect(num.cols, colnames(X))) {
    X[, v] <- (X[, v] - min(ref[, v])) / (max(ref[, v]) - min(ref[, v]))
  }
  X
}

#entropy = TRUE: the output is a probability (logistic output, like a GLM)
fit_ann <- function(X.train, y.train, size) {
  nnet(x = X.train, y = y.train, size = size, decay = 0.1,
       entropy = TRUE, maxit = 1000, trace = FALSE)
}

#-----------------------------cross validation---------------------------------

set.seed(10)
n     <- nrow(hotel.g)
folds <- sample(rep(1:10, length.out = n))

sizes  <- c(2, 5, 10)
models <- c("Always 'growth'", "GLM (binomial)",
            paste0("ANN econ, ", sizes, " hidden units"),
            paste0("ANN full, ", sizes, " hidden units"))

#out-of-fold predicted probabilities, one column per model
prob <- matrix(NA, nrow = n, ncol = length(models), dimnames = list(NULL, models))

for (k in 1:10) {
  train <- folds != k
  test  <- folds == k

  prob[test, 1] <- mean(y[train])

  glm.fit <- glm(growth ~ gdp_growth_origin + real_fx_index + rel_income +
                   visa_required + origin_group,
                 data = hotel.g[train, ], family = binomial)
  prob[test, 2] <- predict(glm.fit, newdata = hotel.g[test, ], type = "response")

  for (s in seq_along(sizes)) {
    Xtr <- X.econ[train, ]
    fit <- fit_ann(scale01(Xtr, Xtr), y[train], sizes[s])
    prob[test, 2 + s] <- predict(fit, newdata = scale01(X.econ[test, ], Xtr))

    Xtr <- X.full[train, ]
    fit <- fit_ann(scale01(Xtr, Xtr), y[train], sizes[s])
    prob[test, 5 + s] <- predict(fit, newdata = scale01(X.full[test, ], Xtr))
  }
}

#accuracy with a 0.5 cut-off, and log-loss (lower = better probabilities)
#big networks can predict exactly 0 or 1 (overconfident): clip to avoid log(0)
prob <- pmin(pmax(prob, 1e-6), 1 - 1e-6)
cv.growth <- data.frame(
  model    = models,
  accuracy = colMeans((prob > 0.5) == y),
  log_loss = -colMeans(y * log(prob) + (1 - y) * log(1 - prob))
)
cv.growth

# ------------------------------final network----------------------------------

#best network by accuracy
best <- which.max(cv.growth$accuracy[-(1:2)]) + 2
cv.growth$model[best]

#confusion matrix from the out-of-fold predictions
table(predicted = as.integer(prob[, best] > 0.5), observed = y)

#refit the best "full" network on all data for interpretation
best.size <- sizes[which.max(cv.growth$accuracy[6:8])]
set.seed(10)
ann.growth <- fit_ann(scale01(X.full, X.full), y, best.size)

predict_growth <- function(newdata) {
  X.new <- model.matrix(f.full, data = newdata)[, -1]
  as.vector(predict(ann.growth, newdata = scale01(X.new, X.full)))
}

#------------------------new years: train 2016-2023, test 2024-2025-------------

#same split as the SVM time check
train.t <- hotel.g$year <= 2023

glm.t <- glm(growth ~ gdp_growth_origin + real_fx_index + rel_income +
               visa_required + origin_group,
             data = hotel.g[train.t, ], family = binomial)

acc_ann_t <- function(X) {
  Xtr <- X[train.t, ]
  set.seed(10)
  fit <- fit_ann(scale01(Xtr, Xtr), y[train.t], best.size)
  mean((predict(fit, newdata = scale01(X[!train.t, ], Xtr)) > 0.5) == y[!train.t])
}

c(always_growth = mean(y[!train.t] == 1),
  glm           = mean((predict(glm.t, hotel.g[!train.t, ], type = "response") > 0.5) ==
                         y[!train.t]),
  ann_econ      = acc_ann_t(X.econ),
  ann_full      = acc_ann_t(X.full))
#no network beats always guessing "growth" (0.64) for new years, as for the SVM

#----------------------------interpretation------------------------------------

#predicted probability of growth by year: does the network learn covid?
p <- predict_growth(hotel.g)
round(tapply(p, hotel.g$year, mean), 2)
round(tapply(y, hotel.g$year, mean), 2)

#origin GDP growth +1 pp for every row (others as observed):
#average change in the probability of growth, near and far
d.up <- hotel.g; d.up$gdp_growth_origin <- d.up$gdp_growth_origin + 0.5
d.dn <- hotel.g; d.dn$gdp_growth_origin <- d.dn$gdp_growth_origin - 0.5
round(100 * tapply(predict_growth(d.up) - predict_growth(d.dn),
                   hotel.g$origin_group, mean), 1)   # percentage points
