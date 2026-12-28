## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(eval = all(vapply(c("tsibble", "fabletools", "distributional"),
                                        requireNamespace, logical(1), quietly = TRUE)))

## ----packages, message=FALSE, warning=FALSE-----------------------------------
library(forecTheta)
library(tsibble)
library(fabletools)

## ----models-------------------------------------------------------------------
d <- as_tsibble(AirPassengers)
train <- d[1:132, ]
models <- model(train,
  STM = TD_stm(value),
  OTM = TD_otm(value),
  DSTM = TD_dstm(value),
  DOTM = TD_dotm(value, control = list(maxit = 2000))
)
generics::glance(models)
set.seed(42)
fc <- forecast(models, h = 12)
accuracy(fc, d)

## ----by-key-------------------------------------------------------------------
deaths <- as_tsibble(cbind(mdeaths, fdeaths))
choices <- model(deaths,
  Dynamic = TD_auto_theta(value),
  Static = TD_auto_theta(value, models = c("stm", "otm"), ic = "bic")
)
selection <- generics::glance(choices)
selection[, c("key", ".model", "selected", "ic", "selection_score")]
set.seed(42)
predictions <- forecast(choices, h = 6)
as.data.frame(predictions)[, c("key", ".model", "index", ".mean")]

## -----------------------------------------------------------------------------
logged <- model(train, DOTM = TD_dotm(value, lambda = 0))
set.seed(42)
pred <- forecast(logged, h = 12,
                 point_forecast = list(.mean = mean, .median = median))
head(hilo(pred, level = 95))
traditional <- dotm(window(AirPassengers, end = c(1959, 12)),
                    h = 12, lambda = 0, level = NULL)
stopifnot(isTRUE(all.equal(pred$.median, as.numeric(traditional$mean))))

## -----------------------------------------------------------------------------
set.seed(42)
bags <- model(train,
  DOTM = TD_dotm(value),
  short = TD_bagged_dotm(value, num_bootstrap = 10, bs_bootstrap = 6),
  long = TD_bagged_dotm(value, num_bootstrap = 10, bs_bootstrap = 12))
set.seed(123)
results <- accuracy(forecast(bags, h = 12), d)
results[, c(".model", "MAE", "RMSE")]
glance(bags[, c("short", "long")])[, c(".model", "converged", "non_converged")]

## -----------------------------------------------------------------------------
train$promo <- as.numeric(seq_len(nrow(train)) %% 6 == 0)
reg <- model(train, STM = TD_stm(value ~ promo))
future <- new_data(train, n = 12)
future$promo <- as.numeric((nrow(train) + seq_len(12)) %% 6 == 0)
set.seed(42)
forecast(reg, new_data = future)

