## ----setup, message=FALSE, warning=FALSE--------------------------------------
library(forecTheta)
library(forecast)

## ----fit----------------------------------------------------------------------
train <- window(AirPassengers, end = c(1958, 12))
test <- window(AirPassengers, start = c(1959, 1))
h <- length(test)

fit <- auto.theta(train, level = NULL)
fit$selected
class(fit)
set.seed(42)
fc <- forecast(fit, h = h, level = c(80, 95))
class(fc)
head(fc$mean)

## ----horizon------------------------------------------------------------------
short <- forecast(fit, h = 6, level = NULL)
stopifnot(isTRUE(all.equal(as.numeric(short$mean), as.numeric(fc$mean[1:6]))))
accuracy(fc, test)

## ----diagnostics, fig.width=7, fig.height=4, fig.alt="Training residuals, autocorrelation and histogram for the selected Theta model."----
checkresiduals(fit, test = FALSE)

## ----comparison---------------------------------------------------------------
forecasts <- list(
  AutoTheta = fc,
  DOTM = forecast(dotm(train, h = h, level = NULL)),
  Theta = thetaf(train, h = h),
  ETS = forecast(ets(train), h = h),
  ARIMA = forecast(auto.arima(train), h = h)
)
metrics <- c("MAE", "RMSE", "MAPE", "MASE")
scores <- t(vapply(forecasts, function(x) {
  accuracy(x, test)["Test set", metrics]
}, numeric(length(metrics))))
round(scores[order(scores[, "MAE"]), ], 2)

## ----overlays, fig.width=7, fig.height=4, fig.alt="Forecasts from AutoTheta, ETS and ARIMA overlaid on observed passenger counts."----
if (requireNamespace("ggplot2", quietly = TRUE)) {
  p <- ggplot2::autoplot(window(train, start = c(1958, 1))) +
    ggplot2::autolayer(fc, series = "AutoTheta", PI = FALSE) +
    ggplot2::autolayer(forecasts$ETS, series = "ETS", PI = FALSE) +
    ggplot2::autolayer(forecasts$ARIMA, series = "ARIMA", PI = FALSE) +
    ggplot2::autolayer(test, series = "Observed") +
    ggplot2::labs(title = "Forecasts issued in December 1958",
                  x = "Year", y = "Passengers (thousands)", colour = NULL)
  print(p)
}

## ----cv-----------------------------------------------------------------------
methods <- list(STM = stm, OTM = otm, DSTM = dstm, DOTM = dotm,
                AutoTheta = auto.theta)
errors <- lapply(methods, function(fn) {
  tsCV(AirPassengers, forecastfunction = fn, h = 6, initial = 95,
       level = NULL)
})

## ----rmse, fig.width=7, fig.height=4, fig.alt="Root mean squared error for five Theta approaches at horizons one through six."----
common <- Reduce("&", lapply(errors, is.finite))
colSums(common)
rmse <- sapply(errors, function(e) {
  e[!common] <- NA_real_
  sqrt(colMeans(e^2, na.rm = TRUE))
})
round(rmse, 2)
cols <- c("#0072B2", "#D55E00", "#008060", "#904F99", "#333333")
matplot(1:6, rmse, type = "b", lty = 1:5, pch = 1:5, col = cols,
        xlab = "Months ahead", ylab = "RMSE (thousands of passengers)",
        ylim = c(0, max(rmse) * 1.25))
legend("topleft", colnames(rmse), col = cols, lty = 1:5, pch = 1:5,
       ncol = 3, bty = "n", cex = .8)

