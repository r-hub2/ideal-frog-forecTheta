## ----training, fig.width=7, fig.height=3.5, fig.alt="Passenger counts rise through 1958 with increasingly large seasonal swings."----
library(forecTheta)
train <- window(AirPassengers, end = c(1958, 12))
actual <- window(AirPassengers, start = c(1959, 1))
h <- length(actual)
plot(train, xlab = "Year", ylab = "Passengers (thousands)")
seasonal_test(train)

## ----candidates---------------------------------------------------------------
set.seed(12345)
base <- stm(train, h = h, level = 80, s_test = TRUE)
raw <- dotm(train, h = h, level = 80, s_test = TRUE)
coef(raw)
raw$convergence

## ----selection----------------------------------------------------------------
automatic <- auto.theta(train, h = h, level = 80, s_test = TRUE)
automatic$selected
automatic$selection

## ----power, fig.width=7, fig.height=3.5, fig.alt="Autocorrelations of original-scale DOTM residuals by lag."----
power <- dotm(train, h = h, level = 80, s_test = TRUE, lambda = "auto")
power$lambda
power$convergence
power$tests
acf(residuals(power), main = "Residuals on the passenger scale")

## ----bagging------------------------------------------------------------------
set.seed(42)
bag <- bagged_dotm(train, h = h, level = 80, s_test = TRUE,
                   lambda = "auto", num_bootstrap = 10)
table(bag$bootstrap$convergence)
head(cbind(mean = bag$mean, median = bag$median))

## ----evaluation---------------------------------------------------------------
score <- function(m, point = m$mean) {
  lo <- m$lower[, 1]
  hi <- m$upper[, 1]
  c(MAE = mean(abs(actual - point)),
    coverage = mean(actual >= lo & actual <= hi),
    width = mean(hi - lo),
    MSIS = PI_eval(train, actual, lo, hi, name = "MSIS", alpha = .2))
}
round(rbind(STM = score(base), DOTM = score(raw), Auto = score(automatic),
            BoxCox = score(power), BagMean = score(bag),
            BagMedian = score(bag, bag$median)), 3)

## ----holdout, fig.width=7, fig.height=4, fig.alt="DOTM forecasts and 80 percent prediction intervals compared with actual passenger counts in 1959 and 1960."----
plot(power, xlim = c(1956, 1961),
     ylim = range(window(train, start = 1956), actual, power$lower, power$upper),
     xlab = "Year", ylab = "Passengers (thousands)")
points(actual, pch = 16, col = "#B34800")

## ----future-------------------------------------------------------------------
final <- dotm(AirPassengers, lambda = "auto", h = 6)
forecast::forecast(final, h = 12, level = 90)
simulate(final, nsim = 12, seed = 7)
generics::tidy(final)
generics::glance(final)
head(generics::augment(final))

