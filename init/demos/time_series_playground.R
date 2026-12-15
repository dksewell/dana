

library(lomb)
library(ggplot2)
library(patchwork)
library(tidyverse)
library(bayesforecast)



# Simulate data -----------------------------------------------------------

set.seed(2026)

# 10 years of monthly data
n <- 10 * 12

# Noise standard deviation
sigma <- 1

# Autocorrelation parameter
phi = 0.25

# Create autocorrelated errors
Sigma =
  sigma * outer(1:n,1:n, function(x,y){phi^abs(x-y)})
epsilon =
  mvtnorm::rmvnorm(1,sigma = Sigma) |>
  drop()
plot(epsilon,type='b')


# Dataset 1: no periodicity
y_none <- epsilon
y_tr_none <- 1:n/n*10 + epsilon

# Dataset 2: one frequency
# Period = 12 time units, so frequency = 1/12
period_1 <- 12
frequency_1 <- 1 / period_1

a1 <- 2
b1 <- 1

y_one <- a1 * cos(2 * pi * frequency_1 * c(1:n)) +
  b1 * sin(2 * pi * frequency_1 * c(1:n)) +
  epsilon
y_tr_one <- 1:n/n*10 +
  a1 * cos(2 * pi * frequency_1 * c(1:n)) +
  b1 * sin(2 * pi * frequency_1 * c(1:n)) +
  epsilon


# Dataset 3: two frequencies
# First period = 12; second period = 4
period_2 <- 4

frequency_2 <- 1 / period_2

a2 <- 1.2
b2 <- -0.8

y_two <- a1 * cos(2 * pi * frequency_1 * c(1:n)) +
  b1 * sin(2 * pi * frequency_1 * c(1:n)) +
  a2 * cos(2 * pi * frequency_2 * c(1:n)) +
  b2 * sin(2 * pi * frequency_2 * c(1:n)) +
  epsilon
y_tr_two <- 1:n/n*10 +
  a1 * cos(2 * pi * frequency_1 * c(1:n)) +
  b1 * sin(2 * pi * frequency_1 * c(1:n)) +
  a2 * cos(2 * pi * frequency_2 * c(1:n)) +
  b2 * sin(2 * pi * frequency_2 * c(1:n)) +
  epsilon



# Put all three into one long data frame
dat =
  list(
    data.frame(time = c(1:n),
               y = y_none, series = "1. No periodicity"),
    data.frame(time = c(1:n),
               y = y_one,
               series = "2. One period: 12"),
    data.frame(time = c(1:n),
               y = y_two,
               series = "3. Two periods: 12 and 4"),
    data.frame(time = c(1:n),
               y = y_tr_none,
               series = "4. Trend, No periodicity"),
    data.frame(time = c(1:n),
               y = y_tr_one,
               series = "5. Trend, One period: 12"),
    data.frame(time = c(1:n),
               y = y_tr_two,
               series = "6. Trend, Two periods: 12 and 4")
  )


# Create design matrices --------------------------------------------------

X_linear =
  model.matrix(~c(1:n))
X_linear_seasonality =
  model.matrix(~ c(1:n) +
                 cos(2*pi*1:n / 12) + sin(2*pi*1:n / 12))
X_quad =
  model.matrix(~1 + c(1:n) + I(c(1:n)^2))
X_saturated =
  model.matrix(~1 + c(1:n) + I(c(1:n)^2) +
                 cos(2*pi*1:n / 12) + sin(2*pi*1:n / 12))



# Lomb-Scargle Periodograms -----------------------------------------------

# Detrend:
detrended_y =
  list(
    data.frame(time=1:n,
               epsilon = resid(lm(y_none ~ c(1:n) + c(1:n)^2)),
               series = "1. No periodicity"),
    data.frame(time = 1:n,
               epsilon = resid(lm(y_one ~ c(1:n) + c(1:n)^2)),
               series = "2. One period: 12"),
    data.frame(time = 1:n,
               epsilon = resid(lm(y_two ~ c(1:n) + c(1:n)^2)),
               series = "3. Two periods: 12 and 4"),
    data.frame(time = 1:n,
               epsilon = resid(lm(y_tr_none ~ c(1:n) + c(1:n)^2)),
               series = "4. Trend, No periodicity"),
    data.frame(time = 1:n,
               epsilon = resid(lm(y_tr_one ~ c(1:n) + c(1:n)^2)),
               series = "5. Trend, One period: 12"),
    data.frame(time = 1:n,
               epsilon = resid(lm(y_tr_two ~ c(1:n) + c(1:n)^2)),
               series = "6. Trend, Two periods: 12 and 4")
  )

# Compute periodograms
lomescargle =
  lapply(
    detrended_y,
    function(X){
      lsp(X$epsilon,
          times = 1:n,
          type = "period",
          from = 2,
          to = min(24,nrow(X)/5),
          ofac = 10,
          alpha = 0.01,
          normalize = "standard",
          plot = FALSE)
    })



# Plot data ---------------------------------------------------------------

plot_list =
  lapply(
    1:length(dat),
    function(j){
      p1 =
        ggplot(dat[[j]],
               aes(x = time,
                   y = y)) +
        geom_point(size = 1.2, alpha = 0.65) +
        geom_line(linewidth = 0.35, alpha = 0.6) +
        labs(
          x = "Time",
          y = "Observed response"
        ) +
        theme_minimal(base_size = 14)
      p2 =
        data.frame(
          period = lomescargle[[j]]$scanned,
          power = lomescargle[[j]]$power
        ) |>
        ggplot(aes(x = period, y = power)) +
        geom_line(linewidth = 0.6) +
        geom_vline(
          xintercept = lomescargle[[j]]$peak.at[1],
          linetype = "dashed",
          color = "indianred",
          linewidth = 0.5
        ) +
        labs(
          x = "Period",
          y = "Lomb-Scargle power",
        ) +
        theme_minimal(base_size = 14)

      return(p1 / p2)
    })

plot_list[[1]]
plot_list[[4]]

plot_list[[2]]
plot_list[[5]]

plot_list[[3]]
plot_list[[6]]



# Fit sarimax model -------------------------------------------------------

# Use y_tr_one as an example moving forward.

# Find optimal order
aa =
  forecast::auto.arima(ts(y_tr_one,
                          frequency = 1/12),
                       d = 0,
                       D = 0,
                       max.p = 5,
                       max.q = 5,
                       xreg = X_saturated,
                       stationary = TRUE,
                       seasonal = FALSE,
                       approximation = FALSE,
                       stepwise = FALSE) |> # Contained in X instead
  forecast::arimaorder()
# The order corresponds to the residuals, so (p,d,q) = (1,0,0) is correct.

# Use BIC to determine the optimal model
fits =
  list(
    linear =
      forecast::Arima(ts(y_tr_one,
                         frequency = 1/12),
                      order = aa,
                      xreg = X_linear[,-1]),
    linear_seasonality =
      forecast::Arima(ts(y_tr_one,
                         frequency = 1/12),
                      order = aa,
                      xreg = X_linear_seasonality[,-1]),
    quad =
      forecast::Arima(ts(y_tr_one,
                         frequency = 1/12),
                      order = aa,
                      xreg = X_quad[,-1]),
    saturated =
      forecast::Arima(ts(y_tr_one,
                         frequency = 1/12),
                      order = aa,
                      xreg = X_saturated[,-1])
  )

sapply(fits,BIC)


# Fit final model
final_fit =
  stan_sarima(y_tr_one,
              order = aa,
              seasonal = c(0,0,0),
              xreg = X_linear_seasonality)

final_fit |>
  summary()

autoplot(final_fit)
autoplot(forecast(final_fit,
                  h = 12,
                  xreg =
                    model.matrix(~c(n+1:12) +
                                   cos(2*pi*c(n+1:12) / 12) + sin(2*pi*c(n+1:12) / 12))))


AirPassengers


time_scale <- "months"


ts(AirPassengers)
ap <- as.vector(AirPassengers)

# Find optimal order
aa =
  forecast::auto.arima(ts(ap,
                          frequency = 1/12),
                       d = 0,
                       D = 0,
                       max.p = 5,
                       max.q = 5,
                       ic = "aic",
                       xreg = X_saturated[1:144],
                       stationary = TRUE,
                       seasonal = FALSE,
                       approximation = FALSE,
                       stepwise = FALSE,
                       trace = TRUE) |> # Contained in X instead
  forecast::arimaorder()
# The order corresponds to the residuals, so (p,d,q) = (1,0,0) is correct.






# AR(2) model


## Generate data
set.seed(2026)

n <- 100

ar2_dat <- rep(NA, n)

phi_1 <- 0.7
phi_2 <- 0.2
sigma <- 2

## Simulate first two timepoints
ar2_dat[1] <- runif(n = 1, -10, 10)
ar2_dat[2] <- phi_1 * (ar2_dat[1]) + rnorm(n = 1, mean = 0, sd = sigma)


## Simulate the rest of data
for (i in 3:n){
  ar2_dat[i] <- phi_1 * (ar2_dat[i - 1]) + phi_2 * (ar2_dat[i - 2]) + rnorm(n = 1,mean = 0, sd = sigma)
}

## Center
ar2_dat_centered <- ar2_dat - mean(ar2_dat)

## Auto arima
aa =
  forecast::auto.arima(ts(ar2_dat_centered),
                       d = 0,
                       D = 0,
                       max.p = 5,
                       max.q = 5,
                       ic = "aic",
                       stationary = TRUE,
                       seasonal = FALSE,
                       approximation = FALSE,
                       stepwise = FALSE,
                       trace = TRUE) |> 
  forecast::arimaorder()

## Finds the correct AR Model
print(aa)




# Part 1 - Seasonality


## Simulate data

n <- 36 # Months

params <- list(
  yearly_seasonality = c(1,2,3),
  semiyearly_seasonality = c(2,4,5),
  ssq = c(3, 1, 2),
  autocorr = c(0.1, 0.3, 0.5),
  lintrend = c(1,2,3)
)

y_list <- lapply(X = c(1,2,3), FUN = function(X){

  y <- rep(NA, n)

  y[1] <- runif(n = 1, -10, 10)
  
  for (i in 2:n){
    y[i] <- params$lintrend[X] * i + params$autocorr[X] * y[i - 1] + (i %% 12) * params$yearly_seasonality[X] + rnorm(n = 1, 0, ssq)
  }

  y

})

plot(y_list[[1]], type = "l")
plot(y_list[[2]], type = "l")
plot(y_list[[3]], type = "l")


parms <- expand.grid(
  yearly_seasonality = c(0, 1, 2),
  semiyearly_seasonality = c(0, 1, 2),
  ssq = c(1, 2, 3, 4),
  autocorr = c(0.4, 0.8),
  lintrend = c(0, 1)
)

n <- 36

y_list <- lapply(X = 1:nrow(parms), FUN = function(X){

  y <- rep(NA, n)

  y[1] <- runif(n = 1, -10, 10)
  
  for (i in 2:n){
    y[i] <- parms$lintrend[X] * i + parms$autocorr[X] * y[i - 1] + (i %% 12) * parms$yearly_seasonality[X] + rnorm(n = 1, 0, ssq)
  }

  y

})

lapply(1:length(y_list), FUN = function(X){
  plot(y_list[[X]])
})







# Part 2 - Trend

# Part 3 - Model fit











