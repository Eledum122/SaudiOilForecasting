# =============================================================================
# 09_lstm_optional.R  -  regenerate the LSTM forecasts (optional)
# Needs the keras3 package with a working Python/TensorFlow backend:
#   install.packages("keras3"); keras3::install_keras()
# The main analysis does not run this file; it reads data/lstm_forecasts.csv.
# Results differ slightly from the stored file because of random initialisation.
# Set: one LSTM layer (16 units), 5 lagged growth rates in, 5 growth rates out,
# Adam (lr = 0.01), 300 epochs, average of 5 seeds.
# =============================================================================

source("R/00_setup.R")
library(keras3)

lstm_forecast <- function(y, L = 5, seeds = 1:5, epochs = 300) {
  g <- diff(y); mu <- mean(g); s <- sd(g); z <- (g - mu) / s
  n <- length(z) - L - H_MAX + 1
  X <- t(sapply(1:n, function(i) z[i:(i + L - 1)]))
  Y <- t(sapply(1:n, function(i) z[(i + L):(i + L + H_MAX - 1)]))
  X <- array(X, c(n, L, 1)); x_last <- array(tail(z, L), c(1, L, 1))
  preds <- sapply(seeds, function(sd_) {
    set_random_seed(sd_)
    model <- keras_model_sequential(input_shape = c(L, 1)) |>
      layer_lstm(16) |> layer_dense(H_MAX)
    model |> compile(optimizer = optimizer_adam(0.01), loss = "mse")
    model |> fit(X, Y, epochs = epochs, batch_size = n, verbose = 0)
    as.numeric(predict(model, x_last, verbose = 0))
  })
  g_hat <- rowMeans(preds) * s + mu
  tail(y, 1) + cumsum(g_hat)
}

origins <- oil$year[oil$year >= FIRST_CALIB]
out <- do.call(rbind, lapply(origins, function(o) {
  f <- lstm_forecast(oil$y[oil$year <= o])
  data.frame(origin = o, h = 1:H_MAX, f_log = f)
}))
write.csv(out, "data/lstm_forecasts.csv", row.names = FALSE)
