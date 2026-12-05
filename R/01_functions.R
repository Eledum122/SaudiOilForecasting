# =============================================================================
# 01_functions.R  -  all helper functions used by the analysis scripts
# =============================================================================

# -----------------------------------------------------------------------------
# A. Structural breaks
# -----------------------------------------------------------------------------

# Bai-Perron broken trend: y_t = a_j + b_j * t (each regime has its own a and b)
# Returns SSR, BIC and LWZ for m = 0..M breaks and the break dates.
bai_perron_trend <- function(y, trim = 0.15, M = 5, min_seg = NULL) {
  n  <- length(y); tt <- seq_len(n)
  h  <- if (is.null(min_seg)) floor(trim * n) else max(floor(trim * n), min_seg)
  bp <- breakpoints(y ~ tt, h = h, breaks = M)
  res <- lapply(0:M, function(m) {
    if (m > 0 && all(is.na(breakpoints(bp, breaks = m)$breakpoints))) return(NULL)
    bk  <- if (m == 0) integer(0) else breakpoints(bp, breaks = m)$breakpoints
    S   <- if (m == 0) sum(residuals(lm(y ~ tt))^2) else
      sum(residuals(lm(y ~ breakfactor_or_one(n, bk) / tt - 1))^2)
    k   <- 3 * m + 2                         # 2 coefficients per regime + break dates
    data.frame(m = m, SSR = S,
               BIC = n * log(S / n) + k * log(n),
               LWZ = n * log(S / (n - k)) + 0.299 * k * log(n)^2.1,
               breaks = paste(bk, collapse = ","))
  })
  do.call(rbind, res)
}

# Regime factor (one level when there is no break)
breakfactor_or_one <- function(n, bk) {
  if (length(bk) == 0) return(factor(rep(1, n)))
  factor(findInterval(seq_len(n), bk + 1) + 1)
}

# Trend growth (% per year) in each regime
regime_trend_growth <- function(y, years, bk) {
  edges <- c(0, bk, length(y))
  do.call(rbind, lapply(seq_len(length(edges) - 1), function(j) {
    idx <- (edges[j] + 1):edges[j + 1]
    b   <- coef(lm(y[idx] ~ idx))[2]
    data.frame(regime = paste0(years[min(idx)], "-", years[max(idx)]),
               trend_growth = round(100 * b, 1))
  }))
}

# ICSS test of Inclan and Tiao (1994) for breaks in variance (iterated)
icss <- function(x, crit = 1.358, min_len = 10) {
  x <- x - mean(x)
  find <- function(z, offset) {
    if (length(z) < min_len) return(integer(0))
    Ck <- cumsum(z^2); n <- length(z)
    D  <- Ck / Ck[n] - seq_len(n) / n
    k  <- which.max(abs(D)); stat <- sqrt(n / 2) * abs(D[k])
    if (stat <= crit) return(integer(0))
    c(find(z[1:k], offset), offset + k, find(z[(k + 1):n], offset + k))
  }
  sort(find(x, 0))                 # index of the last observation of each regime
}

# -----------------------------------------------------------------------------
# B. Forecasting models  (each returns list(mean, sd) for h = 1..H_MAX, log scale)
# -----------------------------------------------------------------------------

fc_rw <- function(y) {
  s <- sd(diff(y))
  list(mean = rep(tail(y, 1), H_MAX), sd = s * sqrt(1:H_MAX))
}

fc_rw_drift <- function(y) {
  d <- diff(y)
  list(mean = tail(y, 1) + mean(d) * (1:H_MAX), sd = sd(d) * sqrt(1:H_MAX))
}

# ARIMA(p,1,q) with drift, p,q <= 2, chosen by AIC
fc_arima <- function(y) {
  best <- NULL
  for (p in 0:2) for (q in 0:2) {
    fit <- tryCatch(Arima(y, order = c(p, 1, q), include.drift = TRUE),
                    error = function(e) NULL)
    if (!is.null(fit) && (is.null(best) || fit$aic < best$aic)) best <- fit
  }
  f <- forecast(best, h = H_MAX, level = 95)
  list(mean = as.numeric(f$mean),
       sd = as.numeric(f$upper - f$mean) / qnorm(0.975))
}

fc_arima_roll <- function(y) fc_arima(tail(y, ROLL_WINDOW))

fc_ets <- function(y) {
  fit <- ets(y, model = "AAN", damped = TRUE)
  f   <- forecast(fit, h = H_MAX, level = 95)
  list(mean = as.numeric(f$mean),
       sd = as.numeric(f$upper - f$mean) / qnorm(0.975))
}

# Real-time break model: detect breaks with data up to the origin,
# then fit a linear trend with AR(1) errors after the last break
fc_breaktrend <- function(y) {
  tab  <- bai_perron_trend(y, M = 3, min_seg = 4)
  bk   <- tab$breaks[which.min(tab$BIC)]
  last <- if (bk == "") 0 else max(as.integer(strsplit(bk, ",")[[1]]))
  seg  <- y[(last + 1):length(y)]; n <- length(seg)
  fit  <- tryCatch(Arima(seg, order = c(1, 0, 0), xreg = 1:n, include.mean = TRUE),
                   error = function(e) Arima(seg, order = c(1, 0, 0), xreg = 1:n,
                                             include.mean = TRUE, method = "ML"))
  f    <- forecast(fit, xreg = (n + 1):(n + H_MAX), level = 95)
  list(mean = as.numeric(f$mean),
       sd = as.numeric(f$upper - f$mean) / qnorm(0.975))
}

# Two-regime Markov switching model for growth (switching mean and variance),
# estimated by maximum likelihood with the Hamilton filter
# (argument is called 'growth', not 'g', because optim() would read 'g' as 'gr')
ms_negloglik <- function(par, growth) {
  g <- growth
  mu <- par[1:2]; sg <- exp(par[3:4])
  p11 <- plogis(par[5]); p22 <- plogis(par[6])
  P  <- matrix(c(p11, 1 - p11, 1 - p22, p22), 2)        # P[i, j] = Pr(s_t = i | s_{t-1} = j)
  xi <- c(1 - p22, 1 - p11) / (2 - p11 - p22)           # stationary probabilities
  ll <- 0
  for (t in seq_along(g)) {
    pred <- P %*% xi
    dens <- dnorm(g[t], mu, sg)
    lik  <- sum(pred * dens)
    if (!is.finite(lik) || lik <= 0) return(1e10)
    xi <- (pred * dens) / lik
    ll <- ll + log(lik)
  }
  attr(ll, "xi") <- xi
  -ll
}

fc_markov <- function(y, n_sim = 4000, n_start = 20) {
  g <- diff(y); best <- NULL
  for (i in seq_len(n_start)) {                         # several random starts
    start <- c(quantile(g, c(0.3, 0.7)) + rnorm(2, 0, sd(g) / 4),
               log(sd(g)) + rnorm(2, 0, 0.3), 2, 2)
    fit <- tryCatch(optim(start, ms_negloglik, growth = g, method = "Nelder-Mead",
                          control = list(maxit = 4000)), error = function(e) NULL)
    if (!is.null(fit) && (is.null(best) || fit$value < best$value)) best <- fit
  }
  par <- best$par
  mu <- par[1:2]; sg <- exp(par[3:4])
  p11 <- plogis(par[5]); p22 <- plogis(par[6])
  P  <- matrix(c(p11, 1 - p11, 1 - p22, p22), 2)
  xi <- as.numeric(attr(ms_negloglik(par, g), "xi"))
  # simulate future growth paths
  st    <- sample(1:2, n_sim, replace = TRUE, prob = xi)
  paths <- matrix(0, n_sim, H_MAX)
  for (h in 1:H_MAX) {
    st <- vapply(st, function(s) sample(1:2, 1, prob = P[, s]), 1L)
    paths[, h] <- rnorm(n_sim, mu[st], sg[st])
  }
  lev <- tail(y, 1) + t(apply(paths, 1, cumsum))
  list(mean = colMeans(lev), sd = apply(lev, 2, sd))
}

MODELS <- list("RW" = fc_rw, "RW-drift" = fc_rw_drift, "ARIMA-exp" = fc_arima,
               "ARIMA-roll20" = fc_arima_roll, "ETS-damped" = fc_ets,
               "BreakTrend-AR" = fc_breaktrend, "MS-2reg" = fc_markov)

# -----------------------------------------------------------------------------
# C. Forecast comparison tests
# -----------------------------------------------------------------------------

# Diebold-Mariano test with the Harvey-Leybourne-Newbold correction
# (squared-error loss). Positive statistic = model 1 is worse.
dm_hln <- function(e1, e2, h) {
  d <- e1^2 - e2^2; n <- length(d); dbar <- mean(d)
  gam <- sapply(0:(h - 1), function(k) mean((d[(k + 1):n] - dbar) * (d[1:(n - k)] - dbar)))
  v <- (gam[1] + 2 * sum(gam[-1])) / n
  if (v <= 0) v <- gam[1] / n
  stat <- dbar / sqrt(v) * sqrt((n + 1 - 2 * h + h * (h - 1) / n) / n)
  c(stat = stat, p = 2 * pt(-abs(stat), df = n - 1))
}

# Giacomini-Rossi fluctuation test: rolling DM statistic (positive = model beats benchmark)
gr_fluctuation <- function(e_model, e_bench, window) {
  d <- e_bench^2 - e_model^2; s <- sd(d); n <- length(d)
  sapply(window:n, function(j) sqrt(window) * mean(d[(j - window + 1):j]) / s)
}

# Model confidence set (Hansen, Lunde and Nason, 2011), range statistic,
# moving-block bootstrap. Returns the MCS p-value of each model.
mcs_pvalues <- function(L, B = 5000, block = 2) {
  n <- nrow(L); models <- colnames(L); pval <- setNames(rep(NA, ncol(L)), models)
  idx_boot <- replicate(B, {
    starts <- sample(1:(n - block + 1), ceiling(n / block), replace = TRUE)
    as.vector(sapply(starts, function(s) s:(s + block - 1)))[1:n]
  })
  alive <- models; p_run <- 0
  while (length(alive) > 1) {
    Ls   <- L[, alive, drop = FALSE]
    dbar <- outer(colMeans(Ls), colMeans(Ls), "-")
    boot <- apply(idx_boot, 2, function(ix) {
      m <- colMeans(Ls[ix, , drop = FALSE]); outer(m, m, "-")
    })
    boot <- array(boot, c(length(alive), length(alive), B))
    se   <- sqrt(apply(sweep(boot, 1:2, dbar)^2, 1:2, mean)); diag(se) <- 1
    t_obs  <- abs(dbar / se); T_obs <- max(t_obs)
    T_boot <- apply(sweep(boot, 1:2, dbar), 3, function(b) max(abs(b / se)))
    p_run  <- max(p_run, mean(T_boot >= T_obs))
    worst  <- alive[which.max(rowSums(dbar / se))]
    pval[worst] <- p_run
    alive <- setdiff(alive, worst)
  }
  pval[alive] <- 1
  pval
}

# -----------------------------------------------------------------------------
# D. Prediction intervals
# -----------------------------------------------------------------------------

conformal_q <- function(scores, alpha) {
  n <- length(scores); k <- ceiling((n + 1) * (1 - alpha))
  sort(scores)[min(k, n)]
}

interval_score <- function(l, u, y, alpha) {
  (u - l) + 2 / alpha * (l - y) * (y < l) + 2 / alpha * (y - u) * (y > u)
}

# Builds the four interval types for one model and one horizon.
# d: forecasts of one model at one horizon, sorted by origin, with columns
#    origin, target, f (log forecast), sd (model sd), y (log outcome)
build_intervals <- function(d, alpha, gamma = 0.05, first_eval = FIRST_EVAL) {
  d <- d[order(d$origin), ]; d$E <- d$y - d$f
  a_t <- alpha; aci_hw <- rep(NA, nrow(d)); used <- rep(FALSE, nrow(d)); out <- list()
  for (i in seq_len(nrow(d))) {
    past <- which(d$target <= d$origin[i])
    for (j in past) if (!used[j]) {                    # ACI update with newly observed errors
      used[j] <- TRUE
      if (!is.na(aci_hw[j])) a_t <- a_t + gamma * (alpha - (abs(d$E[j]) > aci_hw[j]))
    }
    if (d$origin[i] < first_eval || length(past) < 5) next
    sc <- abs(d$E[past]); z <- qnorm(1 - alpha / 2)
    aci <- if (a_t <= 0) 2 * max(sc) else if (a_t >= 1) 0 else
      min(quantile(sc, 1 - a_t, type = 7), 2 * max(sc))
    aci_hw[i] <- aci
    hw <- c("Model-based" = z * d$sd[i],
            "Conformal"   = conformal_q(sc, alpha),
            "ACI"         = aci,
            "Rolling-10"  = z * sqrt(mean(tail(d$E[past], ROLL_ERRORS)^2)))
    for (m in names(hw)) if (!is.na(hw[m])) {
      l <- d$f[i] - hw[m]; u <- d$f[i] + hw[m]
      out[[length(out) + 1]] <- data.frame(
        method = m, origin = d$origin[i], target = d$target[i],
        cover = as.numeric(d$y[i] >= l & d$y[i] <= u),
        width = 100 * (u - l), IS = 100 * interval_score(l, u, d$y[i], alpha))
    }
  }
  do.call(rbind, out)
}
