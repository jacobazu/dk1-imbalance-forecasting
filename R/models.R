# models, refit weekly on the year before. the same fit and predict for the backtest and the live run.
# direction: chances of down / none / up (mnl, xgb, their mean ens; clim = the hour's last 28 days).
# price: imbalance price = spot + spread. the spread at 10, 50 and 90%, two ways:
#   q   xgboost with the quantile loss on the spread itself
#   mix the ens chances mixed with recent spreads of each direction at a similar spot price

library(glmnet)
library(xgboost)

classes <- c(down = -1, none = 0, up = 1)
taus <- c(0.1, 0.5, 0.9)

# benchmark: share of each direction in that hour over the last 28 days (+0.5 smoothing)
clim_probs <- function(train, test, days = 28) {
  last <- max(train$date)
  counts <- train |>
    filter(date > last - days) |>
    count(hour, dir) |>
    complete(hour = 0:23, dir = classes, fill = list(n = 0)) |>
    mutate(n = n + 0.5) |>
    group_by(hour) |>
    mutate(p = n / sum(n)) |>
    ungroup() |>
    select(hour, dir, p) |>
    pivot_wider(names_from = dir, values_from = p)
  P <- as.matrix(counts[match(test$hour, counts$hour), as.character(classes)])
  colnames(P) <- names(classes)
  P
}

# hour, quarter and weekday as dummies, the rest scaled
model_matrix <- function(df, extra) {
  dummies <- function(x, levels, prefix) {
    m <- outer(x, levels[-1], "==") * 1
    colnames(m) <- paste0(prefix, levels[-1])
    m
  }
  cbind(dummies(df$hour, 0:23, "h"), dummies(df$qh, 0:3, "qh"), dummies(df$wday, 1:7, "wd"),
        as.matrix(df |> transmute(holiday, new_rule, spot = asinh(spot / 50), spot_rel = asinh(spot_rel / 50),
                                  spot_rank, spot_diff = asinh(spot_diff / 50), spot_neg, wpow, solar = solar / 100)),
        as.matrix(df[, extra]))
}

# multinomial lasso, lambda by bic
fit_mnl <- function(train, extra) {
  fit <- glmnet(model_matrix(train, extra), factor(train$dir, levels = classes), family = "multinomial",
                type.multinomial = "grouped")
  dev <- (1 - fit$dev.ratio) * fit$nulldev
  bic <- dev + log(nrow(train)) * fit$df * (length(classes) - 1)
  list(fit = fit, lambda = fit$lambda[which.min(bic)], extra = extra)
}
pred_mnl <- function(m, test) {
  P <- predict(m$fit, model_matrix(test, m$extra), s = m$lambda, type = "response")[, , 1, drop = FALSE][, , 1]
  if (is.null(dim(P))) P <- matrix(P, nrow = 1)
  colnames(P) <- names(classes)
  P
}

xgb_params <- list(learning_rate = 0.05, max_depth = 4, min_child_weight = 20, subsample = 0.8,
                   colsample_bytree = 0.8, nthread = 1)
xgb_fit <- function(params, X, y, seed) {
  set.seed(seed)
  m <- xgb.train(params = c(xgb_params, params), data = xgb.DMatrix(X, label = y), nrounds = 300, verbose = 0)
  xgb.save.raw(m)
}
xgb_pred <- function(raw, X, k) {
  P <- predict(xgb.load.raw(raw), X)
  if (is.null(dim(P))) P <- matrix(P, ncol = k, byrow = TRUE)
  P
}

# all models on one training set. seed = fit date
fit_all <- function(train, seed, cols = c(state_cols, realtime_cols)) {
  X <- as.matrix(train[, c(base_cols, cols)])
  list(cols = cols,
       mnl  = fit_mnl(train, cols),
       xgb  = xgb_fit(list(objective = "multi:softprob", num_class = 3), X, match(train$dir, classes) - 1, seed),
       q    = xgb_fit(list(objective = "reg:quantileerror", quantile_alpha = taus), X[!is.na(train$spread), ],
                      train$spread[!is.na(train$spread)], seed),
       clim = train |> filter(date > max(date) - 28) |> select(date, hour, dir))
}

# spreads known at `until` (60 days), per direction, to mix with the chances
spread_pools <- function(known, until, days = 60) {
  k <- known[!is.na(known$dir) & !is.na(known$spread) & known$time < until & known$time >= until - days(days), ]
  list(down = k[k$dir == -1, c("spot", "spread")], up = k[k$dir == 1, c("spot", "spread")])
}
# the k spreads with the closest spot price
near_spot <- function(pool, s, k = 300) {
  pool <- pool[order(pool$spot), ]
  k <- min(k, nrow(pool))
  lapply(s, \(x) {
    lo <- max(1, min(findInterval(x, pool$spot) - k %/% 2, nrow(pool) - k + 1))
    pool$spread[lo:(lo + k - 1)]
  })
}
# quantiles and mean of the mixture: down spreads with p(down), 0 with p(none), up spreads with p(up)
mixture <- function(P, pools, s) {
  down <- near_spot(pools$down, s); up <- near_spot(pools$up, s)
  Q <- t(sapply(seq_len(nrow(P)), \(i) {
    d <- down[[i]]; u <- up[[i]]
    v <- c(d, 0, u)
    w <- c(rep(P[i, "down"] / length(d), length(d)), P[i, "none"], rep(P[i, "up"] / length(u), length(u)))
    o <- order(v)
    c(v[o][pmin(findInterval(taus - 1e-9, cumsum(w[o])) + 1, length(v))], P[i, "down"] * mean(d) + P[i, "up"] * mean(u))
  }))
  colnames(Q) <- c("q10", "q50", "q90", "mean")
  Q
}

# every forecast for the test rows (one issue time or many). known = quarters with direction and spread, for the pools
predict_all <- function(m, test, known, lag_px) {
  X <- as.matrix(test[, c(base_cols, m$cols)])
  P <- list(clim = clim_probs(m$clim, test), mnl = pred_mnl(m$mnl, test),
            xgb = { x <- xgb_pred(m$xgb, X, 3); colnames(x) <- names(classes); x })
  P$ens <- (P$mnl + P$xgb) / 2
  Q <- xgb_pred(m$q, X, length(taus)); Q <- t(apply(Q, 1, sort)); colnames(Q) <- c("q10", "q50", "q90")
  M <- matrix(NA_real_, nrow(test), 4, dimnames = list(NULL, c("q10", "q50", "q90", "mean")))
  for (i in split(seq_len(nrow(test)), test$issue))
    M[i, ] <- mixture(P$ens[i, , drop = FALSE], spread_pools(known, test$issue[i[1]] - minutes(15 * (lag_px - 1))),
                      test$spot[i])
  key <- test |> select(issue, time, ahead, spot)
  rows <- \(kind, model, X) bind_cols(mutate(key, kind = kind, model = model), as_tibble(X))
  bind_rows(bind_rows(lapply(names(P), \(k) rows("direction", k, P[[k]]))),
            rows("price", "q", Q),
            rows("price", "mix", M[, 1:3, drop = FALSE]))
}

# the lean: long (+1) when the median spread is above the band, short (-1) below minus the band, flat (0) between.
# its result for 1 mwh is the lean times the spread that happened
lean_band <- 5
lean_of <- function(q50, band = lean_band) ifelse(q50 > band, 1, ifelse(q50 < -band, -1, 0))

# scores
log_loss <- function(P, dir) {
  P <- pmax(P, 1e-4); P <- P / rowSums(P)
  -log(P[cbind(seq_along(dir), match(dir, classes))])
}
pinball <- function(y, q10, q50, q90) {
  pb <- \(q, t) pmax(t * (y - q), (t - 1) * (y - q))
  (pb(q10, 0.1) + pb(q50, 0.5) + pb(q90, 0.9)) / 3
}
