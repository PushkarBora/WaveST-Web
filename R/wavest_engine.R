# ============================================================
#  WaveST engine
#  Based on the WaveST package (Yeasin, Paul & Singh, CRAN 0.1.0):
#    WaveSARIMA()  Wavelet based Spatial ARIMA  (forecast::auto.arima with wavelet regressors)
#    WaveSNN()     Wavelet based Spatial Neural Network (neuralnet with hyperparameter search)
#  Same steps as the package:
#    spatial transform B = Data %*% W  ->  lags of Data and B  ->  MODWT sub-series of every
#    lagged column  ->  time-ordered train / test split  ->  model  ->  RMSE, MAE, R2, MAPE
#  Changes for the web application:
#    * tsutils::lagmatrix() is included below (identical code), so tsutils is not needed.
#    * WaveSNN: the lagged data are aligned with the wavelet features (rows with missing lags
#      removed, as WaveSARIMA does). In WaveST 0.1.0 cbind(LagD, WaveletSeriesAB) stops with
#      "number of rows of matrices must match".
#    * Optional: seasonal period for auto.arima, min-max scaling for the neural network,
#      grid search over Lag / wavelet filter / wavelet level, feature construction done once
#      per setting and shared by all target locations.
# ============================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

WAVELET_FILTERS <- c("haar", "d4", "d6", "d8", "d10", "d12", "d14", "d16", "d18", "d20",
                     "la8", "la10", "la12", "la14", "la16", "la18", "la20",
                     "bl14", "bl18", "bl20", "c6", "c12", "c18", "c24", "c30")
NN_ALGORITHMS <- c("rprop+", "rprop-", "sag", "slr")

# tsutils::lagmatrix (Kourentzes), unchanged
wst_lagmatrix <- function(x, lag) {
  n <- length(x); k <- length(lag)
  mlg <- max(c(0, lag[lag > 0])); mld <- max(abs(c(0, lag[lag < 0])))
  lmat <- array(NA, c(n + mlg + mld, k))
  for (i in 1:k) lmat[(1 + lag[i] + mld):(n + lag[i] + mld), i] <- x
  lmat[(mld + 1):(mld + n), , drop = FALSE]
}

make_lagged_cbind <- function(M, maxLag) {
  M <- as.matrix(M)
  if (is.null(colnames(M))) colnames(M) <- paste0("X", 1:ncol(M))
  out <- NULL
  for (j in 1:ncol(M)) {
    Lj <- wst_lagmatrix(M[, j], 1:maxLag)
    colnames(Lj) <- paste0(colnames(M)[j], "_lag", 1:maxLag)
    out <- if (is.null(out)) Lj else cbind(out, Lj)
  }
  out
}

# ---------- spatial weights ----------
row_standardise <- function(W) { rs <- rowSums(W); rs[rs == 0] <- 1; W / rs }

weights_equal <- function(locs) {
  k <- length(locs); W <- matrix(1, k, k) - diag(k)
  if (k == 1) W <- matrix(1, 1, 1)
  W <- row_standardise(W); dimnames(W) <- list(locs, locs); W
}

haversine_km <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180; dlat <- (lat2 - lat1) * r; dlon <- (lon2 - lon1) * r
  a <- sin(dlat / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin(dlon / 2)^2
  2 * 6371 * asin(pmin(1, sqrt(a)))
}

weights_from_coords <- function(coords, locs, type = "idw", power = 1, knn = 2, cutoff = NULL, geographic = TRUE) {
  m <- match(locs, coords$Location)
  if (anyNA(m)) stop("Coordinates are missing for: ", paste(locs[is.na(m)], collapse = ", "))
  x <- coords$X[m]; y <- coords$Y[m]; k <- length(locs)
  D <- matrix(0, k, k)
  for (i in 1:k) for (j in 1:k) D[i, j] <- if (geographic) haversine_km(y[i], x[i], y[j], x[j]) else sqrt((x[i] - x[j])^2 + (y[i] - y[j])^2)
  W <- matrix(0, k, k)
  if (type == "idw") {
    W <- ifelse(D > 0, 1 / D^power, 0)
    if (!is.null(cutoff) && is.finite(cutoff) && cutoff > 0) W[D > cutoff] <- 0
  } else if (type == "knn") {
    for (i in 1:k) { o <- order(D[i, ]); o <- o[o != i]; W[i, o[seq_len(min(knn, k - 1))]] <- 1 }
  } else if (type == "band") {
    W <- (D > 0 & D <= cutoff) * 1
  }
  diag(W) <- 0
  W <- row_standardise(W)
  dimnames(W) <- list(locs, locs); dimnames(D) <- list(locs, locs)
  list(W = W, D = D)
}

# ---------- features (spatial lag + lags + MODWT) ----------
build_features <- function(Data_used, Bs_used, Lag, Wfilter, Wlevel, boundary = "periodic", fast = TRUE) {
  B <- Data_used %*% Bs_used
  colnames(B) <- paste0("B", 1:ncol(B))
  LagD <- make_lagged_cbind(Data_used, Lag)
  LagB <- make_lagged_cbind(B, Lag)
  AB_raw <- cbind(LagD, LagB)
  keep_rows <- stats::complete.cases(AB_raw)
  AB <- AB_raw[keep_rows, , drop = FALSE]
  if (nrow(AB) < 10) stop("Too few usable rows after lagging/NA removal.")
  WaveletSeriesAB <- NULL; J <- NA
  for (j in 1:ncol(AB)) {
    x <- as.numeric(AB[, j])
    Jmax <- max(1, floor(log2(length(x))))
    J <- min(Wlevel, Jmax)
    wt <- wavelets::modwt(x, filter = Wfilter, n.levels = J, boundary = boundary, fast = fast)
    Wmat <- do.call(cbind, wt@W[1:J]); colnames(Wmat) <- paste0(colnames(AB)[j], "_W", 1:J)
    Vmat <- matrix(wt@V[[J]], ncol = 1); colnames(Vmat) <- paste0(colnames(AB)[j], "_V", J)
    one <- cbind(Wmat, Vmat)
    WaveletSeriesAB <- if (is.null(WaveletSeriesAB)) one else cbind(WaveletSeriesAB, one)
  }
  feats <- as.data.frame(cbind(LagD[keep_rows, , drop = FALSE], WaveletSeriesAB), check.names = FALSE)
  list(B = B, keep_rows = keep_rows, features = feats, J = J, n_features = ncol(feats))
}

metrics <- function(a, p) {
  ok <- is.finite(a) & is.finite(p); a <- a[ok]; p <- p[ok]
  sst <- sum((a - mean(a))^2); sse <- sum((a - p)^2)
  c(RMSE = sqrt(mean((a - p)^2)), MAE = mean(abs(a - p)), R2 = if (sst == 0) NA else 1 - sse / sst,
    MAPE = mean(abs((a - p) / (abs(a) + 1e-8))) * 100)
}

acc_row <- function(target, tr, te) {
  data.frame(Target = target,
             Train_RMSE = tr[["RMSE"]], Test_RMSE = te[["RMSE"]], Train_MAE = tr[["MAE"]], Test_MAE = te[["MAE"]],
             Train_R2 = tr[["R2"]], Test_R2 = te[["R2"]], Train_MAPE = tr[["MAPE"]], Test_MAPE = te[["MAPE"]],
             stringsAsFactors = FALSE)
}

split_df <- function(Y, feats, Split) {
  df <- data.frame(Y = Y, feats, check.names = FALSE)
  df <- df[stats::complete.cases(df), , drop = FALSE]
  n <- nrow(df); n_train <- floor(Split * n)
  if (n_train < 5 || n - n_train < 1) stop("Too few observations for this train/test split.")
  list(train = df[1:n_train, , drop = FALSE], test = df[(n_train + 1):n, , drop = FALSE], n = n, n_train = n_train)
}

# ---------- WaveSARIMA for one target ----------
fit_wave_sarima_target <- function(Y, feats, Split, target, freq = 1) {
  s <- split_df(Y, feats, Split)
  y_train <- s$train$Y; y_test <- s$test$Y
  x_cols <- setdiff(names(s$train), "Y")
  x_train <- data.matrix(s$train[, x_cols, drop = FALSE]); x_test <- data.matrix(s$test[, x_cols, drop = FALSE])
  good <- apply(x_train, 2, function(z) all(is.finite(z)))
  x_train <- x_train[, good, drop = FALSE]; x_test <- x_test[, good, drop = FALSE]
  if (ncol(x_train) > 0) {
    nonconst <- apply(x_train, 2, function(z) stats::sd(z) > 0)
    x_train <- x_train[, nonconst, drop = FALSE]; x_test <- x_test[, nonconst, drop = FALSE]
  }
  if (ncol(x_train) > 0) {
    qrX <- qr(x_train); rnk <- qrX$rank
    if (rnk == 0) { x_train <- x_train[, 0, drop = FALSE]; x_test <- x_test[, 0, drop = FALSE] }
    else if (rnk < ncol(x_train)) { keep <- qrX$pivot[1:rnk]; x_train <- x_train[, keep, drop = FALSE]; x_test <- x_test[, keep, drop = FALSE] }
  }
  yts <- if (freq > 1) stats::ts(y_train, frequency = freq) else y_train
  fit <- if (ncol(x_train) > 0) forecast::auto.arima(yts, xreg = x_train) else forecast::auto.arima(yts)
  fc <- if (ncol(x_train) > 0) forecast::forecast(fit, h = length(y_test), xreg = x_test) else forecast::forecast(fit, h = length(y_test))
  pred_train <- as.numeric(stats::fitted(fit)); keep <- which(!is.na(pred_train))
  pred_test <- as.numeric(fc$mean)
  tr <- metrics(y_train[keep], pred_train[keep]); te <- metrics(y_test, pred_test)
  ord <- forecast::arimaorder(fit)
  g <- function(nm) if (nm %in% names(ord)) unname(ord[nm]) else NA
  info <- data.frame(Target = target, X_used = ncol(x_train),
                     ARIMA = paste0("ARIMA(", g("p"), ",", g("d"), ",", g("q"), ")",
                                    if (!is.na(g("P"))) paste0("(", g("P"), ",", g("D"), ",", g("Q"), ")[", g("Frequency") %||% g("m"), "]") else ""),
                     p = g("p"), d = g("d"), q = g("q"), P = g("P"), D = g("D"), Q = g("Q"), m = if (!is.na(g("Frequency"))) g("Frequency") else g("m"),
                     AICc = fit$aicc, stringsAsFactors = FALSE)
  lo <- if (!is.null(fc$lower)) as.numeric(fc$lower[, ncol(fc$lower)]) else NA
  hi <- if (!is.null(fc$upper)) as.numeric(fc$upper[, ncol(fc$upper)]) else NA
  list(acc = acc_row(target, tr, te), info = info, model = fit,
       pred = list(train = data.frame(Index = keep, Actual = y_train[keep], Predicted = pred_train[keep]),
                   test = data.frame(Index = (s$n_train + 1):s$n, Actual = y_test, Predicted = pred_test, Lower95 = lo, Upper95 = hi)))
}

# ---------- WaveSNN for one target ----------
fit_wave_snn_target <- function(Y, feats, Split, target, hidden_grid, threshold_grid, stepmax_grid, algorithm_grid,
                                scale = TRUE, seed = 123, select_by = "Test_RMSE", on_net = NULL) {
  s <- split_df(Y, feats, Split)
  x_cols <- setdiff(names(s$train), "Y")
  safe <- make.names(x_cols, unique = TRUE)               # neuralnet needs syntactic names
  X_train <- s$train[, x_cols, drop = FALSE]; X_test <- s$test[, x_cols, drop = FALSE]
  names(X_train) <- safe; names(X_test) <- safe
  Y_train <- s$train$Y; Y_test <- s$test$Y
  if (scale) {
    mn <- vapply(X_train, min, 0); mx <- vapply(X_train, max, 0); rg <- ifelse(mx - mn > 0, mx - mn, 1)
    X_train <- as.data.frame(sweep(sweep(as.matrix(X_train), 2, mn), 2, rg, "/"))
    X_test  <- as.data.frame(sweep(sweep(as.matrix(X_test), 2, mn), 2, rg, "/"))
    ymn <- min(Y_train); yrg <- max(Y_train) - ymn; if (yrg == 0) yrg <- 1
  } else { ymn <- 0; yrg <- 1 }
  back <- function(v) v * yrg + ymn
  train_data <- data.frame(Y = (Y_train - ymn) / yrg, X_train, check.names = FALSE)
  runs <- list(); fits <- list()
  n_net <- length(hidden_grid) * length(threshold_grid) * length(stepmax_grid) * length(algorithm_grid); j <- 0
  for (h in hidden_grid) for (thr in threshold_grid) for (sm in stepmax_grid) for (algo in algorithm_grid) {
    j <- j + 1
    if (!is.null(on_net)) on_net(list(j = j, n = n_net, hidden = paste(h, collapse = "-"), algo = algo, thr = thr, stepmax = sm, phase = "start"))
    set.seed(seed)
    fit <- try(suppressWarnings(neuralnet::neuralnet(Y ~ ., data = train_data, hidden = h, algorithm = algo,
                                                     threshold = thr, stepmax = sm, linear.output = TRUE)), silent = TRUE)
    key <- paste(paste(h, collapse = "-"), algo, thr, sm)
    ok <- !inherits(fit, "try-error") && !is.null(fit$weights)
    if (ok) {
      pt <- back(as.vector(neuralnet::compute(fit, X_train)$net.result))
      pv <- back(as.vector(neuralnet::compute(fit, X_test)$net.result))
      tr <- metrics(Y_train, pt); te <- metrics(Y_test, pv)
      runs[[key]] <- cbind(data.frame(Hidden = paste(h, collapse = "-"), Algorithm = algo, Threshold = thr, Stepmax = sm,
                                      Converged = TRUE, stringsAsFactors = FALSE), acc_row(target, tr, te)[, -1])
      fits[[key]] <- list(fit = fit, pt = pt, pv = pv)
      if (!is.null(on_net)) on_net(list(j = j, n = n_net, phase = "done", ok = TRUE, rmse = te[["RMSE"]]))
    } else {
      if (!is.null(on_net)) on_net(list(j = j, n = n_net, phase = "done", ok = FALSE))
      runs[[key]] <- data.frame(Hidden = paste(h, collapse = "-"), Algorithm = algo, Threshold = thr, Stepmax = sm, Converged = FALSE,
                                Train_RMSE = NA, Test_RMSE = NA, Train_MAE = NA, Test_MAE = NA, Train_R2 = NA, Test_R2 = NA,
                                Train_MAPE = NA, Test_MAPE = NA, stringsAsFactors = FALSE)
    }
  }
  tab <- do.call(rbind, runs); rownames(tab) <- NULL
  if (!any(tab$Converged)) stop("No neural network converged. Increase stepmax, use a larger threshold, or keep scaling on.")
  best <- names(runs)[tab$Converged][which.min(tab[[select_by]][tab$Converged])]
  b <- fits[[best]]; br <- runs[[best]]
  list(acc = cbind(Target = target, br[, c("Train_RMSE", "Test_RMSE", "Train_MAE", "Test_MAE", "Train_R2", "Test_R2", "Train_MAPE", "Test_MAPE")], stringsAsFactors = FALSE),
       info = data.frame(Target = target, Hidden = br$Hidden, Algorithm = br$Algorithm, Threshold = br$Threshold, Stepmax = br$Stepmax,
                         Inputs = length(x_cols), Steps = as.numeric(b$fit$result.matrix["steps", 1]),
                         Error = as.numeric(b$fit$result.matrix["error", 1]), Scaled = scale, stringsAsFactors = FALSE),
       tune = cbind(Target = target, tab, stringsAsFactors = FALSE), model = b$fit,
       pred = list(train = data.frame(Index = seq_len(nrow(s$train)), Actual = Y_train, Predicted = b$pt),
                   test = data.frame(Index = (s$n_train + 1):s$n, Actual = Y_test, Predicted = b$pv)))
}

# ---------- full run: grid over Lag x filter x level, all targets, one or both models ----------
#  Data : numeric matrix (time x locations)   W : k x k spatial matrix
#  cfg  : list(models, lags, filters, levels, split, targets, boundary, seed, freq, select_by,
#              hidden_grid, threshold_grid, stepmax_grid, algorithm_grid, scale)
run_wavest <- function(Data, W, cfg, progress = NULL) {
  Data <- as.matrix(Data); k <- min(ncol(Data), nrow(W), ncol(W))
  Data_used <- Data[, 1:k, drop = FALSE]; Bs_used <- as.matrix(W)[1:k, 1:k, drop = FALSE]
  targets <- cfg$targets %||% colnames(Data_used)
  combos <- expand.grid(Lag = cfg$lags, Filter = cfg$filters, Level = cfg$levels, stringsAsFactors = FALSE)
  n_net <- length(cfg$hidden_grid) * length(cfg$threshold_grid) * length(cfg$stepmax_grid) * length(cfg$algorithm_grid)
  unit_of <- function(mod) if (mod == "WaveSNN") n_net else 1          # work units: one per ARIMA, one per network
  n_steps <- nrow(combos) * length(targets) * length(cfg$models); step <- 0
  total_units <- nrow(combos) * length(targets) * sum(vapply(cfg$models, unit_of, 1)); units <- 0
  emit <- function(ev) if (!is.null(progress)) progress(c(ev, list(step = step, n_steps = n_steps, units = units, total_units = total_units)))
  emit(list(type = "start", n_settings = nrow(combos), n_targets = length(targets), models = cfg$models, n_net = n_net))
  tune_rows <- list(); best <- list(); errors <- list(); nn_tune <- list()
  sel <- cfg$select_by %||% "Test_RMSE"
  for (ci in seq_len(nrow(combos))) {
    cb <- combos[ci, ]
    setting <- sprintf("Lag %d, %s, J = %d", as.integer(cb$Lag), cb$Filter, as.integer(cb$Level))
    emit(list(type = "features", setting = setting, i = ci, n = nrow(combos)))
    ft <- tryCatch(build_features(Data_used, Bs_used, cb$Lag, cb$Filter, cb$Level, cfg$boundary %||% "periodic"),
                   error = function(e) e)
    if (inherits(ft, "error")) {
      errors[[length(errors) + 1]] <- data.frame(Model = "Features", Target = "all", Lag = cb$Lag, Filter = cb$Filter, Level = cb$Level,
                                                 Error = conditionMessage(ft), stringsAsFactors = FALSE)
      step <- step + length(targets) * length(cfg$models); units <- units + length(targets) * sum(vapply(cfg$models, unit_of, 1))
      emit(list(type = "result", ok = FALSE, model = "Features", target = "all", setting = setting, msg = conditionMessage(ft), secs = 0,
                n_targets = length(targets), n_net = if ("WaveSNN" %in% cfg$models) n_net else 0))
      next
    }
    for (mod in cfg$models) for (tg in targets) {
      step <- step + 1; u0 <- units; t0 <- Sys.time()
      emit(list(type = "fit", model = mod, target = tg, setting = setting, features = ft$n_features))
      on_net <- function(nv) {
        if (identical(nv$phase, "done")) units <<- u0 + nv$j
        emit(c(list(type = "net", model = mod, target = tg, setting = setting), nv))
      }
      Y <- as.numeric(Data_used[ft$keep_rows, tg])
      r <- tryCatch(
        if (mod == "WaveSARIMA") fit_wave_sarima_target(Y, ft$features, cfg$split, tg, cfg$freq %||% 1)
        else fit_wave_snn_target(Y, ft$features, cfg$split, tg, cfg$hidden_grid, cfg$threshold_grid, cfg$stepmax_grid,
                                 cfg$algorithm_grid, cfg$scale %||% TRUE, cfg$seed %||% 123, sel, on_net = on_net),
        error = function(e) e)
      units <- u0 + unit_of(mod)
      secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
      if (inherits(r, "error")) {
        msg <- conditionMessage(r)
        if (mod == "WaveSARIMA" && grepl("optim|non-finite|singular|xreg", msg, ignore.case = TRUE))
          msg <- paste0(msg, " - too many wavelet regressors (", ft$n_features, ") for the training length; use a smaller Lag or wavelet level")
        errors[[length(errors) + 1]] <- data.frame(Model = mod, Target = tg, Lag = cb$Lag, Filter = cb$Filter, Level = cb$Level,
                                                   Error = msg, stringsAsFactors = FALSE)
        emit(list(type = "result", ok = FALSE, model = mod, target = tg, setting = setting, msg = msg, secs = secs, n_net = n_net))
        next
      }
      row <- cbind(Model = mod, Lag = cb$Lag, Filter = cb$Filter, Level = cb$Level, J_used = ft$J, Features = ft$n_features, r$acc,
                   stringsAsFactors = FALSE)
      tune_rows[[length(tune_rows) + 1]] <- row
      emit(list(type = "result", ok = TRUE, model = mod, target = tg, setting = setting, secs = secs, n_net = n_net,
                rmse = r$acc$Test_RMSE, r2 = r$acc$Test_R2,
                detail = if (mod == "WaveSARIMA") paste0(r$info$ARIMA, ", ", r$info$X_used, " regressors")
                         else paste0("best network ", r$info$Hidden, " (", r$info$Algorithm, ")")))
      if (!is.null(r$tune)) nn_tune[[length(nn_tune) + 1]] <- cbind(Lag = cb$Lag, Filter = cb$Filter, Level = cb$Level, r$tune)
      key <- paste(mod, tg, sep = "|")
      if (is.null(best[[key]]) || isTRUE(row[[sel]] < best[[key]]$row[[sel]])) {
        r$row <- row; r$time_index <- which(ft$keep_rows); r$model_name <- mod
        best[[key]] <- r
      }
    }
  }
  tune <- if (length(tune_rows)) do.call(rbind, tune_rows) else NULL
  if (!is.null(tune)) { tune <- tune[order(tune$Model, tune$Target, tune[[sel]]), ]; rownames(tune) <- NULL }
  acc <- if (length(best)) do.call(rbind, lapply(best, function(b) b$row)) else NULL
  if (!is.null(acc)) rownames(acc) <- NULL
  list(accuracy = acc, tuning = tune, best = best,
       nn_tuning = if (length(nn_tune)) do.call(rbind, nn_tune) else NULL,
       errors = if (length(errors)) do.call(rbind, errors) else NULL,
       W = Bs_used, data = Data_used, cfg = cfg, k = k, targets = targets)
}

# MODWT decomposition of one series (for the wavelet plot)
modwt_decompose <- function(x, filter = "d4", level = 3, boundary = "periodic") {
  x <- as.numeric(x); x <- x[is.finite(x)]
  J <- min(level, max(1, floor(log2(length(x)))))
  wt <- wavelets::modwt(x, filter = filter, n.levels = J, boundary = boundary)
  out <- data.frame(Index = seq_along(x), Series = x)
  for (j in 1:J) out[[paste0("W", j)]] <- as.numeric(wt@W[[j]])
  out[[paste0("V", J)]] <- as.numeric(wt@V[[J]])
  out
}
