# ============================================================
#  WaveST : interactive plots (plotly)
# ============================================================

COL_SARIMA <- "#be185d"; COL_SNN <- "#0369a1"; COL_ACTUAL <- "#2a1520"; COL_GOLD <- "#f59e0b"
MODEL_COLS <- c(WaveSARIMA = COL_SARIMA, WaveSNN = COL_SNN)
SERIES_PAL <- c("#be185d", "#0369a1", "#f59e0b", "#059669", "#7c3aed", "#dc2626", "#0891b2", "#a16207", "#4d7c0f", "#db2777",
                "#1d4ed8", "#ea580c")
series_cols <- function(n) if (n <= length(SERIES_PAL)) SERIES_PAL[seq_len(n)] else grDevices::hcl.colors(n, "Dark 3")

pconf <- function(p, file = "WaveST_plot") {
  plotly::config(p, displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"),
                 toImageButtonOptions = list(format = "png", filename = file, scale = 3))
}
base_layout <- function(p, xlab = "", ylab = "", ...) {
  plotly::layout(p, xaxis = list(title = xlab, zeroline = FALSE, gridcolor = "#f0e2e8"),
                 yaxis = list(title = ylab, zeroline = FALSE, gridcolor = "#f0e2e8"),
                 legend = list(orientation = "h", x = 0, y = 1.1), hovermode = "x unified",
                 font = list(family = "Inter, Segoe UI, sans-serif"), margin = list(t = 50), ...)
}

# time axis: real dates when available, else the index
time_axis <- function(prep) if (prep$kind %in% c("date", "datetime")) prep$data$.x else seq_len(nrow(prep$data))

plot_all_series <- function(prep, locs, scale = FALSE) {
  x <- time_axis(prep); cols <- series_cols(length(locs)); p <- plotly::plot_ly()
  for (i in seq_along(locs)) {
    y <- prep$data[[locs[i]]]; if (scale) y <- (y - mean(y, na.rm = TRUE)) / stats::sd(y, na.rm = TRUE)
    p <- plotly::add_lines(p, x = x, y = y, name = locs[i], line = list(color = cols[i], width = 1.8),
                           text = prep$data$.label, hovertemplate = paste0(locs[i], ": %{y:.2f}<extra></extra>"))
  }
  pconf(base_layout(p, prep$time_name, if (scale) "Standardised value (z-score)" else "Value"), "WaveST_series")
}

plot_heat <- function(M, title = "", digits = 2, colorscale = NULL, zmid = NULL, file = "WaveST_heatmap") {
  k <- nrow(M); lab <- rownames(M)
  cs <- colorscale %||% list(c(0, "#fff7fa"), c(0.5, "#ef9fc0"), c(1, "#9d174d"))
  txt <- matrix(formatC(M, digits = digits, format = "f"), k)
  p <- plotly::plot_ly(x = lab, y = lab, z = M, type = "heatmap", colorscale = cs, zmid = zmid, text = txt,
                       hovertemplate = "Row %{y}<br>Column %{x}<br>Value %{z:.3f}<extra></extra>", showscale = TRUE)
  if (k <= 15) {
    rngz <- range(M, na.rm = TRUE); mid <- if (is.null(zmid)) NA else zmid
    dark <- if (is.null(zmid)) as.vector(t(M)) > rngz[1] + 0.6 * diff(rngz) else abs(as.vector(t(M)) - mid) > 0.6 * max(abs(rngz - mid))
    p <- plotly::add_annotations(p, x = rep(lab, times = k), y = rep(lab, each = k), text = as.vector(t(txt)), showarrow = FALSE,
                                 font = list(size = if (k > 10) 9 else 12, color = ifelse(dark, "#ffffff", "#2a1520")))
  }
  p <- plotly::layout(p, title = list(text = title, font = list(size = 14)), xaxis = list(title = "", side = "bottom"),
                      yaxis = list(title = "", autorange = "reversed"), margin = list(l = 90, b = 80, t = 40),
                      font = list(family = "Inter, Segoe UI, sans-serif"))
  pconf(p, file)
}

# network of the spatial weights: coordinates when available, otherwise a circle
plot_weights_network <- function(W, coords = NULL) {
  k <- nrow(W); lab <- rownames(W)
  if (!is.null(coords) && all(lab %in% coords$Location)) {
    m <- match(lab, coords$Location); x <- coords$X[m]; y <- coords$Y[m]; xl <- "X / Longitude"; yl <- "Y / Latitude"
  } else { a <- 2 * pi * (seq_len(k) - 1) / k; x <- cos(a); y <- sin(a); xl <- ""; yl <- "" }
  p <- plotly::plot_ly()
  wmax <- max(W[row(W) != col(W)], na.rm = TRUE); if (!is.finite(wmax) || wmax == 0) wmax <- 1
  for (i in 1:k) for (j in 1:k) if (i < j && (W[i, j] > 0 || W[j, i] > 0)) {
    wv <- max(W[i, j], W[j, i])
    p <- plotly::add_lines(p, x = c(x[i], x[j]), y = c(y[i], y[j]), line = list(color = "rgba(190,24,93,0.55)", width = 1 + 6 * wv / wmax),
                           hoverinfo = "text", text = sprintf("%s \u2194 %s<br>w(%s,%s) = %.3f<br>w(%s,%s) = %.3f", lab[i], lab[j], lab[i], lab[j], W[i, j], lab[j], lab[i], W[j, i]),
                           showlegend = FALSE)
  }
  p <- plotly::add_markers(p, x = x, y = y, text = lab, marker = list(size = 18, color = COL_GOLD, line = list(color = "#3b0d24", width = 2)),
                           hovertemplate = "%{text}<extra></extra>", showlegend = FALSE)
  p <- plotly::add_text(p, x = x, y = y, text = lab, textposition = "top center", textfont = list(size = 12, color = "#3b0d24"), showlegend = FALSE)
  p <- plotly::layout(p, xaxis = list(title = xl, zeroline = FALSE, showgrid = xl != "", showticklabels = xl != ""),
                      yaxis = list(title = yl, zeroline = FALSE, showgrid = yl != "", showticklabels = yl != "", scaleanchor = if (xl == "") "x" else NULL),
                      margin = list(t = 30), font = list(family = "Inter, Segoe UI, sans-serif"))
  pconf(p, "WaveST_spatial_network")
}

plot_split <- function(prep, target, ntrain_rows) {
  x <- time_axis(prep); y <- prep$data[[target]]; n <- length(y)
  p <- plotly::plot_ly()
  p <- plotly::add_lines(p, x = x[1:ntrain_rows], y = y[1:ntrain_rows], name = "Training", line = list(color = COL_SNN, width = 2),
                         text = prep$data$.label[1:ntrain_rows], hovertemplate = "%{text}: %{y:.2f}<extra>Training</extra>")
  p <- plotly::add_lines(p, x = x[ntrain_rows:n], y = y[ntrain_rows:n], name = "Test", line = list(color = COL_SARIMA, width = 2),
                         text = prep$data$.label[ntrain_rows:n], hovertemplate = "%{text}: %{y:.2f}<extra>Test</extra>")
  pconf(base_layout(p, prep$time_name, target), "WaveST_split")
}

plot_wavelet <- function(dec, labels, title = "") {
  comps <- setdiff(names(dec), "Index"); n <- length(comps)
  cols <- c(COL_ACTUAL, series_cols(n - 1))
  plots <- lapply(seq_along(comps), function(i) {
    nm <- comps[i]
    pl <- plotly::plot_ly(x = dec$Index, y = dec[[nm]], type = "scatter", mode = "lines", name = nm,
                          line = list(color = if (i == 1) COL_ACTUAL else if (grepl("^V", nm)) COL_GOLD else cols[i], width = 1.4),
                          text = labels, hovertemplate = paste0("%{text}<br>", nm, ": %{y:.3f}<extra></extra>"))
    plotly::layout(pl, yaxis = list(title = list(text = if (i == 1) "Series" else nm, font = list(size = 11)), zeroline = i > 1, zerolinecolor = "#e5d5dc"))
  })
  p <- plotly::subplot(plots, nrows = n, shareX = TRUE, titleY = TRUE, heights = c(0.22, rep(0.78 / (n - 1), n - 1)))
  p <- plotly::layout(p, showlegend = FALSE, title = list(text = title, font = list(size = 14)), margin = list(t = 45),
                      font = list(family = "Inter, Segoe UI, sans-serif"), xaxis = list(title = "Observation"))
  pconf(p, "WaveST_wavelet_decomposition")
}

plot_spatial_lag <- function(prep, target, Bvec) {
  x <- time_axis(prep)
  p <- plotly::plot_ly()
  p <- plotly::add_lines(p, x = x, y = prep$data[[target]], name = paste(target, "(observed)"), line = list(color = COL_ACTUAL, width = 1.8))
  p <- plotly::add_lines(p, x = x, y = Bvec, name = "Spatially weighted series (Data \u00d7 W)", line = list(color = COL_GOLD, width = 1.8, dash = "dot"))
  pconf(base_layout(p, prep$time_name, "Value"), "WaveST_spatial_lag")
}

# actual vs predicted over time.  fit: best result for one model/target; prep: prepared data
plot_fit <- function(prep, target, fits) {
  x <- time_axis(prep); lab <- prep$data$.label
  p <- plotly::plot_ly()
  p <- plotly::add_lines(p, x = x, y = prep$data[[target]], name = "Actual", line = list(color = COL_ACTUAL, width = 2),
                         text = lab, hovertemplate = "Actual: %{y:.2f}<extra></extra>")
  split_x <- NULL
  for (nm in names(fits)) {
    f <- fits[[nm]]; ti <- f$time_index; col <- MODEL_COLS[[nm]]
    tr <- f$pred$train; te <- f$pred$test
    xr <- x[ti[tr$Index]]; xt <- x[ti[te$Index]]
    if (!is.null(te$Lower95) && all(is.finite(te$Lower95))) {
      p <- plotly::add_ribbons(p, x = xt, ymin = te$Lower95, ymax = te$Upper95, name = paste(nm, "95% interval"),
                               fillcolor = "rgba(190,24,93,0.12)", line = list(width = 0), hoverinfo = "skip")
    }
    p <- plotly::add_lines(p, x = xr, y = tr$Predicted, name = paste(nm, "(training fit)"),
                           line = list(color = col, width = 1.4, dash = "dot"), hovertemplate = paste0(nm, " fit: %{y:.2f}<extra></extra>"))
    p <- plotly::add_lines(p, x = xt, y = te$Predicted, name = paste(nm, "(test prediction)"),
                           line = list(color = col, width = 2.6), hovertemplate = paste0(nm, " test: %{y:.2f}<extra></extra>"))
    split_x <- xt[1]
  }
  p <- base_layout(p, prep$time_name, target)
  if (!is.null(split_x)) {
    sx <- if (inherits(split_x, "Date")) as.character(split_x) else split_x
    p <- plotly::layout(p, shapes = list(list(type = "line", x0 = sx, x1 = sx, yref = "paper", y0 = 0, y1 = 1,
                                             line = list(color = "#6f5b66", dash = "dash", width = 1))),
                        annotations = list(list(x = sx, y = 1, yref = "paper", text = "Test period \u2192", showarrow = FALSE,
                                                xanchor = "left", yanchor = "bottom", font = list(size = 11, color = "#6f5b66"))))
  }
  pconf(p, paste0("WaveST_fit_", target))
}

plot_scatter <- function(fits, target) {
  p <- plotly::plot_ly(); rng <- NULL
  for (nm in names(fits)) {
    te <- fits[[nm]]$pred$test; rng <- range(c(rng, te$Actual, te$Predicted), na.rm = TRUE)
    p <- plotly::add_markers(p, x = te$Actual, y = te$Predicted, name = nm, marker = list(color = MODEL_COLS[[nm]], size = 9, opacity = 0.8),
                             hovertemplate = "Actual %{x:.2f}<br>Predicted %{y:.2f}<extra></extra>")
  }
  p <- plotly::add_lines(p, x = rng, y = rng, name = "1:1 line", line = list(color = "#9ca3af", dash = "dash"), hoverinfo = "skip")
  p <- base_layout(p, "Actual (test)", "Predicted (test)"); p <- plotly::layout(p, hovermode = "closest")
  pconf(p, paste0("WaveST_scatter_", target))
}

plot_residuals <- function(prep, fits, target) {
  x <- time_axis(prep); p <- plotly::plot_ly()
  for (nm in names(fits)) {
    f <- fits[[nm]]; ti <- f$time_index
    for (part in c("train", "test")) {
      d <- f$pred[[part]]
      p <- plotly::add_markers(p, x = x[ti[d$Index]], y = d$Actual - d$Predicted, name = paste(nm, part),
                               marker = list(color = MODEL_COLS[[nm]], size = if (part == "test") 8 else 5, opacity = if (part == "test") 0.9 else 0.45,
                                             symbol = if (part == "test") "diamond" else "circle"),
                               hovertemplate = "Residual %{y:.2f}<extra></extra>")
    }
  }
  p <- base_layout(p, prep$time_name, "Residual (actual \u2212 predicted)")
  p <- plotly::layout(p, shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0, line = list(color = "#6f5b66", dash = "dash"))),
                      hovermode = "closest")
  pconf(p, paste0("WaveST_residuals_", target))
}

plot_metric_bars <- function(acc, metric = "Test_RMSE") {
  p <- plotly::plot_ly()
  for (nm in unique(acc$Model)) {
    a <- acc[acc$Model == nm, ]
    p <- plotly::add_bars(p, x = a$Target, y = a[[metric]], name = nm, marker = list(color = MODEL_COLS[[nm]]),
                          text = formatC(a[[metric]], digits = 3, format = "fg"), textposition = "outside",
                          hovertemplate = paste0(nm, "<br>%{x}: %{y:.4f}<extra></extra>"))
  }
  p <- base_layout(p, "Location (target)", gsub("_", " ", metric))
  p <- plotly::layout(p, barmode = "group", hovermode = "closest")
  pconf(p, paste0("WaveST_", metric))
}

plot_tuning <- function(tune, target, model, metric = "Test_RMSE") {
  d <- tune[tune$Target == target & tune$Model == model, ]
  if (!nrow(d)) return(NULL)
  d$Setting <- paste0("Lag ", d$Lag, " | ", d$Filter, " | J=", d$Level)
  d <- d[order(d[[metric]]), ]
  d$Setting <- factor(d$Setting, levels = rev(d$Setting))
  p <- plotly::plot_ly(d, y = ~Setting, x = d[[metric]], type = "bar", orientation = "h",
                       marker = list(color = ifelse(seq_len(nrow(d)) == 1, COL_GOLD, MODEL_COLS[[model]])),
                       hovertemplate = paste0("%{y}<br>", metric, ": %{x:.4f}<extra></extra>"))
  p <- plotly::layout(p, xaxis = list(title = gsub("_", " ", metric)), yaxis = list(title = ""), margin = list(l = 160, t = 30),
                      font = list(family = "Inter, Segoe UI, sans-serif"))
  pconf(p, "WaveST_tuning")
}
