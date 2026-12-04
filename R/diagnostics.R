# Diagnostics of a fit: the bootstrap distribution of the hazard ratio, and a
# test of proportional hazards in the final Cox model.

# the terms of the final model, from the settings of the fit
outcome_terms <- function(method, fit) {
  st <- fit$settings; d <- fit$data_outcome
  pick <- function(v) { v <- unlist(v); v[!is.na(v) & nzchar(v) & v %in% names(d)] }
  list(rhs = c("treated", if (method == "msm") intersect(c("crossed", "treated_crossed"), names(d)), pick(st$base_cov)),
       strata = pick(st$stratum), id = st$id %||% "id")
}

# the final Cox model refitted with survival::coxph
coxph_refit_model <- function(method, fit) {
  d <- fit$data_outcome
  tm <- outcome_terms(method, fit)
  rhs <- paste(c(tm$rhs, if (length(tm$strata)) sprintf("strata(%s)", paste(tm$strata, collapse = ", "))), collapse = " + ")
  if (method %in% c("ipcw", "msm")) {
    w <- if (isFALSE(fit$settings$stabilized_weights)) "unstabilized_weight" else "stabilized_weight"
    survival::coxph(stats::as.formula(sprintf("survival::Surv(tstart, tstop, event) ~ %s", rhs)), data = d,
                    weights = d[[w]], ties = "efron", cluster = d[[tm$id]])
  } else {
    survival::coxph(stats::as.formula(sprintf("survival::Surv(t_star, d_star) ~ %s", rhs)), data = d, ties = "efron")
  }
}
coxph_refit <- function(method, fit) unname(exp(stats::coef(coxph_refit_model(method, fit))[["treated"]]))

# Proportional hazards of the final model: trtswitch's zph_phregr() on a
# phregr() refit, or survival::cox.zph() where zph_phregr() does not apply
# (weighted counting-process models)
ph_check <- function(method, fit) {
  d <- fit$data_outcome
  if (is.null(d) || !"treated" %in% names(d)) return(NULL)
  res <- tryCatch({
    if (method %in% c("ipcw", "msm")) stop("weighted counting-process model")
    tm <- outcome_terms(method, fit)
    ph <- trtswitch::phregr(d, stratum = if (length(tm$strata)) tm$strata else "", time = "t_star", event = "d_star",
                            covariates = tm$rhs, ties = "efron")
    list(z = trtswitch::zph_phregr(ph), engine = "trtswitch::zph_phregr()")
  }, error = function(e) tryCatch(list(z = survival::cox.zph(coxph_refit_model(method, fit), transform = "km"),
                                       engine = "survival::cox.zph()"), error = function(e2) NULL))
  if (is.null(res)) return(NULL)
  tab <- res$z$table
  list(table = tab, p_treated = if ("treated" %in% rownames(tab)) tab["treated", "p"] else NA_real_,
       p_global = if ("GLOBAL" %in% rownames(tab)) tab["GLOBAL", "p"] else NA_real_, engine = res$engine, zph = res$z)
}

ph_status_row <- function(ph) {
  if (is.null(ph) || !is.finite(ph$p_treated)) return(NULL)
  st <- if (ph$p_treated < 0.05) "check" else "ok"
  data.frame(Item = "Proportional hazards of the adjusted analysis", Status = st,
             Detail = sprintf("Scaled Schoenfeld residuals for treatment: %s (%s)%s.", p_label(ph$p_treated), ph$engine,
                              if (st == "check") ". The hazard ratio may change over time: report it with that caveat" else ""),
             stringsAsFactors = FALSE)
}

ph_plot <- function(ph) {
  if (is.null(ph)) return(invisible(NULL))
  graphics::par(mar = c(4.2, 4.2, 1, 1), col.axis = COL_ITT, col.lab = COL_ITT)
  plot(ph$zph[1], resid = TRUE, se = TRUE, col = COL_ADJ, lwd = 2, xlab = "Time (Kaplan-Meier scale)",
       ylab = "Beta(t) for treatment")
  graphics::abline(h = 0, col = "#b9b8b3")
}

boot_plot <- function(fit) {
  b <- fit$hr_boots
  if (is.null(b) || !length(b)) return(NULL)
  ok <- is.finite(b) & b > 0
  if (sum(ok) < 2) return(NULL)
  ggplot2::ggplot(data.frame(hr = b[ok]), ggplot2::aes(x = hr)) +
    ggplot2::geom_histogram(bins = 40, fill = COL_ADJ, colour = "white", linewidth = 0.3) +
    ggplot2::geom_vline(xintercept = fit$hr, colour = COL_INK, linewidth = 0.8) +
    ggplot2::geom_vline(xintercept = fit$hr_CI, linetype = "22", colour = COL_ITT, linewidth = 0.6) +
    ggplot2::scale_x_log10() +
    ggplot2::labs(x = "Hazard ratio in each bootstrap resample (log scale)", y = "Resamples",
                  subtitle = sprintf("%d of %d resamples; %d failed. Solid: the estimate; dashed: the 95%% interval.",
                                     sum(ok), length(b), n_failed(fit))) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_line(colour = COL_GRID, linewidth = 0.4),
                   axis.text = ggplot2::element_text(colour = COL_ITT), axis.title = ggplot2::element_text(colour = COL_ITT, size = 11),
                   plot.subtitle = ggplot2::element_text(colour = COL_ITT, size = 11))
}
