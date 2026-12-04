# Read-at-a-glance outputs: a before/after forest plot, a plain-language
# summary of the run, and a traffic-light version of the minimum set.
#
# Plot colours follow the dataviz method: identity is carried by the row
# labels (direct labels), so colour only separates the neutral ITT reference
# (grey) from adjusted results (categorical slot 1, blue); the run without
# re-censoring is the same blue with an open marker. Validated with
# validate_palette.js: CVD and normal-vision separation pass, both >= 3:1 on
# the surface; the grey is a deliberate neutral, not a series colour.

COL_ITT <- "#52514e"
COL_ADJ <- "#2a78d6"
COL_INK <- "#0b0b0b"
COL_GRID <- "#e6e5e0"

interval_label <- function(type, method = NULL) {
  if (is.null(type) || is.na(type)) return("")
  switch(type,
    "bootstrap" = "bootstrap of the whole procedure",
    "log-rank p-value" = ,                 # trtswitch 0.2.8
    "ITT log-rank p-value" = "ITT p-value preserved",
    "Cox model" = if (!is.null(method) && method %in% c("ipcw", "msm"))
      "Cox model, weights treated as known" else "Cox model, estimated parameter treated as known",
    type)
}

ci_text <- function(hr, lo, hi) sprintf("%s (%s, %s)", fmt(hr), fmt(lo), fmt(hi))

# rows for the before/after plot of one analysis
result_rows <- function(method, fit, fit0 = NULL, itt = NULL) {
  lab <- METHODS[[method]]$label
  rows <- data.frame(label = character(), hr = numeric(), lo = numeric(), hi = numeric(),
                     role = character(), stringsAsFactors = FALSE)
  add <- function(name, hr, lo, hi, role)
    rows[nrow(rows) + 1, ] <<- list(sprintf("%s\n%s", name, ci_text(hr, lo, hi)), hr, lo, hi, role)
  if (!is.null(itt)) add("ITT, unadjusted", itt$hr, itt$lower, itt$upper, "itt")
  add(sprintf("%s, %s", lab, interval_label(fit$hr_CI_type, method)), fit$hr, fit$hr_CI[1], fit$hr_CI[2], "adjusted")
  if (!is.null(fit0)) add(sprintf("%s, no re-censoring", lab), fit0$hr, fit0$hr_CI[1], fit0$hr_CI[2], "norecensor")
  rows
}

log_breaks <- function(lo, hi) {
  cand <- c(0.05, 0.1, 0.2, 0.25, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 1, 1.25, 1.5, 2, 3, 4, 5, 10, 20)
  b <- cand[cand >= lo * 0.95 & cand <= hi * 1.05]
  if (length(b) > 7) b <- b[unique(round(seq(1, length(b), length.out = 7)))]
  unique(c(b, 1))
}

estimate_plot <- function(rows, truth = NULL) {
  rows <- rows[is.finite(rows$hr) & is.finite(rows$lo) & is.finite(rows$hi), , drop = FALSE]
  if (!nrow(rows)) return(NULL)
  rows$label <- factor(rows$label, levels = rev(rows$label))
  rng <- range(c(rows$lo, rows$hi, 1, truth), na.rm = TRUE)
  cols <- c(itt = COL_ITT, adjusted = COL_ADJ, norecensor = COL_ADJ, method = COL_ADJ)
  shapes <- c(itt = 16, adjusted = 16, norecensor = 21, method = 16)
  g <- ggplot2::ggplot(rows, ggplot2::aes(y = label)) +
    ggplot2::geom_vline(xintercept = 1, colour = "#b9b8b3", linewidth = 0.5) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi, colour = role), width = 0,
                           linewidth = 0.8, orientation = "y") +
    ggplot2::geom_point(ggplot2::aes(x = hr, colour = role, shape = role), size = 3.4, stroke = 1.2,
                        fill = "white") +
    ggplot2::scale_colour_manual(values = cols, guide = "none") +
    ggplot2::scale_shape_manual(values = shapes, guide = "none") +
    ggplot2::scale_x_log10(breaks = log_breaks(rng[1], rng[2]),
                           expand = ggplot2::expansion(mult = c(0.06, 0.12))) +
    ggplot2::labs(x = "Hazard ratio (log scale); below 1 favors the experimental arm", y = NULL) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.major.x = ggplot2::element_line(colour = COL_GRID, linewidth = 0.4),
                   axis.text.y = ggplot2::element_text(colour = COL_INK, hjust = 0, lineheight = 1.05),
                   axis.text.x = ggplot2::element_text(colour = COL_ITT),
                   axis.title.x = ggplot2::element_text(colour = COL_ITT, size = 11))
  if (!is.null(truth) && is.finite(truth)) {
    g <- g + ggplot2::geom_vline(xintercept = truth, linetype = "22", colour = COL_ITT, linewidth = 0.6) +
      ggplot2::annotate("text", x = truth, y = Inf, label = sprintf(" true HR %s", fmt(truth)),
                        vjust = 1.3, hjust = 0, size = 3.6, colour = COL_ITT)
  }
  g
}

# IPE converges when psi equals minus the treatment coefficient of the AFT
# model refitted at psi (fit$fit_aft is that last fit). trtswitch (0.2.8, 0.2.9) does
# not report non-convergence (fit$fail is FALSE for the SHIVA01 example of the
# ipe vignette, where psi = 0.9531 and the refit gives 0.9498).
ipe_convergence <- function(fit, tol = 1e-4) {
  pe <- fit$fit_aft$parest
  if (is.null(pe) || !"treated" %in% pe$param || !is.finite(fit$psi %||% NA)) return(NULL)
  refit <- -pe$beta[pe$param == "treated"][1]
  list(psi = fit$psi, refit = refit, diff = abs(fit$psi - refit), ok = abs(fit$psi - refit) <= tol)
}

# plain-language summary of one run
narrative <- function(method, fit, fit0 = NULL, itt = NULL, truth = NULL, args = list()) {
  m <- METHODS[[method]]
  es <- fit$event_summary
  ctl <- if (!is.null(es)) es[es$treated == 0, , drop = FALSE] else NULL
  exp_arm <- if (!is.null(es)) es[es$treated == 1, , drop = FALSE] else NULL
  s <- character()
  if (method == "ipe") {
    cv <- ipe_convergence(fit)
    if (!is.null(cv) && !cv$ok) s <- c(s, sprintf(
      "IPE did not solve its fixed-point equation (psi = %s, but the AFT model refitted at this psi gives %s), so the estimate below should not be used.",
      fmt(cv$psi, 4), fmt(cv$refit, 4)))
  }
  if (!is.null(ctl) && nrow(ctl) && !is.null(ctl$switch_n)) {
    if (!is.null(ctl$pd_n)) {
      s <- c(s, sprintf("In the control arm, %d of %d patients progressed and %d switched (%.0f%% of all control patients).",
                        as.integer(ctl$pd_n), as.integer(ctl$n), as.integer(ctl$switch_n), ctl$switch_pct))
    } else {
      s <- c(s, sprintf("In the control arm, %d of %d patients switched (%.0f%%).",
                        as.integer(ctl$switch_n), as.integer(ctl$n), ctl$switch_pct))
    }
    if (!is.null(exp_arm) && nrow(exp_arm) && isTRUE(exp_arm$switch_n > 0))
      s <- c(s, sprintf("In the experimental arm, %d of %d switched, and both arms are adjusted.",
                        as.integer(exp_arm$switch_n), as.integer(exp_arm$n)))
  }
  hr_part <- sprintf("%s (95%% CI %s to %s; %s)", fmt(fit$hr), fmt(fit$hr_CI[1]), fmt(fit$hr_CI[2]),
                     interval_label(fit$hr_CI_type, method))
  s <- c(s, if (!is.null(itt))
    sprintf("Adjusting for switching with %s moved the hazard ratio from %s (ITT) to %s.", m$label, fmt(itt$hr), hr_part)
  else sprintf("The %s hazard ratio is %s.", m$label, hr_part))
  if (!is.null(fit0)) s <- c(s, sprintf("Without re-censoring, it is %s.", ci_text(fit0$hr, fit0$hr_CI[1], fit0$hr_CI[2])))
  if (!is.null(truth)) s <- c(s, sprintf("The true hazard ratio without switching is %s.", fmt(truth)))
  if (!is.null(ctl) && nrow(ctl) && all(c("event_n", "event_out_n") %in% names(ctl))) {
    lost <- as.integer(ctl$event_n - ctl$event_out_n)
    if (method %in% c("ipcw", "msm")) {
      if (method == "ipcw") s <- c(s, sprintf("Censoring switchers at the switch leaves %d of %d control events in the weighted analysis.",
                                              as.integer(ctl$event_out_n), as.integer(ctl$event_n)))
    } else if (isTRUE(args$recensor)) {
      s <- c(s, if (lost == 0) "Re-censoring did not remove any control event."
             else sprintf("Re-censoring turned %d of %d control events into censored observations.", lost, as.integer(ctl$event_n)))
    }
  }
  if (isTRUE(args$boot)) {
    nf <- n_failed(fit)
    s <- c(s, if (nf == 0) sprintf("None of the %d bootstrap replicates failed.", as.integer(args$n_boot))
           else sprintf("%d of %d bootstrap replicates failed; report this.", nf, as.integer(args$n_boot)))
  } else {
    s <- c(s, "The interval is not bootstrapped, so it is too narrow; turn on the bootstrap for the interval to report.")
  }
  paste(s, collapse = " ")
}

# minimum set to deliver, with a status for each item: ok, check, problem
STATUS_BADGE <- c(ok = "bg-success", check = "bg-warning text-dark", problem = "bg-danger")
STATUS_TEXT <- c(ok = "OK", check = "Check", problem = "Problem")

status_rows <- function(method, fit, args, stats = list(), seconds = NA) {
  out <- list()
  add <- function(item, status, detail) out[[length(out) + 1]] <<- data.frame(
    Item = item, Status = status, Detail = detail, stringsAsFactors = FALSE)

  # diagnostics of the estimation step
  if (method %in% c("rpsftm", "tsegest")) {
    gs <- if (is.null(args$gridsearch)) TRUE else isTRUE(args$gridsearch)
    roots <- fit$psi_roots %||% numeric()
    if (!is.finite(fit$psi %||% NA)) add("Root of Z(psi)", "problem", "No estimate of psi: widen the search range (low_psi, hi_psi) or check the data.")
    else if (!gs) add("Root of Z(psi)", "check", "Root finding returns one root; grid search would show whether there are others.")
    else if (length(roots) <= 1) add("Root of Z(psi)", "ok", "One root in the search range (Plots: p_z).")
    else add("Root of Z(psi)", "check", sprintf("%d roots: the one closest to zero is used, and the CI uses the extreme roots. Report all.", length(roots)))
  }
  if (method == "ipe") {
    cv <- ipe_convergence(fit)
    if (!is.null(cv)) {
      if (cv$ok) add("IPE convergence", "ok", sprintf("Converged: refitting the AFT model at psi = %s gives %s.",
                                                    fmt(cv$psi, 4), fmt(cv$refit, 4)))
      else add("IPE convergence", "problem", sprintf(paste(
        "The fixed-point equation is not solved: psi = %s, but the AFT model refitted at this psi gives %s (difference %s).",
        "Do not use this estimate as it is (see the ipe vignette). trtswitch does not flag this."),
        fmt(cv$psi, 4), fmt(cv$refit, 4), formatC(cv$diff, format = "g", digits = 2)))
    }
  }
  if (method %in% c("ipe", "tsesimp"))
    add(if (method == "ipe") "AFT model" else "Stage-1 AFT model", "ok",
        "Inspect the residual plot (Plots: p_res) for the chosen distribution.")
  if (method %in% c("ipcw", "msm")) {
    w <- fit$weight_summary
    if (!is.null(w) && nrow(w)) {
      w0 <- w[w$treated == 0, , drop = FALSE]
      mx <- max(w0$Max); mn <- w0$Mean[1]
      st <- if (mx > 10 || abs(mn - 1) > 0.2) "check" else "ok"
      add("Weights (control arm)", st,
          sprintf("Mean %.2f, max %.2f. Rule of thumb: stabilized weights should average near 1, and a few large weights deserve a look (Plots: p_w).", mn, mx))
    }
  }
  if (method %in% c("tsesimp", "tsegest") && !is.null(stats$n_non)) {
    st <- if (stats$n_non < 5) "problem" else if (stats$n_non < 10) "check" else "ok"
    add("Progressed control patients who did not switch", st,
        sprintf("%d (stage 1 compares them with %d switchers). Rule of thumb: fewer than 10 makes stage 1 fragile.", stats$n_non, stats$n_sw))
    if (!is.null(stats$gap)) add("Time from progression to switch", if (stats$gap[["negative"]] > 0) "check" else "ok",
        sprintf("Median %.3g, max %.3g%s. trtswitch rescales from progression, so the gap counts as treated.",
                stats$gap[["median"]], stats$gap[["max"]],
                if (stats$gap[["negative"]] > 0) sprintf("; %d switched before progression", as.integer(stats$gap[["negative"]])) else ""))
  }

  add("Counterfactual or weighted KM by arm", "ok", "Plots: p_kmstar / p_km.")

  es <- fit$event_summary
  ctl <- if (!is.null(es)) es[es$treated == 0, , drop = FALSE] else NULL
  if (method %in% c("ipcw", "msm")) {
    if (!is.null(ctl) && nrow(ctl)) add("Control events in the outcome model", "ok",
        sprintf("%d of %d.", as.integer(ctl$event_out_n), as.integer(ctl$event_n)))
  } else if (!isTRUE(args$recensor)) {
    add("Re-censoring", "check", "Off. NICE TSD 24 asks for results with and without re-censoring.")
  } else if (!is.null(ctl) && nrow(ctl)) {
    lost <- as.integer(ctl$event_n - ctl$event_out_n); tot <- as.integer(ctl$event_n)
    add("Control events lost to re-censoring", if (tot > 0 && lost / tot > 0.2) "check" else "ok",
        sprintf("%d of %d (%.0f%%). Rule of thumb: above 20%% is a notable loss of information.", lost, tot, 100 * lost / max(1, tot)))
  }

  if (!isTRUE(args$boot)) {
    add("Bootstrap", "check", "Not run: the interval treats the estimated parameter or weights as known, or borrows the ITT p-value, and is too narrow.")
  } else {
    nf <- n_failed(fit); nb <- as.integer(args$n_boot)
    add("Failed bootstrap replicates", if (nf == 0) "ok" else if (nf / nb <= 0.1) "check" else "problem",
        sprintf("%d of %d. Pre-specify how failures are handled and report the count.", nf, nb))
  }
  add("Software, version, seed", "ok",
      sprintf("R %s; trtswitch %s; seed %s%s.", getRversion(), utils::packageVersion("trtswitch"),
              if (isTRUE(args$boot)) args$seed else "n/a", if (is.finite(seconds)) sprintf("; %.1f s", seconds) else ""))
  do.call(rbind, out)
}

status_table_ui <- function(rows) {
  tags$table(class = "table table-sm align-middle small",
    tags$thead(tags$tr(tags$th("Item"), tags$th("Status"), tags$th("In this run"))),
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) tags$tr(
      tags$td(rows$Item[i]),
      tags$td(span(class = paste("badge", STATUS_BADGE[[rows$Status[i]]]), STATUS_TEXT[[rows$Status[i]]])),
      tags$td(rows$Detail[i])))))
}

# ---- what the adjustment did to the curves -------------------------------
COL_ARM <- c(Control = "#eb6834", Experimental = "#2a78d6")   # categorical slots 2 and 1; validated

km_steps <- function(fit_sf, arm, version) {
  data.frame(time = c(0, fit_sf$time), surv = c(1, fit_sf$surv), arm = arm, version = version,
             stringsAsFactors = FALSE)
}

# observed and adjusted Kaplan-Meier curves by arm; NULL when the method has
# no single counterfactual curve (MSM)
km_overlay_data <- function(method, fit, data, map) {
  if (method == "msm") return(NULL)
  m <- METHODS[[method]]
  obs <- if (m$format == "counting") {
    d <- data[order(data[[map$id]], data[[map$tstop]]), ]
    d <- d[!duplicated(d[[map$id]], fromLast = TRUE), ]
    data.frame(time = d[[map$tstop]], event = as.integer(d[[map$event]]), treated = d[[map$treat]])
  } else data.frame(time = data[[map$time]], event = as.integer(data[[map$event]]), treated = data[[map$treat]])
  out <- list()
  for (g in c(0, 1)) {
    arm <- if (g == 1) "Experimental" else "Control"
    o <- obs[obs$treated == g, ]
    out[[length(out) + 1]] <- km_steps(survival::survfit(survival::Surv(time, event) ~ 1, data = o), arm, "Observed")
    do <- fit$data_outcome
    if (is.null(do)) next
    a <- do[do$treated == g, , drop = FALSE]
    sf <- if (method == "ipcw") {
      w <- if (isFALSE(fit$settings$stabilized_weights)) a$unstabilized_weight else a$stabilized_weight
      survival::survfit(survival::Surv(tstart, tstop, event) ~ 1, data = a, weights = w)
    } else survival::survfit(survival::Surv(t_star, d_star) ~ 1, data = a)
    out[[length(out) + 1]] <- km_steps(sf, arm, if (method == "ipcw") "Adjusted (weighted)" else "Adjusted (counterfactual)")
  }
  d <- do.call(rbind, out)
  # an arm with no switching is not adjusted: keep only its observed curve
  for (arm in unique(d$arm)) {
    a <- d[d$arm == arm, ]
    ad <- a[a$version != "Observed", ]; ob <- a[a$version == "Observed", ]
    if (nrow(ad) == nrow(ob) && isTRUE(all.equal(ad$surv, ob$surv)) && isTRUE(all.equal(ad$time, ob$time)))
      d <- d[!(d$arm == arm & d$version != "Observed"), ]
  }
  d
}

km_overlay_plot <- function(d) {
  if (is.null(d) || !nrow(d)) return(NULL)
  d$version <- factor(d$version, levels = intersect(c("Observed", "Adjusted (counterfactual)", "Adjusted (weighted)"),
                                                    unique(d$version)))
  ggplot2::ggplot(d, ggplot2::aes(time, surv, colour = arm, linetype = version, group = interaction(arm, version))) +
    ggplot2::geom_step(linewidth = 0.8) +
    ggplot2::scale_colour_manual(values = COL_ARM, name = NULL) +
    ggplot2::scale_linetype_manual(values = c("Observed" = "22", "Adjusted (counterfactual)" = "solid",
                                              "Adjusted (weighted)" = "solid"), name = NULL) +
    ggplot2::scale_y_continuous(limits = c(0, 1), labels = function(x) paste0(round(100 * x), "%")) +
    ggplot2::labs(x = "Time", y = "Survival") +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(legend.position = "top", legend.justification = "left",
                   panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major = ggplot2::element_line(colour = COL_GRID, linewidth = 0.4),
                   axis.text = ggplot2::element_text(colour = COL_ITT),
                   axis.title = ggplot2::element_text(colour = COL_ITT, size = 11))
}
