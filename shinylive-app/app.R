# =============================================================================
# Statistical Analysis Web App — Shinylive (WebR)
# Phase 1: Complete 6-step wizard for in-browser statistical analysis
#
# All computation runs client-side via WebR/WASM. No data leaves the browser.
# =============================================================================

library(shiny)

# --- WebR detection and package installation ---------------------------------

is_webr <- function() {
  Sys.getenv("WEBR") != "" ||
    isTRUE(grepl("wasm", R.version$platform)) ||
    exists("webr", mode = "environment")
}

install_if_needed <- function(pkg_name) {
  if (!requireNamespace(pkg_name, quietly = TRUE)) {
    # Try webr::install first (works in Shinylive), fall back to install.packages
    tryCatch(
      webr::install(pkg_name, quiet = TRUE),
      error = function(e) {
        tryCatch(
          install.packages(pkg_name, repos = "https://cloud.r-project.org", quiet = TRUE),
          error = function(e2) NULL
        )
      }
    )
    # Force-load into the R session
    tryCatch(
      suppressPackageStartupMessages(
        library(pkg_name, character.only = TRUE, quietly = TRUE)
      ),
      error = function(e) NULL
    )
  }
}

# --- WebR-safe HTML table rendering ------------------------------------------

#' Render a data.frame as a publication-quality HTML table
df_to_html_table <- function(df, title = NULL, id = NULL, footnote = NULL) {
  if (is.null(df) || nrow(df) == 0) return("<p class='text-muted'>No data to display.</p>")
  id_attr <- if (!is.null(id)) paste0(' id="', id, '"') else ""
  html <- paste0('<div', id_attr, '>')
  if (!is.null(title)) {
    html <- paste0(html,
      '<p style="font-weight:bold; font-size:14px; margin-bottom:4px;">',
      htmltools::htmlEscape(title), '</p>')
  }
  html <- paste0(html,
    '<table style="width:100%; border-collapse:collapse; font-size:13px; ',
    'font-family: \'Segoe UI\', Tahoma, Geneva, Verdana, sans-serif; margin-bottom:8px;">',
    '<thead><tr style="border-top:2px solid #333; border-bottom:1px solid #333;">')
  for (col in names(df)) {
    html <- paste0(html,
      '<th style="padding:6px 10px; text-align:left; font-weight:bold;">',
      htmltools::htmlEscape(col), '</th>')
  }
  html <- paste0(html, '</tr></thead><tbody>')
  for (i in seq_len(nrow(df))) {
    # Bottom border on last row
    bdr <- if (i == nrow(df)) ' style="border-bottom:2px solid #333;"' else ""
    html <- paste0(html, '<tr', bdr, '>')
    for (j in seq_len(ncol(df))) {
      val <- df[i, j]
      if (is.numeric(val)) val <- round(val, 4)
      cell_text <- htmltools::htmlEscape(as.character(val))
      # Convert **bold** markdown to HTML bold (after escaping, safe)
      cell_text <- gsub("\\*\\*(.+?)\\*\\*", "<strong>\\1</strong>", cell_text)
      # Indent lines starting with spaces
      indent <- ""
      if (grepl("^\\s{2,}", as.character(val))) {
        indent <- "padding-left:20px;"
      }
      html <- paste0(html,
        '<td style="padding:4px 10px; border-bottom:1px solid #eee;', indent, '">',
        cell_text, '</td>')
    }
    html <- paste0(html, '</tr>')
  }
  html <- paste0(html, '</tbody></table>')
  if (!is.null(footnote)) {
    html <- paste0(html,
      '<p style="font-size:11px; color:#666; margin-top:2px; font-style:italic;">',
      htmltools::htmlEscape(footnote), '</p>')
  }
  html <- paste0(html, '</div>')
  html
}

# --- Helper functions ---------------------------------------------------------

#' Detect variable types using heuristics
#' Character/factor -> categorical
#' Numeric with <=10 unique non-NA values -> categorical
#' Otherwise numeric -> numeric
classify_variables <- function(df) {
  types <- sapply(names(df), function(col) {
    x <- df[[col]]
    if (inherits(x, c("Date", "POSIXct", "POSIXlt"))) return("date")
    if (is.factor(x) || is.character(x) || is.logical(x)) return("categorical")
    if (is.numeric(x) || is.integer(x)) {
      n_unique <- length(unique(na.omit(x)))
      if (n_unique <= 10) return("categorical")
      return("numeric")
    }
    "other"
  })
  data.frame(variable = names(df), type = unname(types), stringsAsFactors = FALSE)
}

# Variable labels are a standard R attribute (including haven imports).
qs_variable_label <- function(x) {
  label <- attr(x, "label", exact = TRUE)
  if (is.character(label) && length(label) == 1L && !is.na(label)) label else ""
}

qs_edit_variable <- function(data, var_types, variable, label, new_type) {
  pos <- match(variable, var_types$variable)
  if (is.na(pos) || !variable %in% names(data)) stop("Select a valid variable.")
  old <- data[[variable]]
  old_type <- var_types$type[pos]
  if (!identical(new_type, old_type) &&
      (!old_type %in% c("numeric", "categorical") || !new_type %in% c("numeric", "categorical")))
    stop("This variable type cannot be changed.")
  label <- trimws(label)
  if (identical(new_type, old_type) && identical(label, qs_variable_label(old)))
    return(list(data = data, var_types = var_types, changed = FALSE))
  x <- old
  if (identical(new_type, "numeric") && !identical(old_type, "numeric") && !is.numeric(x)) {
    converted <- suppressWarnings(as.numeric(as.character(x)))
    if (any(!is.na(x) & (is.na(converted) | !is.finite(converted))))
      stop(paste0(variable, ": cannot convert to continuous without losing non-missing values. No changes applied."))
    x <- converted
  }
  # Numeric categoricals retain their original values: the analysis routines
  # factor them only in the analysis copy. Keep raw names for reproducibility.
  attr(x, "label") <- if (nzchar(label)) label else NULL
  data[[variable]] <- x
  var_types$type[pos] <- new_type
  list(data = data, var_types = var_types, changed = TRUE)
}

qs_label_note <- function(data, vars) {
  vars <- intersect(unique(vars), names(data))
  labels <- vapply(data[vars], qs_variable_label, character(1))
  labels <- labels[nzchar(labels)]
  if (length(labels)) paste0("Variable labels: ", paste(names(labels), labels, sep = " = ", collapse = "; "), ".") else NULL
}

#' Prepare data for modelling: convert detected categoricals to factor
prepare_model_data <- function(df, var_types) {
  for (i in seq_len(nrow(var_types))) {
    v <- var_types$variable[i]
    if (var_types$type[i] == "categorical" && v %in% names(df)) {
      if (!is.factor(df[[v]])) {
        df[[v]] <- factor(df[[v]])
      }
    }
  }
  df
}

#' Coerce an outcome/event variable to numeric 0/1 for logistic/Cox models.
#' Returns list(values = numeric 0/1 vector, event_label = level coded as 1),
#' or NULL when the variable has more than two distinct non-missing values.
to_binary01 <- function(x) {
  if (is.logical(x)) {
    return(list(values = as.numeric(x), event_label = "TRUE"))
  }
  if (is.numeric(x)) {
    vals <- sort(unique(na.omit(x)))
    if (length(vals) < 1 || length(vals) > 2) return(NULL)
    if (all(vals %in% c(0, 1))) {
      return(list(values = as.numeric(x), event_label = "1"))
    }
    return(list(values = as.numeric(x == vals[length(vals)]),
                event_label = as.character(vals[length(vals)])))
  }
  f <- factor(x)
  if (nlevels(f) != 2) return(NULL)
  list(values = as.numeric(f) - 1, event_label = levels(f)[2])
}

#' Coerce an outcome to a non-negative integer count for Poisson/neg-binomial
#' models. Returns the numeric vector, or NULL if the values are not counts.
to_count <- function(x) {
  if (is.factor(x)) x <- suppressWarnings(as.numeric(as.character(x)))
  if (is.character(x)) x <- suppressWarnings(as.numeric(x))
  if (!is.numeric(x)) return(NULL)
  vals <- na.omit(x)
  if (length(vals) == 0) return(NULL)
  if (any(vals < 0) || any(vals %% 1 != 0)) return(NULL)
  as.numeric(x)
}

# Modified-Poisson uses sandwich inference even without clustering.
qs_rr_vcov <- function(fit, cluster = NULL) {
  if (anyNA(coef(fit))) stop("Aliased coefficients prevent robust inference.")
  if (is.null(cluster)) return(sandwich::vcovHC(fit, type = "HC1"))
  if (length(cluster) != nobs(fit) || anyNA(cluster) || length(unique(cluster)) < 2L)
    stop("Robust inference requires a non-missing cluster for every fitted row and at least two clusters.")
  sandwich::vcovCL(fit, cluster = cluster, type = "HC1")
}

# Fit a separate logit model on the same rows for bounded marginal risks.
qs_binary_risks <- function(fit, data, exposure, cluster = NULL) {
  mf <- model.frame(fit)
  rows <- match(rownames(mf), rownames(data))
  if (anyNA(rows)) stop("Could not align the standardisation population.")
  if (!is.null(cluster) && length(cluster) == nrow(data)) cluster <- cluster[rows]
  d <- data[rows, , drop = FALSE]
  y <- model.response(mf)
  if (is.null(exposure) || !length(exposure) || !exposure %in% names(fit$xlevels) ||
      !all(y %in% c(0, 1))) return(NULL)
  lev <- fit$xlevels[[exposure]]
  d[[exposure]] <- factor(d[[exposure]], levels = lev)
  n <- as.integer(table(d[[exposure]]))
  e <- vapply(lev, function(g) as.integer(sum(y[d[[exposure]] == g])), integer(1))
  observed <- data.frame(Group = lev, Events = unname(e), N = n,
                         Risk = unname(e)/n, check.names = FALSE)
  result <- list(observed = observed, adjusted = NULL, contrasts = NULL, warning = character())
  ans <- tryCatch({
    warnings <- character()
    logit <- withCallingHandlers(glm(formula(fit), data = d, family = binomial(),
                                     na.action = na.fail, contrasts = fit$contrasts),
                                 warning = function(w) {
                                   warnings <<- c(warnings, conditionMessage(w))
                                   invokeRestart("muffleWarning")
                                 })
    if (!isTRUE(logit$converged) || isTRUE(logit$boundary) || length(warnings) ||
        any(!is.finite(coef(logit))))
      stop("The separate logistic model was unstable; only observed risks are shown.")
    v <- qs_rr_vcov(logit, cluster)
    if (any(!is.finite(v))) stop("Uncertainty could not be calculated.")
    ctr <- if (is.null(cluster)) qnorm(.975) else qt(.975, df = length(unique(cluster))-1)
    riskgrad <- lapply(lev, function(g) {
      cf <- d
      cf[[exposure]] <- factor(rep(g, nrow(d)), levels = lev)
      mm <- model.matrix(delete.response(terms(logit)), cf,
                         contrasts.arg = logit$contrasts, xlev = logit$xlevels)
      pr <- plogis(drop(mm %*% coef(logit)))
      list(risk = mean(pr), grad = colMeans(mm * (pr * (1-pr))))
    })
    risks <- vapply(riskgrad, function(o) o$risk, numeric(1))
    grads <- do.call(rbind, lapply(riskgrad, function(o) o$grad))
    se <- function(g) sqrt(pmax(0, rowSums((g %*% v) * g)))
    ses <- se(grads)
    risk_ci <- ctr * ses / (risks*(1-risks))
    ref <- if (is.null(logit$contrasts[[exposure]])) NULL else
      tryCatch({
        f <- factor(lev, levels = lev)
        contrasts(f) <- logit$contrasts[[exposure]]
        which(rowSums(abs(contrasts(f))) == 0)
      }, error = function(e) integer())
    if (length(ref) != 1L) ref <- 1L
    others <- setdiff(seq_along(lev), ref)
    rd <- risks[others] - risks[ref]
    delta <- ctr * se(sweep(grads[others,,drop=FALSE], 2L, grads[ref,], "-"))
    list(adjusted = data.frame(Group = lev, Risk = risks,
                               Lower = plogis(qlogis(risks) - risk_ci),
                               Upper = plogis(qlogis(risks) + risk_ci)),
         contrasts = data.frame(Group = lev[others], Reference = lev[ref],
                                Difference = rd, Lower = pmax(-1,rd-delta),
                                Upper = pmin(1,rd+delta)))
  }, error = function(e) e)
  if (inherits(ans, "error")) {
    result$warning <- conditionMessage(ans)
  } else {
    result$adjusted <- ans$adjusted
    result$contrasts <- ans$contrasts
  }
  if (!is.null(cluster) && length(unique(cluster)) < 30L)
    result$warning <- c(result$warning, "With few clusters, confidence intervals may be unreliable.")
  result
}

qs_binary_risks_html <- function(x) {
  if (is.null(x)) return(NULL)
  shiny::tagList(
    shiny::h4("Binary outcome risks"),
    shiny::p("Observed risks describe the fitted sample. Standardised risks average model-predicted probabilities over that same sample at each exposure level. They use a separate logistic model, not the modified-Poisson predictions."),
    shiny::p("Intervals use robust delta-method standard errors. Differences are percentage-point differences when multiplied by 100; estimates are not automatically causal."),
    lapply(x$warning, function(w) shiny::p(class = "text-warning", w)),
    shiny::HTML(df_to_html_table(x$observed, title = "Observed risks")),
    if (!is.null(x$adjusted)) shiny::HTML(df_to_html_table(x$adjusted, title = "Standardised risks (95% CI)")),
    if (!is.null(x$contrasts)) shiny::HTML(df_to_html_table(x$contrasts, title = "Standardised risk differences (95% CI)"))
  )
}

#' Short and full labels for exponentiated estimates, by model type
exp_label <- function(model_type) {
  switch(model_type, "riskratio" = "RR", "cox" = "HR", "poisson" = "IRR", "negbin" = "IRR", "OR")
}
exp_label_full <- function(model_type) {
  switch(model_type,
         "riskratio" = "Risk Ratios",
         "cox" = "Hazard Ratios",
         "poisson" = "Incidence Rate Ratios",
         "negbin" = "Incidence Rate Ratios",
         "Odds Ratios")
}

#' Model types whose estimates are reported on the exponentiated scale
is_exp_model <- function(model_type, binary_mixed = FALSE) {
  model_type %in% c("glm", "cox", "poisson", "negbin", "riskratio") ||
    (model_type == "lmer" && isTRUE(binary_mixed))
}

#' Number of observations actually used by a fitted model. Note nobs() on a
#' coxph object returns the number of EVENTS, not subjects — handle survival
#' models explicitly so sample sizes are reported correctly.
n_obs_used <- function(mod) {
  if (inherits(mod, "coxph")) return(mod$n)
  tryCatch(nobs(mod), error = function(e) NA_integer_)
}

#' Number of events for survival models (NULL otherwise)
n_events_of <- function(mod) {
  if (inherits(mod, "coxph")) mod$nevent else NULL
}

#' Report title for an unadjusted Kaplan-Meier curve (one row per subject).
#' Count the observations in the plotted strata, not in the adjusted Cox fit.
km_report_title <- function(km_fit, strata_var) {
  paste0("Kaplan-Meier Survival Curve by ", strata_var, " (N = ", sum(km_fit$n), ")")
}

# Convert an optional comma-separated list to unique, sorted time points.
km_parse_times <- function(value, maximum = 12L) {
  if (is.null(value) || !nzchar(trimws(value))) return(numeric())
  if (grepl(",\\s*$", value)) stop("Enter a time after the last comma.")
  parts <- trimws(strsplit(value, ",", fixed = TRUE)[[1]])
  times <- suppressWarnings(as.numeric(parts))
  if (any(!is.finite(times) | times < 0))
    stop("Enter non-negative numeric times separated by commas.")
  if (length(times) > maximum) stop(paste("Enter no more than", maximum, "times."))
  sort(unique(times))
}

# summary.survfit provides the risk set just before t and survival at t.
# Do not extrapolate survival past the last observation in each stratum.
km_at_times <- function(fit, times, strata_var) {
  groups <- if (is.null(fit$strata)) "Overall" else names(fit$strata)
  ends <- if (is.null(fit$strata)) max(fit$time) else fit$time[cumsum(fit$strata)]
  z <- summary(fit, times = times, extend = TRUE)
  stratum <- if (is.null(z$strata)) rep(groups, length(z$time)) else as.character(z$strata)
  supported <- z$time <= ends[match(stratum, groups)]
  prefix <- paste0(strata_var, "=")
  label <- ifelse(startsWith(stratum, prefix), substring(stratum, nchar(prefix) + 1L), stratum)
  data.frame(group = label, time = z$time, n_risk = z$n.risk,
    survival = ifelse(supported, z$surv, NA_real_),
    lower = ifelse(supported, z$lower, NA_real_),
    upper = ifelse(supported, z$upper, NA_real_),
    stringsAsFactors = FALSE)
}

# Treat predictors with more than ten observed levels as unsuitable for this
# report graphic. If there is no suitable predictor, report overall survival.
km_strata_choices <- function(data, predictors) {
  candidates <- intersect(predictors, names(data))
  candidates[vapply(data[candidates], function(x) {
    n <- length(unique(x[!is.na(x)]))
    n > 1L && n <= 10L
  }, logical(1))]
}

km_risk_times <- function(end) {
  if (end == 0) return(0)
  x <- pretty(c(0, end), n = 4)
  sort(unique(c(0, x[x >= 0 & x <= end])))
}

km_add_risk_table <- function(plot, fit, strata_var) {
  times <- km_risk_times(max(fit$time))
  risk <- km_at_times(fit, times, strata_var)
  groups <- unique(risk$group)
  cells <- matrix("", nrow = length(groups) + 1L, ncol = length(times) + 1L)
  cells[1, ] <- c("Number at risk", format(times, trim = TRUE))
  cells[-1, 1] <- groups
  for (i in seq_along(times)) {
    at <- risk[risk$time == times[i], , drop = FALSE]
    cells[-1, i + 1L] <- at$n_risk[match(groups, at$group)]
  }
  g <- ggplot2::ggplotGrob(plot)
  last <- nrow(g)
  # Separate layout rows prevent clipping or overpainting in PNG and PDF.
  g <- gtable::gtable_add_rows(g, grid::unit(rep(13, nrow(cells)), "pt"))
  x <- c(0.04, seq(0.36, 0.94, length.out = length(times)))
  for (i in seq_len(nrow(cells))) {
    label <- if (nchar(cells[i, 1]) > 25L)
      paste0(substr(cells[i, 1], 1, 22), "...") else cells[i, 1]
    row <- grid::grobTree(
      grid::textGrob(label, x = grid::unit(x[1], "npc"), just = "left",
        gp = grid::gpar(fontsize = 8, fontface = if (i == 1L) "bold" else "plain")),
      grid::textGrob(cells[i, -1], x = grid::unit(x[-1], "npc"),
        gp = grid::gpar(fontsize = 8, fontface = if (i == 1L) "bold" else "plain")))
    g <- gtable::gtable_add_grob(g, row, t = last + i, l = 1L, r = ncol(g),
      name = paste0("km-risk-row-", i), clip = "off")
  }
  g
}

build_km_figure <- function(fit, variable) {
  fit0 <- survival::survfit0(fit)
  raw_groups <- if (is.null(fit0$strata)) rep("Overall", length(fit0$time)) else
    rep(names(fit0$strata), fit0$strata)
  prefix <- paste0(variable, "=")
  groups <- ifelse(startsWith(raw_groups, prefix),
                   substring(raw_groups, nchar(prefix) + 1L), raw_groups)
  d <- data.frame(time = fit0$time, survival = fit0$surv, group = groups,
    lower = fit0$lower, upper = fit0$upper)
  n_groups <- length(unique(groups))
  plot <- ggplot2::ggplot(d, ggplot2::aes(x = time, y = survival, color = group)) +
    ggplot2::geom_step(linewidth = 0.9)
  if (n_groups <= 2) {
    plot <- plot +
      ggplot2::geom_step(ggplot2::aes(y = lower), linetype = "dashed", na.rm = TRUE) +
      ggplot2::geom_step(ggplot2::aes(y = upper), linetype = "dashed", na.rm = TRUE)
  }
  plot <- plot +
    ggplot2::scale_color_manual(values = rep(okabe_ito, length.out = n_groups)) +
    ggplot2::labs(title = if (nzchar(variable)) km_report_title(fit, variable) else
        paste0("Kaplan-Meier Survival Curve (N = ", sum(fit$n), ")"),
      subtitle = if (n_groups <= 2) "Unadjusted; dashed lines: 95% confidence bands" else "Unadjusted",
      x = "Time", y = "Survival probability", color = variable) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
      legend.position = "bottom")
  title <- qs_plot_label(plot, "title")
  subtitle <- qs_plot_label(plot, "subtitle")
  result <- km_add_risk_table(plot + ggplot2::labs(title = NULL, subtitle = NULL), fit, variable)
  attr(result, "qs_title") <- title
  attr(result, "qs_subtitle") <- subtitle
  result
}

#' Colourblind-safe categorical palette (Okabe-Ito order) for stratified plots
okabe_ito <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7",
               "#E69F00", "#56B4E9", "#F0E442", "#999999")

# Readable estimates without rounding small nonzero values to zero.
qs_plot_number <- function(x) {
  ifelse(x != 0 & (abs(x) < 0.005 | abs(x) >= 10000),
         formatC(x, digits = 2, format = "e"), formatC(x, digits = 2, format = "f"))
}

# Forest plot: reserve a separate margin for the numerical summary so it
# never changes the range of the effect axis or overlays an interval.
build_forest_plot <- function(plot_df, title, x_label, ref_line = 1,
                              log_scale = TRUE) {
  ok <- is.finite(plot_df$est) & is.finite(plot_df$lo) & is.finite(plot_df$hi) &
    plot_df$lo <= plot_df$hi
  if (log_scale) ok <- ok & plot_df$est > 0 & plot_df$lo > 0 & plot_df$hi > 0
  n_bad <- sum(!ok)
  plot_df <- plot_df[ok, , drop = FALSE]
  if (!nrow(plot_df)) return(ggplot2::ggplot() + ggplot2::theme_void() +
    ggplot2::labs(title = title, subtitle = "No estimates with finite confidence limits to display."))
  plot_df$row <- rev(seq_len(nrow(plot_df)))
  terms <- vapply(as.character(plot_df$term), function(x) {
    # Allow wrapped natural-language levels and long compact column names.
    x <- gsub("([_:.])", "\\1 ", x)
    paste(strwrap(x, width = 24L), collapse = "\n")
  }, character(1))
  plot_df$label <- paste0("  ", qs_plot_number(plot_df$est), "  [",
                          qs_plot_number(plot_df$lo), ", ", qs_plot_number(plot_df$hi), "]")
  limits <- range(c(plot_df$lo, plot_df$hi, plot_df$est, ref_line))
  if (diff(limits) == 0) {
    if (log_scale) limits <- ref_line * c(0.8, 1.25) else limits <- ref_line + c(-1, 1) * 0.01
  }
  marks <- if (n_bad) paste(n_bad, "non-estimable interval(s) omitted.") else NULL
  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = est, y = row)) +
    ggplot2::geom_vline(xintercept = ref_line, linetype = "dashed", color = "grey42", linewidth = 0.35) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi),
                          orientation = "y", width = 0.24, color = "#124761", linewidth = 0.55) +
    ggplot2::geom_point(shape = 15, size = 2.4, color = "#124761") +
    ggplot2::geom_text(ggplot2::aes(label = label), x = Inf, hjust = 0,
                       size = 2.9, color = "grey10", family = "mono") +
    ggplot2::annotate("text", x = Inf, y = max(plot_df$row) + 0.47,
                      label = "  Estimate [95% CI]", hjust = 0,
                      size = 2.8, fontface = "bold", family = "mono", color = "grey20") +
    ggplot2::scale_y_continuous(breaks = plot_df$row, labels = terms,
                               expand = ggplot2::expansion(add = c(0.55, 0.65))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(title = title, x = x_label, y = NULL, caption = marks) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_line(color = "grey92", linewidth = 0.28),
                   panel.grid.minor = ggplot2::element_blank(),
                   axis.text = ggplot2::element_text(color = "grey15"),
                   axis.text.y = ggplot2::element_text(size = 9, lineheight = 0.93),
                   axis.line.x = ggplot2::element_line(color = "grey45", linewidth = 0.3),
                   plot.title = ggplot2::element_text(face = "bold", size = 12),
                   plot.title.position = "plot",
                   plot.margin = ggplot2::margin(12, max(102, 22 + 5.1 * max(nchar(plot_df$label))), 12, 10))
  p <- if (log_scale) {
    p + ggplot2::scale_x_log10(limits = limits, expand = ggplot2::expansion(mult = 0.075),
                              breaks = scales::breaks_log(n = 5))
  } else {
    p + ggplot2::scale_x_continuous(limits = limits, expand = ggplot2::expansion(mult = 0.075))
  }
  extra <- sum(nchar(gsub("[^\n]", "", terms)))
  attr(p, "qs_plot_height") <- min(6, max(3.2, 1.35 + 0.25 * nrow(plot_df) + 0.12 * extra))
  p
}

#' AUC with Hanley-McNeil 95% CI, computed from predicted probabilities and a
#' 0/1 outcome via the Mann-Whitney statistic (no pROC dependency).
calc_auc <- function(pred, obs) {
  ok <- !is.na(pred) & !is.na(obs)
  pred <- pred[ok]; obs <- obs[ok]
  n1 <- sum(obs == 1); n0 <- sum(obs == 0)
  if (n1 == 0 || n0 == 0) return(NULL)
  r <- rank(pred)
  auc <- (sum(r[obs == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  q1 <- auc / (2 - auc)
  q2 <- 2 * auc^2 / (1 + auc)
  se <- sqrt((auc * (1 - auc) + (n1 - 1) * (q1 - auc^2) +
              (n0 - 1) * (q2 - auc^2)) / (n1 * n0))
  list(auc = auc, lo = max(0, auc - 1.96 * se), hi = min(1, auc + 1.96 * se),
       n_events = n1, n_nonevents = n0)
}

#' ROC curve coordinates (FPR, TPR) sweeping the probability threshold
roc_points <- function(pred, obs) {
  ok <- !is.na(pred) & !is.na(obs)
  pred <- pred[ok]; obs <- obs[ok]
  o <- order(pred, decreasing = TRUE)
  data.frame(
    fpr = c(0, cumsum(obs[o] == 0) / sum(obs == 0)),
    tpr = c(0, cumsum(obs[o] == 1) / sum(obs == 1))
  )
}

#' Human-readable description of the estimates a fitted model reports
#' (used in table titles and report headings)
estimate_description <- function(model_type, binary_mixed = FALSE) {
  switch(model_type,
    "lm" = "Linear regression coefficients",
    "glm" = "Odds ratios from logistic regression",
    "riskratio" = "Risk ratios from modified-Poisson regression",
    "poisson" = "Incidence rate ratios from Poisson regression",
    "negbin" = "Incidence rate ratios from negative binomial regression",
    "cox" = "Hazard ratios from Cox proportional hazards regression",
    "lmer" = if (isTRUE(binary_mixed)) "Odds ratios from mixed-effects logistic regression"
             else "Mixed-effects linear regression coefficients",
    model_type)
}

# Render from the saved fit, independent of Shiny tab visibility or render order.
qs_regression_title <- function(res) {
  n <- res$population$n_used
  if (is.null(n)) n <- n_obs_used(res$fit)
  paste0("Table 2. ", estimate_description(res$type, isTRUE(res$is_binary_mixed)),
         " (N = ", n, ")")
}

qs_regression_table_html <- function(res, id = NULL, include_title = TRUE) {
  if (is.null(res)) return("")
  # Format table — unname all numeric columns to avoid c(name=value) display
  display_df <- res$tidy
  display_df$term <- as.character(display_df$term)
  display_df$estimate <- unname(round(as.numeric(display_df$estimate), 2))
  display_df$std.error <- unname(round(as.numeric(display_df$std.error), 2))
  display_df$statistic <- unname(round(as.numeric(display_df$statistic), 2))
  display_df$p.value <- ifelse(as.numeric(display_df$p.value) < 0.001, "<0.001",
                               as.character(round(as.numeric(display_df$p.value), 3)))
  if ("OR_HR" %in% names(display_df))
    display_df$OR_HR <- unname(round(as.numeric(display_df$OR_HR), 2))
  if ("ci_lower" %in% names(display_df))
    display_df$ci_lower <- unname(round(as.numeric(display_df$ci_lower), 2))
  if ("ci_upper" %in% names(display_df))
    display_df$ci_upper <- unname(round(as.numeric(display_df$ci_upper), 2))
  if ("conf.low" %in% names(display_df))
    display_df$conf.low <- unname(round(as.numeric(display_df$conf.low), 2))
  if ("conf.high" %in% names(display_df))
    display_df$conf.high <- unname(round(as.numeric(display_df$conf.high), 2))

  # For exponentiated models (glm/cox/binary lmer), use ci_lower/ci_upper (OR/HR scale)
  # and DROP the raw log-odds conf.low/conf.high to avoid duplicate CI columns
  is_exp <- is_exp_model(res$type) ||
            (res$type == "lmer" && isTRUE(res$is_binary_mixed))
  if (is_exp && "ci_lower" %in% names(display_df)) {
    display_df$conf.low <- NULL
    display_df$conf.high <- NULL
  }

  # Rename columns for publication
  if ("ci_lower" %in% names(display_df)) {
    names(display_df)[names(display_df) == "ci_lower"] <- "CI Lower"
    names(display_df)[names(display_df) == "ci_upper"] <- "CI Upper"
  } else if ("conf.low" %in% names(display_df)) {
    names(display_df)[names(display_df) == "conf.low"] <- "CI Lower"
    names(display_df)[names(display_df) == "conf.high"] <- "CI Upper"
  }
  if ("OR_HR" %in% names(display_df)) {
    or_label <- exp_label(res$type)
    names(display_df)[names(display_df) == "OR_HR"] <- or_label
  }
  names(display_df)[names(display_df) == "term"] <- "Term"
  names(display_df)[names(display_df) == "estimate"] <- "Estimate"
  names(display_df)[names(display_df) == "std.error"] <- "Std. Error"
  names(display_df)[names(display_df) == "statistic"] <- "Statistic"
  names(display_df)[names(display_df) == "p.value"] <- "P-value"

  # Reorder columns: Term, Estimate immediately before CI, P-value after CI
  if (is_exp) {
    or_label <- exp_label(res$type)
    desired_order <- c("Term", "Estimate", or_label,
                       "CI Lower", "CI Upper", "P-value", "Std. Error", "Statistic")
  } else {
    desired_order <- c("Term", "Estimate",
                       "CI Lower", "CI Upper", "P-value", "Std. Error", "Statistic")
  }
  # Keep only columns that exist, in the desired order
  desired_order <- desired_order[desired_order %in% names(display_df)]
  # Add any remaining columns not in the desired order
  remaining <- setdiff(names(display_df), desired_order)
  display_df <- display_df[, c(desired_order, remaining), drop = FALSE]
  title <- if (include_title) qs_regression_title(res)
  df_to_html_table(display_df, title = title, id = id, footnote = res$variable_labels)
}

#' Translate common R model-fitting errors into plain language for
#' non-R-using researchers. Unrecognised messages pass through unchanged.
friendly_model_error <- function(msg) {
  patterns <- list(
    c("0 \\(non-NA\\) cases|no observations informative",
      "The model has no complete rows to fit. Check that the outcome and predictors are not empty or entirely missing."),
    c("contrasts can be applied only to factors",
      "One of the categorical predictors has only a single level once rows with missing values are removed, so it cannot be used. Remove it from the predictors."),
    c("variable lengths differ",
      "The selected variables have different lengths - this usually means the dataset changed after the selections were made. Re-select the variables and refit."),
    c("exactly singular|singular fit|rank[- ]deficient",
      "Some predictors are perfectly correlated with each other (or with the outcome), so the model cannot be estimated. Remove one of the overlapping predictors."),
    c("invalid survival|Invalid status|Surv\\(",
      "The survival outcome could not be built. Check that the time variable is numeric and the event variable has two levels (e.g. 0/1 or No/Yes)."),
    c("NA/NaN/Inf in",
      "The data contain values the model cannot use (e.g. infinite or non-numeric values). Review the selected variables in Step 2.")
  )
  for (p in patterns) {
    if (grepl(p[1], msg, ignore.case = TRUE)) {
      return(paste0(p[2], " [Technical detail: ", msg, "]"))
    }
  }
  msg
}

#' Pure-R base64 encoder for raw vectors (replaces the base64enc dependency,
#' which is not vendored in the WebR package bundle and would otherwise be
#' fetched from a CDN at runtime).
b64encode_raw <- function(raw_vec) {
  b64chars <- c(LETTERS, letters, as.character(0:9), "+", "/")
  n <- length(raw_vec)
  if (n == 0) return("")
  pad <- (3L - n %% 3L) %% 3L
  x <- as.integer(c(raw_vec, as.raw(rep(0L, pad))))
  m <- matrix(x, nrow = 3L)
  i1 <- m[1, ] %/% 4L
  i2 <- (m[1, ] %% 4L) * 16L + m[2, ] %/% 16L
  i3 <- (m[2, ] %% 16L) * 4L + m[3, ] %/% 64L
  i4 <- m[3, ] %% 64L
  out <- b64chars[rbind(i1, i2, i3, i4) + 1L]
  if (pad > 0) out[(length(out) - pad + 1L):length(out)] <- "="
  paste(out, collapse = "")
}

#' Safe file reader — detects format from extension
#' Installs haven/readxl on-demand if not yet available (background install
#' may still be running when user uploads a non-CSV file).
# Write tidy downloads without interpreting spreadsheet formulas in labels.
publication_csv <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.character(x) || is.factor(x)) {
      x <- as.character(x)
      index <- !is.na(x) & grepl("^[[:space:]]*[=+@-]|^[\\t\\r\\n]", x, perl = TRUE)
      x[index] <- paste0("'", x[index])
    }
    x
  })
  names(df) <- sub("^([[:space:]]*[=+@-])", "'\\1", names(df), perl = TRUE)
  con <- textConnection("out", "w", local = TRUE)
  utils::write.csv(df, con, row.names = FALSE, na = "")
  close(con)
  paste0(paste(out, collapse = "\r\n"), "\r\n")
}

# Keep a single figure title, below every part of the drawing (including
# numbers at risk). Reports add their own native, numbered caption instead.
qs_plot_label <- function(plot, label) {
  value <- if (inherits(plot, "ggplot")) plot$labels[[label]] else attr(plot, paste0("qs_", label))
  if (is.null(value)) "" else paste(as.character(value), collapse = " ")
}

qs_plot_caption <- function(plot, include_title = TRUE) {
  title <- qs_plot_label(plot, "title")
  subtitle <- qs_plot_label(plot, "subtitle")
  body <- if (inherits(plot, "ggplot")) {
    ggplot2::ggplotGrob(plot + ggplot2::labs(title = NULL, subtitle = NULL))
  } else plot
  if (!include_title || !inherits(body, "gtable")) return(body)
  captions <- list()
  if (nzchar(title)) captions <- c(captions,
    list(list(text = paste(strwrap(title, width = 60), collapse = "\n"),
              size = 10, face = "bold")))
  if (nzchar(subtitle)) captions <- c(captions,
    list(list(text = paste(strwrap(subtitle, width = 82), collapse = "\n"),
              size = 8.5, face = "plain")))
  for (i in seq_along(captions)) {
    c <- captions[[i]]
    label <- grid::textGrob(c$text, x = grid::unit(10, "pt"), just = "left",
      gp = grid::gpar(fontsize = c$size, fontface = c$face, col = "#20242b"))
    body <- gtable::gtable_add_rows(body, grid::grobHeight(label) + grid::unit(7, "pt"))
    body <- gtable::gtable_add_grob(body, label, t = nrow(body), l = 1L,
      r = ncol(body), name = paste0("qs-bottom-caption-", i), clip = "on")
  }
  body
}

publication_plot_height <- function(plot) {
  if (inherits(plot, "gtable")) return(5.625)
  h <- attr(plot, "qs_plot_height")
  if (is.numeric(h) && length(h) == 1L && is.finite(h)) return(h)
  3.75
}

# Raster exports are drawn on a physical 6-inch device at 600 dpi, never
# enlarged from the preview bitmap. Receivers place at the same print size.
publication_png <- function(plot, include_title = TRUE) {
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path), add = TRUE)
  grDevices::png(path, width = 6, height = publication_plot_height(plot),
                 units = "in", res = 600, bg = "white")
  dev <- grDevices::dev.cur()
  on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev), add = TRUE)
  grid::grid.newpage()
  grid::grid.draw(qs_plot_caption(plot, include_title))
  grDevices::dev.off(dev)
  readBin(path, "raw", n = file.info(path)$size)
}

publication_vector_pdf <- function(plot) {
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path), add = TRUE)
  grDevices::pdf(path, width = 6, height = publication_plot_height(plot), useDingbats = FALSE)
  dev <- grDevices::dev.cur()
  on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev), add = TRUE)
  grid::grid.newpage()
  grid::grid.draw(qs_plot_caption(plot))
  grDevices::dev.off(dev)
  readBin(path, "raw", n = file.info(path)$size)
}

safe_read_data <- function(file_path, file_name) {
  ext <- tolower(tools::file_ext(file_name))
  tryCatch({
    df <- switch(ext,
      "csv" = read.csv(file_path, stringsAsFactors = FALSE),
      "tsv" = read.delim(file_path, stringsAsFactors = FALSE),
      "xlsx" = {
        install_if_needed("readxl")
        as.data.frame(readxl::read_xlsx(file_path))
      },
      "xls" = {
        install_if_needed("readxl")
        as.data.frame(readxl::read_xls(file_path))
      },
      "dta" = {
        install_if_needed("haven")
        as.data.frame(haven::read_dta(file_path))
      },
      "sav" = {
        install_if_needed("haven")
        as.data.frame(haven::read_sav(file_path))
      },
      "sas7bdat" = {
        install_if_needed("haven")
        as.data.frame(haven::read_sas(file_path))
      },
      "rds" = as.data.frame(readRDS(file_path)),
      "rda" = , "rdata" = {
        env <- new.env(parent = emptyenv())
        load(file_path, envir = env)
        objs <- ls(env)
        if (length(objs) == 0) stop("No objects found in .rda/.RData file")
        as.data.frame(get(objs[1], envir = env))
      },
      stop(paste("Unsupported file format:", ext))
    )
    list(data = df, error = NULL)
  }, error = function(e) {
    list(data = NULL, error = conditionMessage(e))
  })
}

#' Synthetic two-arm clinical trial dataset (n = 300), deterministic.
#' Includes outcomes for every model type: continuous (follow-up SBP),
#' binary (BP controlled), count (admissions), survival (time + event),
#' plus a site variable for clustered analyses and realistic missingness.
make_trial_example <- function(n = 300) {
  old_seed <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  } else NULL
  on.exit(if (!is.null(old_seed)) assign(".Random.seed", old_seed, envir = globalenv()))
  set.seed(2026)

  arm <- rep(c("Control", "Treatment"), each = n / 2)
  age <- round(rnorm(n, 62, 11))
  sex <- sample(c("Female", "Male"), n, replace = TRUE)
  bmi <- round(rnorm(n, 28, 4.5), 1)
  site <- sample(paste0("Site ", LETTERS[1:6]), n, replace = TRUE)
  sbp_baseline <- round(rnorm(n, 152, 12))
  treat_effect <- ifelse(arm == "Treatment", -8, 0)
  sbp_followup <- round(sbp_baseline * 0.6 + 55 + treat_effect + rnorm(n, 0, 9))
  admissions <- rpois(n, lambda = exp(-0.7 + 0.015 * (age - 62) +
                                      ifelse(arm == "Treatment", -0.3, 0)))
  event_rate <- exp(-4.2 + 0.03 * (age - 62) + ifelse(arm == "Treatment", -0.4, 0))
  time_event <- rexp(n, event_rate)
  time_censor <- runif(n, 6, 36)
  cv_event <- as.numeric(time_event <= time_censor)
  followup_months <- round(pmin(time_event, time_censor), 1)

  # Realistic missingness, then derive the binary outcome so NAs propagate
  bmi[sample(n, 12)] <- NA
  sbp_followup[sample(n, 8)] <- NA
  bp_controlled <- ifelse(sbp_followup < 140, "Yes", "No")

  data.frame(
    patient_id = sprintf("PT%03d", 1:n),
    arm = arm, age = age, sex = sex, bmi = bmi, site = site,
    sbp_baseline = sbp_baseline, sbp_followup = sbp_followup,
    bp_controlled = bp_controlled, admissions = admissions,
    followup_months = followup_months, cv_event = cv_event,
    stringsAsFactors = FALSE
  )
}

#' Generate summary statistics for a variable
var_summary <- function(x, name = "", type = NULL) {
  n <- length(x)
  n_miss <- sum(is.na(x))
  pct_miss <- round(100 * n_miss / n, 1)

  if (is.numeric(x) && (identical(type, "numeric") ||
                        (is.null(type) && length(unique(na.omit(x))) > 10))) {
    vals <- na.omit(x)
    if (!length(vals)) return(list(variable = name, type = "numeric", n = n,
      n_missing = n_miss, pct_missing = pct_miss, mean = NA_real_, sd = NA_real_,
      median = NA_real_, min = NA_real_, max = NA_real_, n_unique = 0L))
    list(
      variable = name, type = "numeric",
      n = n, n_missing = n_miss, pct_missing = pct_miss,
      mean = round(mean(vals), 2), sd = round(sd(vals), 2),
      median = round(median(vals), 2),
      min = round(min(vals), 2), max = round(max(vals), 2),
      n_unique = length(unique(vals))
    )
  } else {
    vals <- na.omit(x)
    freq <- sort(table(vals), decreasing = TRUE)
    list(
      variable = name, type = "categorical",
      n = n, n_missing = n_miss, pct_missing = pct_miss,
      n_levels = length(freq),
      top_level = if (length(freq) > 0) names(freq)[1] else NA,
      top_freq = if (length(freq) > 0) unname(freq[1]) else NA
    )
  }
}


# =============================================================================
# MODULE: Step 1 — Upload Data
# =============================================================================

upload_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4,
        div(class = "well",
          h4("Upload Your Data"),
          fileInput(ns("file"), "Choose file",
                    accept = c(".csv", ".tsv", ".xlsx", ".xls",
                               ".dta", ".sav", ".sas7bdat", ".rds",
                               ".rda", ".RData")),
          p(class = "text-muted small",
            "Supported: CSV, TSV, Excel (.xlsx/.xls), Stata (.dta),",
            "SPSS (.sav), SAS (.sas7bdat), R (.rds/.rda/.RData)"),
          hr(),
          h5("Or use example data"),
          actionButton(ns("use_trial"), "Load clinical trial example",
                       class = "btn-primary btn-sm"),
          p(class = "text-muted small", style = "margin: 4px 0 8px;",
            "Synthetic 300-patient two-arm trial: blood pressure, admissions,",
            "and survival outcomes. Works with every model type."),
          actionButton(ns("use_example"), "Load mtcars example",
                       class = "btn-outline-secondary btn-sm")
        )
      ),
      column(8,
        conditionalPanel(
          condition = paste0("output['", ns("has_data"), "']"),
          div(class = "card",
            div(class = "card-header", h5("Data Preview")),
            div(class = "card-body",
              uiOutput(ns("data_info")),
              div(style = "overflow-x: auto;",
                tableOutput(ns("preview_table"))
              )
            )
          )
        )
      )
    )
  )
}

upload_server <- function(id, shared) {
  moduleServer(id, function(input, output, session) {

    observeEvent(input$file, {
      req(input$file)
      result <- safe_read_data(input$file$datapath, input$file$name)
      if (!is.null(result$error)) {
        showNotification(paste("Error:", result$error), type = "error")
        return()
      }
      shared$data <- result$data
      shared$data_epoch <- isolate(shared$data_epoch) + 1L
      shared$restore_spec <- NULL
      shared$model_result <- NULL
      shared$table1 <- NULL
      shared$table1_html <- NULL
      shared$plots <- NULL
      shared$plot_base64_list <- NULL
      shared$data_name <- input$file$name
      shared$file_ext <- tolower(tools::file_ext(input$file$name))
      shared$var_types <- classify_variables(result$data)
      showNotification(
        paste("Loaded", nrow(result$data), "rows x", ncol(result$data), "columns"),
        type = "message"
      )
    })

    observeEvent(input$use_example, {
      d <- mtcars
      d$car_name <- rownames(mtcars)
      shared$data <- d
      shared$data_epoch <- isolate(shared$data_epoch) + 1L
      shared$restore_spec <- NULL
      shared$model_result <- NULL
      shared$table1 <- NULL
      shared$table1_html <- NULL
      shared$plots <- NULL
      shared$plot_base64_list <- NULL
      shared$data_name <- "mtcars (example)"
      shared$var_types <- classify_variables(d)
      showNotification("Loaded mtcars example data (32 rows x 12 columns)", type = "message")
    })

    observeEvent(input$use_trial, {
      d <- make_trial_example()
      shared$data <- d
      shared$data_epoch <- isolate(shared$data_epoch) + 1L
      shared$restore_spec <- NULL
      shared$model_result <- NULL
      shared$table1 <- NULL
      shared$table1_html <- NULL
      shared$plots <- NULL
      shared$plot_base64_list <- NULL
      shared$data_name <- "clinical_trial_example (synthetic)"
      shared$var_types <- classify_variables(d)
      showNotification(
        paste("Loaded synthetic clinical trial:", nrow(d), "patients, 2 arms.",
              "Try: Table 1 stratified by arm; logistic on bp_controlled;",
              "Poisson on admissions; Cox on cv_event with followup_months."),
        type = "message", duration = 12)
    })

    output$has_data <- reactive(!is.null(shared$data))
    outputOptions(output, "has_data", suspendWhenHidden = FALSE)

    output$data_info <- renderUI({
      req(shared$data)
      df <- shared$data
      vt <- shared$var_types
      n_num <- sum(vt$type == "numeric")
      n_cat <- sum(vt$type == "categorical")
      n_miss <- sum(is.na(df))
      tagList(
        p(strong("File:"), shared$data_name),
        p(strong("Dimensions:"), nrow(df), "rows x", ncol(df), "columns"),
        p(strong("Detected types:"), n_num, "numeric,", n_cat, "categorical"),
        if (n_miss > 0) p(strong("Missing values:"), n_miss,
                          paste0("(", round(100 * n_miss / (nrow(df) * ncol(df)), 1), "%)"))
        else p(strong("Missing values:"), "None")
      )
    })

    output$preview_table <- renderTable({
      req(shared$data)
      head(shared$data, 10)
    }, striped = TRUE, hover = TRUE, spacing = "s")
  })
}


# =============================================================================
# MODULE: Step 2 — Explore Data
# =============================================================================

explore_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4,
        div(class = "well",
          h4("Data Explorer"),
          selectInput(ns("plot_var"), "Variable to visualize:", choices = NULL),
          hr(),
          h5("Variable Labels"),
          p(class = "text-muted small",
            "Labels appear in Table 1 and regression report notes."),
          uiOutput(ns("label_editor"))
        )
      ),
      column(8,
        tabsetPanel(
          tabPanel("Summary",
            div(style = "overflow-x: auto; margin-top: 10px;",
              tableOutput(ns("summary_table"))
            )
          ),
          tabPanel("Distribution",
            plotOutput(ns("dist_plot"), height = "400px")
          ),
          tabPanel("Missing Data",
            plotOutput(ns("missing_plot"), height = "350px"),
            tableOutput(ns("missing_table"))
          )
        )
      )
    )
  )
}

explore_server <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observe({
      req(shared$data)
      updateSelectInput(session, "plot_var", choices = names(shared$data))
    })

    output$summary_table <- renderTable({
      req(shared$data)
      df <- shared$data
      vt <- shared$var_types
      summaries <- lapply(names(df), function(col) {
        detected <- if (!is.null(vt) && col %in% vt$variable) {
          vt$type[vt$variable == col]
        } else "unknown"
        s <- var_summary(df[[col]], col, detected)
        if (s$type == "numeric") {
          data.frame(
            Variable = s$variable, `Detected Type` = detected,
            N = s$n, Missing = paste0(s$n_missing, " (", s$pct_missing, "%)"),
            `Mean (SD)` = paste0(s$mean, " (", s$sd, ")"),
            `Median [Min, Max]` = paste0(s$median, " [", s$min, ", ", s$max, "]"),
            Levels = "-",
            check.names = FALSE, stringsAsFactors = FALSE
          )
        } else {
          data.frame(
            Variable = s$variable, `Detected Type` = detected,
            N = s$n, Missing = paste0(s$n_missing, " (", s$pct_missing, "%)"),
            `Mean (SD)` = "-",
            `Median [Min, Max]` = "-",
            Levels = paste0(s$n_levels, " (top: ", s$top_level, ")"),
            check.names = FALSE, stringsAsFactors = FALSE
          )
        }
      })
      do.call(rbind, summaries)
    }, striped = TRUE, hover = TRUE, spacing = "s")

    output$dist_plot <- renderPlot({
      req(shared$data, input$plot_var)
      df <- shared$data
      v <- input$plot_var
      if (!(v %in% names(df))) return(NULL)
      x <- df[[v]]

      label <- qs_variable_label(x)
      lbl <- if (nzchar(label)) paste0(label, " (", v, ")") else v

      vt <- shared$var_types
      is_cat <- (!is.null(vt) && v %in% vt$variable && vt$type[vt$variable == v] == "categorical") ||
                is.character(x) || is.factor(x)

      # Use base R graphics — always available, no package dependencies
      par(mar = c(5, 4, 3, 2), family = "sans")
      if (!is_cat && is.numeric(x)) {
        x_clean <- x[!is.na(x)]
        hist(x_clean, breaks = 30, col = "#4e79a7", border = "white",
             main = paste("Distribution of", lbl), xlab = lbl, ylab = "Count",
             cex.main = 1.3, cex.lab = 1.1)
      } else {
        freq <- sort(table(x), decreasing = TRUE)
        if (length(freq) > 20) freq <- freq[1:20]
        par(mar = c(5, max(8, max(nchar(names(freq))) * 0.6), 3, 2))
        barplot(rev(freq), horiz = TRUE, las = 1, col = "#4e79a7", border = NA,
                main = paste("Distribution of", lbl), xlab = "Count",
                cex.main = 1.3, cex.lab = 1.1, cex.names = 0.9)
      }
    })

    output$missing_plot <- renderPlot({
      req(shared$data)
      df <- shared$data
      miss_df <- data.frame(
        Variable = names(df),
        Pct_Missing = sapply(df, function(x) round(100 * sum(is.na(x)) / length(x), 1)),
        stringsAsFactors = FALSE
      )
      miss_df <- miss_df[order(miss_df$Pct_Missing), ]

      # Base R horizontal bar chart — no ggplot2 dependency
      colors <- ifelse(miss_df$Pct_Missing > 0, "#e15759", "#76b7b2")
      par(mar = c(5, max(8, max(nchar(miss_df$Variable)) * 0.6), 3, 2), family = "sans")
      barplot(miss_df$Pct_Missing, names.arg = miss_df$Variable,
              horiz = TRUE, las = 1, col = colors, border = NA,
              main = "Missing Data by Variable", xlab = "% Missing",
              cex.main = 1.3, cex.lab = 1.1, cex.names = 0.8)
      abline(v = c(5, 20), lty = 2, col = "grey50")
    })

    output$missing_table <- renderTable({
      req(shared$data)
      df <- shared$data
      miss_df <- data.frame(
        Variable = names(df),
        N = sapply(df, length),
        N_Missing = sapply(df, function(x) sum(is.na(x))),
        Pct_Missing = sapply(df, function(x) round(100 * sum(is.na(x)) / length(x), 1)),
        stringsAsFactors = FALSE
      )
      miss_df[order(-miss_df$Pct_Missing), ]
    }, striped = TRUE, spacing = "s")

    # Search all variable names, but render only one editor at a time. This
    # avoids creating thousands of inputs for wide questionnaire datasets.
    editor_names <- reactiveVal(character())
    observe({
      req(shared$data)
      editor_names(names(shared$data))
    })
    output$label_editor <- renderUI({
      vars <- editor_names()
      req(length(vars))
      tagList(
        p(class = "text-muted small", "Search all", length(vars), "variables by name. Apply each change before selecting another variable."),
        selectizeInput(ns("edit_var"), "Find variable", choices = vars,
          selected = if (isTRUE(isolate(input$edit_var) %in% vars)) isolate(input$edit_var) else vars[1],
          options = list(placeholder = "Type a variable name...", maxOptions = 100)),
        uiOutput(ns("variable_editor_fields")),
        actionButton(ns("apply_labels"), "Apply Labels & Types", class = "btn-primary btn-sm")
      )
    })

    editor_id <- function(prefix, v) {
      paste(prefix, shared$data_epoch, match(v, names(shared$data)), sep = "_")
    }
    output$variable_editor_fields <- renderUI({
      req(shared$data, input$edit_var, shared$var_types)
      v <- input$edit_var
      req(v %in% names(shared$data))
      detected <- shared$var_types$type[match(v, shared$var_types$variable)]
      tagList(
        textInput(ns(editor_id("label", v)), "Variable label", value = qs_variable_label(shared$data[[v]]),
                  placeholder = "Enter label..."),
        if (detected %in% c("numeric", "categorical"))
          selectInput(ns(editor_id("type", v)), "Analysis type", choices = c("Continuous" = "numeric", "Categorical" = "categorical"), selected = detected, selectize = FALSE)
        else p(class = "text-muted small", paste("Type:", detected, "(not editable)")),
        p(class = "text-muted small", "Continuous: numeric summaries and regression slopes. Categorical: counts, percentages and factor coding.")
      )
    })

    observeEvent(input$apply_labels, {
      req(shared$data, shared$var_types, input$edit_var)
      v <- input$edit_var
      req(v %in% names(shared$data))
      label <- input[[editor_id("label", v)]]
      req(!is.null(label))
      old_type <- shared$var_types$type[match(v, shared$var_types$variable)]
      new_type <- if (old_type %in% c("numeric", "categorical")) input[[editor_id("type", v)]] else old_type
      req(!is.null(new_type))
      tryCatch({
        edit <- qs_edit_variable(shared$data, shared$var_types, v, label, new_type)
        if (!edit$changed) {
          showNotification("No changes to apply.", type = "message")
          return()
        }
        # Previous tables, models, plots and settings describe the old data.
        # Invalidate them together so exports cannot silently reuse stale fits.
        shared$data <- edit$data
        shared$var_types <- edit$var_types
        shared$restore_spec <- NULL
        shared$model_result <- NULL
        shared$table1 <- NULL
        shared$table1_html <- NULL
        shared$table1_footnote <- NULL
        shared$plots <- NULL
        shared$plot_base64_list <- NULL
        shared$diagnostics_plot <- NULL
        shared$model_auc <- NULL
        shared$last_export <- NULL
        shared$data_epoch <- isolate(shared$data_epoch) + 1L
        showNotification(paste("Updated", v, "– regenerate any tables or fitted models."), type = "message", duration = 10)
      }, error = function(e) showNotification(conditionMessage(e), type = "error", duration = 10))
    })
  })
}


# =============================================================================
# MODULE: Step 3 — Table 1 (Descriptive Statistics)
# =============================================================================

# Omit likely identifiers from the defaults, without blocking a deliberate
# use (e.g. reporting by a study centre whose variable is called centre_id).
table1_identifier_columns <- function(df) {
  nms <- names(df)
  normal <- tolower(gsub("[^[:alnum:]]+", "_",
                         gsub("([a-z0-9])([A-Z])", "\\1_\\2", nms)))
  direct <- grepl("(^|_)(id|identifier|uuid|guid|mrn|nhs|email|postcode|zipcode|ssn)($|_)", normal) |
    grepl("^(subject|participant|patient|person|respondent|record|student|pupil|user|study|row)(id|identifier|number|no|code)$", normal) |
    grepl("^(subject|participant|patient|person|respondent|record|student|pupil|user|study|row)_(number|no|code)$", normal) |
    grepl("^(name|full_?name|first_?name|last_?name|forename|surname|phone(_number)?|date_of_birth|dob)$", normal)
  coded <- vapply(df, function(x) {
    if (!(is.character(x) || is.factor(x))) return(FALSE)
    x <- trimws(as.character(x[!is.na(x)]))
    x <- x[nzchar(x)]
    length(x) >= 10L && length(unique(x)) / length(x) >= 0.95 &&
      mean(grepl("^[[:alnum:]_.@:+-]+$", x) & grepl("[0-9@]", x)) >= 0.95
  }, logical(1))
  nms[direct | coded]
}

table1_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4,
        div(class = "well",
          h4("Table 1 Settings"),
          selectInput(ns("preset"), "Table style:",
                      choices = c("Standard" = "standard", "Randomised trial baseline" = "trial")),
          checkboxGroupInput(ns("vars"), "Variables to include:",
                             choices = NULL),
          p(class = "text-muted small",
            "Likely identifiers are marked and not selected by default. Review your variable choices before sharing an export."),
          checkboxInput(ns("allow_identifiers"),
                        "Allow selected identifier-like fields in this table (may reveal individual values)",
                        value = FALSE),
          hr(),
          selectInput(ns("by_var"), "Stratify by (optional):",
                      choices = c("(none)" = ""), selected = ""),
          checkboxInput(ns("add_overall"), "Add overall column", value = FALSE),
          conditionalPanel(
            condition = paste0("input['", ns("preset"), "'] !== 'trial'"),
            checkboxInput(ns("add_p"), "Add p-values", value = FALSE),
            checkboxInput(ns("test_normality"), "Choose summaries using a Shapiro-Wilk test",
                          value = FALSE)
          ),
          uiOutput(ns("summary_note")),
          selectizeInput(ns("median_vars"), "Continuous variables to summarise as median (Q1, Q3):",
                         choices = NULL, multiple = TRUE),
          hr(),
          actionButton(ns("generate"), "Generate Table 1",
                       class = "btn-primary"),
          br(), br(),
          actionButton(ns("export_html"), "Copy table to clipboard",
                       class = "btn-outline-secondary btn-sm")
        )
      ),
      column(8,
        div(style = "margin-top: 10px;",
          uiOutput(ns("table1_output"))
        )
      )
    )
  )
}

table1_server <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observe({
      req(shared$data)
      vars <- names(shared$data)
      identifiers <- table1_identifier_columns(shared$data)
      choices <- setNames(vars, ifelse(vars %in% identifiers, paste0(vars, " (possible identifier)"), vars))
      updateCheckboxGroupInput(session, "vars", choices = choices,
                               selected = setdiff(vars, identifiers))
      updateSelectInput(session, "by_var", choices = c("(none)" = "", choices))
      updateCheckboxInput(session, "allow_identifiers", value = FALSE)
    })

    output$summary_note <- renderUI({
      p(class = "text-muted small", if (identical(input$preset, "trial")) {
        "Select the randomised arm as the stratifying variable. Other continuous variables use mean (SD); no baseline p-values are calculated."
      } else {
        "Other continuous variables use mean (SD), unless the optional normality test selects median (Q1, Q3)."
      })
    })

    observe({
      req(shared$data)
      df <- if (is.null(shared$var_types)) shared$data else prepare_model_data(shared$data, shared$var_types)
      choices <- intersect(input$vars, names(df)[vapply(df, is.numeric, logical(1))])
      choices <- setdiff(choices, input$by_var)
      updateSelectizeInput(session, "median_vars", choices = choices,
                           selected = intersect(isolate(input$median_vars), choices))
    })

    table1_obj <- reactiveVal(NULL)
    table1_n <- reactiveVal(NULL)
    observeEvent(shared$data_epoch, { table1_obj(NULL); table1_n(NULL) }, ignoreInit = TRUE)

    observeEvent(input$generate, {
      req(shared$data)

      selected_vars <- input$vars
      if (length(selected_vars) == 0) {
        showNotification("Select at least one variable", type = "warning")
        return()
      }

      by_var <- if (isTruthy(input$by_var)) input$by_var else NULL
      identifiers <- intersect(table1_identifier_columns(shared$data), union(selected_vars, by_var))
      if (length(identifiers) && !isTRUE(input$allow_identifiers)) {
        showNotification(paste0("Possible identifier fields: ", paste(identifiers, collapse = ", "),
                                ". Deselect them or explicitly allow identifier-like fields before generating."),
                         type = "warning", duration = 12)
        return()
      }
      trial <- identical(input$preset, "trial")
      add_p <- !trial && isTRUE(input$add_p) && !is.null(by_var)
      if (trial && is.null(by_var)) {
        showNotification("Choose the randomised arm as the stratifying variable.", type = "warning")
        return()
      }
      if (!length(setdiff(selected_vars, by_var))) {
        showNotification("Choose at least one variable other than the stratifying variable.", type = "warning")
        return()
      }

      # Build subset and apply variable type detection
      cols <- selected_vars
      if (!is.null(by_var) && !(by_var %in% cols)) cols <- c(cols, by_var)
      df_sub <- shared$data[, cols, drop = FALSE]

      # Convert detected categoricals to factor
      if (!is.null(shared$var_types)) {
        df_sub <- prepare_model_data(df_sub, shared$var_types)
      }

      excluded_arms <- 0L
      # Ensure stratification variable is factor
      if (!is.null(by_var)) {
        df_sub[[by_var]] <- factor(df_sub[[by_var]])
        if (trial) {
          have_arm <- !is.na(df_sub[[by_var]])
          excluded_arms <- sum(!have_arm)
          df_sub <- df_sub[have_arm, , drop = FALSE]
          df_sub[[by_var]] <- droplevels(df_sub[[by_var]])
          if (nlevels(df_sub[[by_var]]) < 2L) {
            showNotification("The trial preset requires at least two observed arms.", type = "warning")
            return()
          }
        }
      }

      tryCatch({
        vt <- shared$var_types
        analysis_vars <- setdiff(cols, by_var)
        nonnormal_vars <- c()

        # Classify normality
        for (v in analysis_vars) {
          is_cat <- is.factor(df_sub[[v]]) || is.character(df_sub[[v]]) ||
                    (!is.null(vt) && v %in% vt$variable && vt$type[vt$variable == v] == "categorical")
          if (is_cat) next
          if (v %in% input$median_vars) {
            nonnormal_vars <- c(nonnormal_vars, v)
            next
          }
          if (!trial && isTRUE(input$test_normality)) {
            x <- na.omit(df_sub[[v]])
            if (length(x) >= 3) {
              is_normal <- tryCatch({
                if (length(x) > 5000) { set.seed(42); x <- sample(x, 5000) }
                shapiro.test(x)$p.value > 0.05
              }, error = function(e) TRUE)
              if (!is_normal) {
                nonnormal_vars <- c(nonnormal_vars, v)
              }
            }
          }
        }

        # --- Build Table 1 using base R (WebR-safe, no gtsummary) ---
        groups <- if (!is.null(by_var)) levels(df_sub[[by_var]]) else NULL
        n_total <- nrow(df_sub)
        rows <- list()

        # Column names with N counts
        group_col_names <- NULL
        group_n <- NULL
        if (!is.null(groups)) {
          group_n <- sapply(groups, function(g) sum(df_sub[[by_var]] == g, na.rm = TRUE))
          group_col_names <- paste0(by_var, ": ", groups, " (N=", group_n, ")")
        }
        overall_col_name <- paste0("Overall (N=", n_total, ")")
        tests_used <- character(0)  # for the table footnote
        fmt_count <- function(n, denom) {
          if (!denom) return(if (trial) paste0(n, "/0 (not estimable)") else paste0(n, " (0%)"))
          paste0(n, if (trial) paste0("/", denom) else "",
                 " (", round(100 * n / denom, 1), "%)")
        }

        for (v in analysis_vars) {
          is_cat <- is.factor(df_sub[[v]]) || is.character(df_sub[[v]]) ||
                    (!is.null(vt) && v %in% vt$variable && vt$type[vt$variable == v] == "categorical")
          n_miss_v <- sum(is.na(df_sub[[v]]))
          if (is_cat) {
            # Categorical variable
            lvls <- if (is.factor(df_sub[[v]])) levels(df_sub[[v]]) else sort(unique(na.omit(df_sub[[v]])))
            # Header row for this variable (carries the p-value)
            row <- list(Variable = paste0("**", v, "**"), Statistic = "n (%)")
            if (!is.null(groups)) {
              for (gi in seq_along(groups)) row[[group_col_names[gi]]] <- ""
            }
            row[[overall_col_name]] <- ""
            if (add_p) {
              tbl_test <- table(df_sub[[v]], df_sub[[by_var]])
              p_val <- tryCatch({
                # Use Fisher's exact test when expected cell counts are small
                # (chi-squared approximation unreliable); chi-squared otherwise.
                exp_counts <- suppressWarnings(chisq.test(tbl_test)$expected)
                if (any(exp_counts < 5)) {
                  tests_used <- c(tests_used, "Fisher's exact test")
                  if (all(dim(tbl_test) == 2)) {
                    fisher.test(tbl_test)$p.value
                  } else {
                    fisher.test(tbl_test, simulate.p.value = TRUE, B = 2000)$p.value
                  }
                } else {
                  tests_used <- c(tests_used, "chi-squared test")
                  suppressWarnings(chisq.test(tbl_test)$p.value)
                }
              }, error = function(e) NA)
              row[["p-value"]] <- if (!is.na(p_val)) {
                if (p_val < 0.001) "<0.001" else as.character(round(p_val, 3))
              } else ""
            }
            rows <- c(rows, list(row))
            # Level rows — percentages among non-missing observations
            for (lv in lvls) {
              row <- list(Variable = paste0("    ", lv), Statistic = "")
              if (!is.null(groups)) {
                for (gi in seq_along(groups)) {
                  g <- groups[gi]
                  sub <- df_sub[which(df_sub[[by_var]] == g), , drop = FALSE]
                  n_lv <- sum(sub[[v]] == lv, na.rm = TRUE)
                  denom <- sum(!is.na(sub[[v]]))
                  row[[group_col_names[gi]]] <- fmt_count(n_lv, denom)
                }
              }
              n_lv_all <- sum(df_sub[[v]] == lv, na.rm = TRUE)
              denom_all <- sum(!is.na(df_sub[[v]]))
              row[[overall_col_name]] <- fmt_count(n_lv_all, denom_all)
              rows <- c(rows, list(row))
            }
          } else {
            # Continuous variable
            is_nonnormal <- v %in% nonnormal_vars
            stat_label <- if (is_nonnormal) "Median (IQR)" else "Mean (SD)"
            row <- list(Variable = paste0("**", v, "**"), Statistic = stat_label)
            fmt_stat <- function(x) {
              x <- na.omit(x)
              if (!length(x)) return(if (trial) "Not estimable; n=0" else "Not estimable")
              stat <- if (is_nonnormal) {
                paste0(round(median(x), 2), " (", round(quantile(x, 0.25), 2), ", ", round(quantile(x, 0.75), 2), ")")
              } else {
                paste0(round(mean(x), 2), " (", if (length(x) > 1) round(sd(x), 2) else "SD not estimable", ")")
              }
              if (trial) paste0(stat, "; n=", length(x)) else stat
            }
            if (!is.null(groups)) {
              for (gi in seq_along(groups)) {
                g <- groups[gi]
                sub <- df_sub[which(df_sub[[by_var]] == g), , drop = FALSE]
                row[[group_col_names[gi]]] <- fmt_stat(sub[[v]])
              }
            }
            row[[overall_col_name]] <- fmt_stat(df_sub[[v]])
            # p-value
            if (add_p) {
              p_val <- tryCatch({
                n_groups <- length(groups)
                if (is_nonnormal) {
                  if (n_groups == 2) {
                    tests_used <- c(tests_used, "Wilcoxon rank-sum test")
                    wilcox.test(df_sub[[v]] ~ df_sub[[by_var]])$p.value
                  } else {
                    tests_used <- c(tests_used, "Kruskal-Wallis test")
                    kruskal.test(df_sub[[v]] ~ df_sub[[by_var]])$p.value
                  }
                } else {
                  if (n_groups == 2) {
                    tests_used <- c(tests_used, "t-test")
                    t.test(df_sub[[v]] ~ df_sub[[by_var]])$p.value
                  } else {
                    tests_used <- c(tests_used, "one-way ANOVA")
                    summary(aov(df_sub[[v]] ~ df_sub[[by_var]]))[[1]][["Pr(>F)"]][1]
                  }
                }
              }, error = function(e) NA)
              row[["p-value"]] <- if (!is.na(p_val)) {
                if (p_val < 0.001) "<0.001" else as.character(round(p_val, 3))
              } else ""
            }
            rows <- c(rows, list(row))
          }

          # Missing-data row for this variable (transparent missing reporting)
          if (n_miss_v > 0 || trial) {
            row <- list(Variable = "    Missing", Statistic = "n (%)")
            if (!is.null(groups)) {
              for (gi in seq_along(groups)) {
                g <- groups[gi]
                sub <- df_sub[which(df_sub[[by_var]] == g), , drop = FALSE]
                n_m <- sum(is.na(sub[[v]]))
                row[[group_col_names[gi]]] <- fmt_count(n_m, nrow(sub))
              }
            }
            row[[overall_col_name]] <- fmt_count(n_miss_v, n_total)
            rows <- c(rows, list(row))
          }
        }

        # Build data frame from rows
        all_cols <- unique(unlist(lapply(rows, names)))
        tbl_df <- do.call(rbind, lapply(rows, function(r) {
          vals <- sapply(all_cols, function(c) if (!is.null(r[[c]])) as.character(r[[c]]) else "")
          as.data.frame(as.list(vals), stringsAsFactors = FALSE)
        }))
        names(tbl_df) <- all_cols
        # Remove Overall column only if stratified and user didn't request it
        if (!is.null(by_var) && !isTRUE(input$add_overall)) {
          tbl_df <- tbl_df[, !grepl("^Overall", names(tbl_df)), drop = FALSE]
        }
        # Remove p-value column if not requested
        if (!add_p) {
          tbl_df <- tbl_df[, names(tbl_df) != "p-value", drop = FALSE]
        }

        table1_obj(tbl_df)
        table1_n(n_total)
        shared$table1 <- tbl_df
        notes <- c("Categorical percentages use available observations; missing percentages use the full column N.",
                   qs_label_note(shared$data, cols))
        if (trial) {
          notes <- c(notes, "Continuous summaries show the available n. Q1 and Q3 are the 25th and 75th percentiles.",
                     "No baseline significance tests are performed in the randomised-trial preset.")
          if (excluded_arms > 0L) {
            notes <- c(notes, paste0(excluded_arms, " row(s) with missing trial arm excluded from all columns."))
          }
        } else if (!is.null(by_var) && anyNA(df_sub[[by_var]])) {
          notes <- c(notes, "Rows with missing group appear only in the Overall column, if shown.")
        }
        if (length(tests_used) > 0L) {
          notes <- c(notes, paste0("Statistical tests: ", paste(unique(tests_used), collapse = "; "), "."))
        }
        if (length(identifiers)) {
          notes <- c(notes, "Possible identifier fields were included by explicit choice; review before sharing.")
        }
        shared$table1_footnote <- paste(notes, collapse = " ")
        showNotification("Table 1 generated", type = "message")
      }, error = function(e) {
        showNotification(paste("Error:", conditionMessage(e)), type = "error")
      })
    })

    output$table1_output <- renderUI({
      tbl <- table1_obj()
      if (is.null(tbl)) {
        return(p(class = "text-muted", "Configure settings and click 'Generate Table 1'"))
      }
      n_total <- table1_n()
      title <- paste0("Table 1. Characteristics of participants (N = ", n_total, ")")
      rendered_html <- df_to_html_table(tbl, title = title, id = ns("table1_html"),
                                        footnote = shared$table1_footnote)
      # Store for reuse in Step 5
      shared$table1_html <- rendered_html
      HTML(rendered_html)
    })

    observeEvent(input$export_html, {
      tbl <- table1_obj()
      if (is.null(tbl)) {
        showNotification("Generate a table first", type = "warning")
        return()
      }
      # Use JS to copy the rendered table HTML to clipboard
      session$sendCustomMessage("copyTableToClipboard", ns("table1_html"))
    })
  })
}


# =============================================================================
# MODULE: Step 4 — Regression Models
# =============================================================================

# An immutable model specification and a single fitting path used by the UI and replay.
qs_levels <- function(x) {
  if (is.factor(x)) return(levels(droplevels(x)))
  sort(unique(as.character(x[!is.na(x)])))
}

qs_var <- function(x) {
  if (length(x) != 1L || !is.character(x) || is.na(x) || !nzchar(x) ||
      grepl("[`\\\r\n]", x)) stop("Unsupported or missing variable name.")
  if (identical(make.names(x), x)) x else paste0("`", x, "`")
}

qs_survival_time <- function(x) {
  if (is.factor(x) || is.character(x)) {
    num <- suppressWarnings(as.numeric(as.character(x)))
    if (any(!is.na(x) & is.na(num))) stop("Follow-up time must be numeric.")
    x <- num
  }
  if (!is.numeric(x) || any(!is.finite(x[!is.na(x)]) | x[!is.na(x)] < 0))
    stop("Follow-up time must be finite and non-negative.")
  x
}

qs_population <- function(df, ids, eligible, used, vars, group, event, cluster) {
  strata <- if (length(group) && nzchar(group) && group %in% names(df)) {
    v <- as.character(df[[group]])
    # Encode missingness separately from any actual group label.
    split(ids, factor(match(v, unique(v)), levels = seq_along(unique(v))))
  } else list(ids)
  n <- function(ind, lev) sum(ind %in% lev)
  counts <- do.call(rbind, lapply(strata, function(i) {
    ok <- intersect(i, used)
    label <- if (length(group) && nzchar(group) && group %in% names(df)) {
      v <- as.character(df[[group]][i[1]])
      ifelse(is.na(v), "(group missing)", v)
    } else "All rows"
    data.frame(Group = label, Input = length(i), Eligible = n(i, eligible),
               Analysed = length(ok),
               Events = if (is.null(event)) NA_integer_ else sum(event[ok] == 1, na.rm = TRUE),
               Clusters = if (!length(cluster) || !nzchar(cluster)) NA_integer_ else length(unique(df[[cluster]][ok])),
               check.names = FALSE)
  }))
  reasons <- vapply(vars, function(v) sum(is.na(df[[v]][eligible])), integer(1))
  list(groups = counts, n_input = length(ids), n_eligible = length(eligible),
       n_used = length(used), n_excluded = length(ids) - length(eligible),
       n_complete = sum(stats::complete.cases(df[eligible, vars, drop = FALSE])),
       missing = data.frame(Variable = names(reasons), Rows = unname(reasons)))
}

qs_fit_spec <- function(data, spec, restriction = NULL) {
  df <- as.data.frame(data)
  ids <- seq_len(nrow(df))
  rownames(df) <- as.character(ids)
  if (!is.null(spec$var_types)) {
    for (v in intersect(spec$var_types$variable[spec$var_types$type=="numeric"], names(df))) {
      if (is.factor(df[[v]]) || is.character(df[[v]])) df[[v]] <- suppressWarnings(as.numeric(as.character(df[[v]])))
    }
    df <- prepare_model_data(df, spec$var_types)
  }
  typ <- spec$model_type
  out <- spec$outcome
  preds <- unique(spec$predictors)
  preds <- setdiff(preds, out)
  active <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  if (!length(preds) || !active(out)) stop("Select an outcome and at least one predictor.")
  fml <- stats::as.formula(paste(qs_var(out), "~", paste(vapply(preds, qs_var, ""), collapse = " + ")))
  time <- if (identical(typ, "cox")) spec$time_var else ""
  rand <- if (identical(typ, "lmer")) spec$random_var else ""
  off <- if (typ %in% c("poisson", "negbin")) spec$offset_var else ""
  cl <- if (isTRUE(spec$robust_se) && typ %in% c("lm","glm","poisson","negbin","riskratio")) spec$cluster_var else ""
  if (identical(typ,"cox") && (!active(time) || time == out)) stop("Select a follow-up time distinct from the event.")
  if (identical(typ,"lmer") && (!active(rand) || rand == out)) stop("Select a grouping variable distinct from the outcome.")
  if (active(off) && (off %in% c(out,preds))) stop("Exposure time must be distinct from the outcome and predictors.")
  if (active(cl) && cl == out) stop("The cluster must be distinct from the outcome.")
  vars <- unique(c(out, preds, Filter(active, c(time, rand, off, cl))))
  if (!all(vars %in% names(df))) stop("One or more analysis variables are absent from the data.")
  mixed <- FALSE
  if (identical(typ, "lmer")) {
    vals <- na.omit(df[[out]])
    mixed <- is.logical(vals) || is.numeric(vals) && length(vals) && all(vals %in% c(0,1)) ||
      (is.factor(vals) || is.character(vals)) && length(unique(vals)) == 2L
  }
  event <- NULL
  event_label <- NULL
  if (typ %in% c("glm","cox","riskratio") || mixed) {
    levels <- qs_levels(df[[out]])
    if (length(levels) != 2L) stop("The outcome must have exactly two observed levels.")
    event_label <- if (active(spec$event)) spec$event else to_binary01(df[[out]])$event_label
    if (!length(event_label) || !event_label %in% levels) stop("Select which outcome level is the event.")
    event <- as.integer(as.character(df[[out]]) == event_label)
    df[[out]] <- event
  }
  if (typ %in% c("poisson","negbin")) {
    counts <- to_count(df[[out]])
    if (is.null(counts)) stop("Count outcomes must be non-negative whole numbers.")
    df[[out]] <- counts
  }
  if (active(time)) df[[time]] <- qs_survival_time(df[[time]])
  if (active(off)) {
    t <- df[[off]]
    if (is.factor(t) || is.character(t)) {
      v <- suppressWarnings(as.numeric(as.character(t)))
      if (any(!is.na(t) & is.na(v))) stop("Exposure time must be numeric.")
      t <- v
    }
    if (!is.numeric(t) || any(!is.finite(t[!is.na(t)]) | t[!is.na(t)] <= 0))
      stop("Exposure time must be finite and strictly positive.")
    df[[off]] <- t
    fml <- stats::update(fml, paste(". ~ . + offset(log(", qs_var(off), "))"))
  }
  eligible <- ids
  if (active(spec$filters$variable)) {
    v <- spec$filters$variable
    if (!v %in% names(data) || !length(spec$filters$levels)) stop("Select the eligible levels.")
    eligible <- ids[!is.na(data[[v]]) & as.character(data[[v]]) %in% spec$filters$levels]
  }
  used <- eligible[stats::complete.cases(df[eligible, vars, drop = FALSE])]
  if (!is.null(restriction)) used <- intersect(used, restriction)
  if (!length(used)) stop("No eligible complete rows remain for this model.")
  d <- droplevels(df[used,,drop=FALSE])
  for (v in preds) {
    if (is.character(d[[v]]) || is.logical(d[[v]])) d[[v]] <- factor(d[[v]])
    if (is.factor(d[[v]])) {
      if (nlevels(d[[v]]) < 2L) stop(paste("Predictor has only one level among analysed rows:", v))
      r <- if (v %in% names(spec$references)) unlist(spec$references[[v]], use.names=FALSE) else ""
      if (active(r)) {
        if (!r %in% levels(d[[v]])) stop(paste("Reference level is absent among analysed rows:", v))
        d[[v]] <- stats::relevel(d[[v]], ref = r)
      }
    }
  }
  if (!is.null(event) && length(unique(d[[out]])) != 2L) stop("Both event levels must be present among analysed rows.")
  mod <- switch(typ,
    lm = stats::lm(fml, data=d, na.action=stats::na.fail),
    glm = stats::glm(fml, data=d, family=stats::binomial(), na.action=stats::na.fail),
    poisson = stats::glm(fml,data=d,family=stats::poisson(),na.action=stats::na.fail),
    riskratio = stats::glm(fml,data=d,family=stats::poisson(),na.action=stats::na.fail),
    negbin = MASS::glm.nb(fml,data=d,na.action=stats::na.fail),
    cox = {
      sf <- stats::as.formula(paste0("survival::Surv(",qs_var(time),",",qs_var(out),") ~ ",
                                    paste(vapply(preds,qs_var,""),collapse=" + ")))
      survival::coxph(sf,data=d,na.action=stats::na.fail,model=TRUE)
    },
    lmer = if (mixed) {
      mf <- stats::update(fml,paste(". ~ . + (1 |", qs_var(rand), ")"))
      lme4::glmer(mf,data=d,family=stats::binomial(),na.action=stats::na.fail)
    } else nlme::lme(fixed=fml,random=stats::as.formula(paste("~ 1 |",qs_var(rand))),
                      data=d,na.action=stats::na.fail),
    stop("Unknown model type.")
  )
  cluster <- if (active(cl)) d[[cl]] else NULL
  if (!is.null(cluster) && length(unique(cluster)) < 2) stop("Cluster-robust inference needs at least two clusters.")
  robust <- NULL
  if (typ == "riskratio" || !is.null(cluster)) {
    if (anyNA(stats::coef(mod))) stop("Some coefficients cannot be estimated; simplify the model before using robust inference.")
    cov <- if (typ=="riskratio") qs_rr_vcov(mod, cluster) else sandwich::vcovCL(mod,cluster=cluster)
    robust <- lmtest::coeftest(mod, vcov.=cov, df=if (is.null(cluster)) Inf else length(unique(cluster))-1L)
  }
  pop <- qs_population(df, ids, eligible, used, vars, spec$population_group, event,
                       if (active(cl)) cl else if (active(rand)) rand else "")
  list(fit=mod, df=d, used=used, eligible=eligible, robust=robust,
       event_label=event_label, binary_mixed=mixed, cluster=cluster, population=pop)
}

qs_tidy_fit <- function(result, type) {
  m <- result$fit
  if (type == "lmer") {
    s <- if (inherits(m,"lme")) summary(m)$tTable else summary(m)$coefficients
    t <- data.frame(term=rownames(s), estimate=s[,1], std.error=s[,2],
                    statistic=s[,if (inherits(m,"lme")) 4 else 3],
                    p.value=s[,ncol(s)], row.names=NULL)
    t$conf.low <- t$estimate-1.96*t$std.error
    t$conf.high <- t$estimate+1.96*t$std.error
  } else t <- broom::tidy(m,conf.int=TRUE)
  if (!is.null(result$robust)) {
    r <- result$robust[match(t$term, rownames(result$robust)),,drop=FALSE]
    t$estimate <- r[,1]; t$std.error <- r[,2]; t$statistic <- r[,3]; t$p.value <- r[,4]
    df <- attr(result$robust,"df")
    crit <- if (length(df) && is.finite(df)) stats::qt(.975,df) else stats::qnorm(.975)
    t$conf.low <- t$estimate-crit*t$std.error
    t$conf.high <- t$estimate+crit*t$std.error
  }
  if (is_exp_model(type) || type=="riskratio" || result$binary_mixed) {
    # Preserve the raw precision until display; double rounding used to make
    # the report CI and the forest-plot CI disagree near a rounding boundary.
    t$OR_HR <- exp(t$estimate)
    t$ci_lower <- exp(t$conf.low)
    t$ci_upper <- exp(t$conf.high)
  }
  t
}

qs_fit_paired <- function(data,left_spec,right_spec) {
  if (!identical(left_spec$outcome,right_spec$outcome) ||
      !identical(left_spec$model_type,right_spec$model_type) ||
      !identical(left_spec$event,right_spec$event) ||
      !identical(left_spec$time_var,right_spec$time_var))
    stop("Common-sample comparison requires the same outcome, model family, event and follow-up definition.")
  l <- qs_fit_spec(data,left_spec)
  r <- qs_fit_spec(data,right_spec)
  rows <- intersect(l$used,r$used)
  if (!length(rows)) stop("The models have no eligible complete rows in common.")
  list(left=qs_fit_spec(data,left_spec,restriction=rows),right=qs_fit_spec(data,right_spec,restriction=rows))
}

model_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(4,
        div(class = "well",
          h4("Model Specification"),
          div(class = "alert alert-info", style = "font-size: 13px; padding: 8px 12px;",
            tags$strong("Missing data: "),
            "Complete case analysis (listwise deletion) is used. ",
            "Observations with missing values in the outcome or any predictor variable are excluded from the model."
          ),
          selectInput(ns("outcome"), "Outcome / event variable:", choices = NULL),
          selectInput(ns("model_type"), "Model type:", choices = c(
            "Linear regression" = "lm",
            "Logistic regression" = "glm",
            "Risk ratios for binary outcomes (modified Poisson)" = "riskratio",
            "Poisson regression (counts)" = "poisson",
            "Negative binomial (overdispersed counts)" = "negbin",
            "Cox regression" = "cox",
            "Mixed model (Experimental)" = "lmer"
          )),
          checkboxGroupInput(ns("predictors"), "Predictor variables:", choices = NULL),
          uiOutput(ns("predictor_types_info")),
          uiOutput(ns("risk_exposure_ui")),
           tags$details(tags$summary("Eligibility, event and reference levels"),
                       uiOutput(ns("population_controls"))),
           conditionalPanel(
             condition = paste0("input['", ns("model_type"), "'] == 'poisson' || input['", ns("model_type"), "'] == 'negbin'"),
             selectInput(ns("offset_var"), "Exposure time (optional offset)", choices=c("Equal exposure / no offset"="")),
             textInput(ns("offset_unit"), "Exposure time unit", value="", placeholder="e.g. person-years")
           ),
          hr(),
          conditionalPanel(
            condition = paste0("input['", ns("model_type"), "'] == 'cox'"),
            selectInput(ns("time_var"), "Time variable:", choices = NULL)
          ),
          conditionalPanel(
            condition = paste0("input['", ns("model_type"), "'] == 'lmer'"),
            selectInput(ns("random_var"), "Random effect (grouping):", choices = NULL),
            p(class = "text-muted small",
              "Automatically fits linear (continuous outcome) or logistic ",
              "(binary outcome) mixed model based on the outcome variable. ",
              "May be slow in WebR.")
          ),
          hr(),
          # Cluster-robust SEs are only implemented for lm/glm — hide otherwise
          conditionalPanel(
            condition = paste0("input['", ns("model_type"), "'] == 'lm' || input['", ns("model_type"), "'] == 'poisson' || ",
                                "input['", ns("model_type"), "'] == 'glm' || input['", ns("model_type"), "'] == 'riskratio' || input['", ns("model_type"), "'] == 'negbin'"),
            checkboxInput(ns("robust_se"), "Cluster-robust SEs (sandwich)", value = FALSE),
            conditionalPanel(
              condition = paste0("input['", ns("robust_se"), "']"),
              selectInput(ns("cluster_var"), "Cluster variable:", choices = NULL)
            )
          ),
          checkboxInput(ns("show_vif"), "Show VIF (multicollinearity)", value = FALSE),
          hr(),
          actionButton(ns("fit_model"), "Fit Model", class = "btn-primary"),
          br(), br(),
          actionButton(ns("copy_results"), "Copy table to clipboard",
                       class = "btn-outline-secondary btn-sm")
        )
      ),
      column(8,
         tabsetPanel(selected="Results",
           tabPanel("Analysis population",uiOutput(ns("population_table"))),
           tabPanel("Compare models",
                    actionButton(ns("pin_model"),"Save current fit"),
                    actionButton(ns("clear_pin"),"Clear saved fit"),
                    checkboxInput(ns("common_sample"),"Refit both on the same rows",value=FALSE),
                   uiOutput(ns("comparison_table"))),
           tabPanel("Results",
            div(style = "margin-top: 10px;",
              uiOutput(ns("model_results")),
              uiOutput(ns("binary_risks"))
            )
          ),
          tabPanel("Plots",
            div(style = "margin-top: 10px;",
              uiOutput(ns("plot_controls")),
              hr(),
              plotOutput(ns("model_plot"), height="auto"),
              div(style = "margin-top: 10px;",
                uiOutput(ns("vector_figure_choice")),
                actionButton(ns("download_plot"), "Download selected figure (600 dpi PNG)",
                             class = "btn-outline-secondary btn-sm"),
                actionButton(ns("download_vector"), "Download selected figure (vector PDF)",
                             class = "btn-outline-secondary btn-sm"),
                actionButton(ns("copy_plot"), "Copy selected figure (600 dpi PNG)",
                             class = "btn-outline-secondary btn-sm")
              )
            )
          ),
          tabPanel("Diagnostics",
            uiOutput(ns("diagnostics_output")),
            plotOutput(ns("forest_plot"), height = "400px")
          )
        )
      )
    )
  )
}

model_server <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observe({
      req(shared$data)
      vars <- names(shared$data)
      num_vars <- vars[sapply(shared$data, is.numeric)]
      updateSelectInput(session, "outcome", choices = vars)
      updateCheckboxGroupInput(session, "predictors", choices = vars)
      updateSelectInput(session, "time_var", choices = num_vars)
      updateSelectInput(session, "offset_var", choices=c("Equal exposure / no offset"="",num_vars))
      updateSelectInput(session, "random_var", choices = vars)
      updateSelectInput(session, "cluster_var", choices = vars)
    })

    # Show detected types for selected predictors
    output$predictor_types_info <- renderUI({
      req(shared$data, input$predictors, shared$var_types)
      vt <- shared$var_types
      preds <- input$predictors
      if (length(preds) == 0) return(NULL)
      info <- sapply(preds, function(v) {
        detected <- if (v %in% vt$variable) vt$type[vt$variable == v] else "unknown"
        paste0(v, " [", detected, "]")
      })
      p(class = "text-muted small",
        strong("Detected types: "),
        paste(info, collapse = ", "),
        br(),
        "Categorical variables will be auto-converted to factors.")
    })

    output$risk_exposure_ui <- renderUI({
      req(identical(input$model_type, "riskratio"))
      vt <- shared$var_types
      eligible <- if (is.null(vt)) character() else
        intersect(setdiff(input$predictors, input$outcome), vt$variable[vt$type == "categorical"])
      selectInput(ns("risk_exposure"), "Categorical predictor for risk summaries",
                  choices = c("(ratios only)" = "", eligible),
                  selected = if (!is.null(shared$restore_spec)) shared$restore_spec$risk_exposure else isolate(input$risk_exposure))
    })

    model_fit <- reactiveVal(NULL)
    model_tidy <- reactiveVal(NULL)
    model_missing_info <- reactiveVal(NULL)
    mixed_model_binary <- reactiveVal(FALSE)
    mixed_model_icc <- reactiveVal(NULL)

    setting_id <- function(prefix,var) {
      pos <- match(var,names(shared$data))
      if (length(pos)==1L && !is.na(pos)) paste0(prefix,"_",pos) else paste0(prefix,"_none")
    }

    output$population_controls <- renderUI({
      req(shared$data)
      d <- shared$data
      vt <- shared$var_types
      cats <- if (!is.null(vt)) vt$variable[vt$type == "categorical"] else character()
      cats <- cats[vapply(d[cats], function(x) length(qs_levels(x)) <= 100, logical(1))]
      tagList(
        selectInput(ns("eligible_var"), "Eligibility variable (optional)", c("All rows"="", cats), selected=isolate(input$eligible_var)),
        uiOutput(ns("eligibility_levels_ui")),
        selectInput(ns("population_group"), "Show sample counts by", c("Overall only"="", cats), selected=isolate(input$population_group)),
        uiOutput(ns("event_and_references"))
      )
    })
    output$eligibility_levels_ui <- renderUI({
      req(shared$data, input$eligible_var)
      lev <- qs_levels(shared$data[[input$eligible_var]])
      restored <- shared$restore_spec
      picked <- if (!is.null(restored) && identical(restored$filters$variable,input$eligible_var)) restored$filters$levels else lev
      selectInput(ns(setting_id("eligible_levels",input$eligible_var)), "Eligible levels", lev, multiple=TRUE, selected=picked)
    })
    output$event_and_references <- renderUI({
      req(shared$data, input$outcome)
      d <- shared$data
      vt <- shared$var_types
      preds <- intersect(input$predictors,names(d))
      refs <- if (is.null(vt)) character() else intersect(preds,vt$variable[vt$type=="categorical"])
      restored <- shared$restore_spec
      event <- qs_levels(d[[input$outcome]])
      e <- if (length(event)==2 && input$model_type %in% c("cox","glm","riskratio","lmer"))
        selectInput(ns(setting_id("event_level",input$outcome)), "Event (coded 1)", event,
                    selected=if (!is.null(restored) && identical(restored$outcome,input$outcome) && length(restored$event) && nzchar(restored$event)) restored$event else event[2])
      tagList(e, lapply(refs, function(v) {
        id <- paste0("reference_",match(v,names(d)))
        lev <- qs_levels(d[[v]])
        selectInput(ns(id), paste("Reference:",v),c("Data default"="",lev),
                    selected=if (!is.null(restored) && v %in% names(restored$references)) restored$references[[v]] else isolate(input[[id]]))
      }))
    })
    observeEvent(shared$restore_spec, {
      spec <- shared$restore_spec
      req(shared$data,spec)
      if (!is.null(spec$var_types)) shared$var_types <- spec$var_types
      updateSelectInput(session,"model_type",selected=spec$model_type)
      updateSelectInput(session,"outcome",selected=spec$outcome)
      updateCheckboxGroupInput(session,"predictors",selected=spec$predictors)
      for (field in c("time_var","random_var","cluster_var","offset_var","risk_exposure","population_group")) {
        if (length(spec[[field]])) updateSelectInput(session,field,selected=spec[[field]])
      }
      updateCheckboxInput(session,"robust_se",value=isTRUE(spec$robust_se))
      updateTextInput(session,"offset_unit",value=if (length(spec$offset_unit)) spec$offset_unit else "")
      updateSelectInput(session,"eligible_var",selected=spec$filters$variable)
      updateSelectInput(session,setting_id("eligible_levels",spec$filters$variable),selected=spec$filters$levels)
      updateSelectInput(session,setting_id("event_level",spec$outcome),selected=spec$event)
    }, ignoreNULL=TRUE)

    output$population_table <- renderUI({
      pinfo <- shared$model_result$population
      if (is.null(pinfo)) return(p("Fit a model to see its analysis population."))
      group <- pinfo$groups
      if (all(is.na(group$Events))) group$Events <- NULL
      if (all(is.na(group$Clusters))) group$Clusters <- NULL
      tagList(
        HTML(df_to_html_table(group,title="Analysis population")),
        p(sprintf("%d input rows; %d outside eligibility; %d eligible but incomplete; %d complete; %d analysed.",
                  pinfo$n_input,pinfo$n_excluded,pinfo$n_eligible-pinfo$n_complete,pinfo$n_complete,pinfo$n_used)),
        if (pinfo$n_complete > pinfo$n_used) p(pinfo$n_complete-pinfo$n_used,"complete rows outside the comparison sample."),
        if (any(pinfo$missing$Rows>0))
          HTML(df_to_html_table(pinfo$missing[pinfo$missing$Rows>0,,drop=FALSE],
                               title="Missing among eligible rows",
                               footnote="Reasons overlap: one row may be counted under several variables.")))
    })
    pinned_model <- reactiveVal(NULL)
    observeEvent(input$pin_model, {
      req(shared$model_result)
      pinned_model(shared$model_result)
      showNotification("Saved the current fit for comparison.",type="message")
    })
    observeEvent(input$clear_pin, pinned_model(NULL))
    observeEvent(shared$data_epoch, {
      model_fit(NULL); model_tidy(NULL); model_missing_info(NULL); mixed_model_icc(NULL)
      pinned_model(NULL)
    },ignoreInit=TRUE)
    output$comparison_table <- renderUI({
      pinned <- pinned_model()
      current <- shared$model_result
      if (is.null(pinned) || is.null(current)) return(p("Fit a model, save it for comparison, then fit a second model."))
      same <- input$common_sample %in% TRUE
      show <- function(res, model) {
        t <- res$tidy
        p <- res$population
        ratio <- "OR_HR" %in% names(t)
        data.frame(Model=model, Term=t$term, Scale=if (ratio) exp_label(res$type) else "Coefficient",
                   N=p$n_used, Estimate=if(ratio)t$OR_HR else t$estimate,
                   Lower=if(ratio)t$ci_lower else t$conf.low,
                   Upper=if(ratio)t$ci_upper else t$conf.high, check.names=FALSE)
      }
      tryCatch({
        if (same) {
          fit <- qs_fit_paired(shared$data,pinned$repro_spec,current$repro_spec)
          pinned$tidy <- qs_tidy_fit(fit$left,pinned$type); pinned$population <- fit$left$population
          current$tidy <- qs_tidy_fit(fit$right,current$type); current$population <- fit$right$population
        }
        a <- show(pinned,"Saved"); b <- show(current,"Current")
        order <- union(a$Term,b$Term)
        x <- merge(a[, -1], b[, -1], by="Term", all=TRUE, sort=FALSE, suffixes=c(".saved",".current"))
        x <- x[match(order,x$Term),,drop=FALSE]
        tagList(p(if(same) "Both models were refitted on the same eligible complete rows. This preview does not replace either original fit." else
                       "Models shown as originally fitted. Equal N does not imply identical analysis rows."),
                HTML(df_to_html_table(x,title="Saved vs current model")))
      }, error=function(e) p(class="text-danger",conditionMessage(e)))
    })

    observeEvent(input$fit_model, {
      req(shared$data)
      preds <- input$predictors
      outcome <- input$outcome

      if (length(preds) == 0 || is.null(outcome)) {
        showNotification("Select outcome and at least one predictor", type = "warning")
        return()
      }

      # Remove outcome from predictors if selected
      preds <- setdiff(preds, outcome)
      if (length(preds) == 0) {
        showNotification("Select predictors different from the outcome", type = "warning")
        return()
      }

      refs <- setNames(lapply(preds,function(v) {
        x <- input[[paste0("reference_",match(v,names(shared$data)))]]
        if (is.null(x)) "" else x
      }),preds)
      spec <- list(model_type=input$model_type,outcome=outcome,predictors=preds,
                   var_types=shared$var_types,event=if (input$model_type %in% c("glm","cox","riskratio","lmer")) input[[setting_id("event_level",outcome)]] else NULL,
                   references=refs,time_var=input$time_var,random_var=input$random_var,
                   cluster_var=input$cluster_var,robust_se=isTRUE(input$robust_se),
                   offset_var=input$offset_var,offset_unit=input$offset_unit,
                   risk_exposure=input$risk_exposure,population_group=input$population_group,
                   filters=list(variable=input$eligible_var,levels=input[[setting_id("eligible_levels",input$eligible_var)]]))
      if (!is.null(input$offset_var) && nzchar(input$offset_var) &&
          input$model_type %in% c("poisson","negbin") &&
          (is.null(input$offset_unit) || !nzchar(trimws(input$offset_unit)))) {
        showNotification("Enter the unit for exposure time, such as person-years.",type="error")
        return()
      }
      tryCatch({
        result <- qs_fit_spec(shared$data,spec)
        mod <- result$fit
        df <- result$df
        tidy_df <- qs_tidy_fit(result,spec$model_type)
        binary_risks <- if (spec$model_type=="riskratio")
          qs_binary_risks(mod,df,spec$risk_exposure,cluster=result$cluster)
        if (!is.null(result$event_label)) spec$event <- result$event_label
        if (spec$model_type %in% c("lm","glm","poisson","riskratio","negbin","cox"))
          shared$pkgs_used <- union(shared$pkgs_used,"broom")
        if (spec$model_type=="negbin") shared$pkgs_used <- union(shared$pkgs_used,"MASS")
        if (spec$model_type=="cox") shared$pkgs_used <- union(shared$pkgs_used,"survival")
        if (!is.null(result$robust)) shared$pkgs_used <- union(shared$pkgs_used,c("sandwich","lmtest"))
        if (!is.null(result$cluster) && length(unique(result$cluster)) < 30)
          showNotification("Few clusters: review small-sample inference before using these confidence intervals.",type="warning",duration=10)
        mixed_model_binary(result$binary_mixed)
        if (spec$model_type=="lmer") {
          # Calculate ICC with 95% CI
          tryCatch({
            if (inherits(mod, "lme")) {
              # nlme::lme — extract variance components
              vc_raw <- nlme::VarCorr(mod)
              sigma2_u <- as.numeric(vc_raw[rownames(vc_raw) != "Residual", "Variance"][1])
              sigma2_e <- as.numeric(vc_raw["Residual", "Variance"])
              icc_val <- sigma2_u / (sigma2_u + sigma2_e)
            } else {
              # lme4 — VarCorr returns a data frame
              vc <- as.data.frame(lme4::VarCorr(mod))
              if (mixed_model_binary()) {
                sigma2_u <- vc$vcov[1]
                icc_val <- sigma2_u / (sigma2_u + (pi^2 / 3))
              } else {
                sigma2_u <- vc$vcov[vc$grp != "Residual"][1]
                sigma2_e <- vc$vcov[vc$grp == "Residual"][1]
                icc_val <- sigma2_u / (sigma2_u + sigma2_e)
              }
            }
            # Approximate 95% CI using delta method
            n_groups <- length(unique(na.omit(df[[input$random_var]])))
            icc_se <- sqrt((2 * (1 - icc_val)^2 * (1 + (n_groups - 1) * icc_val)^2) /
                           (n_groups * (n_groups - 1)))
            icc_low <- max(0, icc_val - 1.96 * icc_se)
            icc_high <- min(1, icc_val + 1.96 * icc_se)
            mixed_model_icc(list(
              icc = round(icc_val, 3),
              ci_low = round(icc_low, 3),
              ci_high = round(icc_high, 3),
              group_var = input$random_var,
              n_groups = n_groups
            ))
          }, error = function(e) {
            mixed_model_icc(NULL)
          })
        } else mixed_model_icc(NULL)
        model_fit(mod)
        model_tidy(tidy_df)
        shared$model_result <- list(fit=mod,tidy=tidy_df,type=spec$model_type,
          is_binary_mixed=result$binary_mixed, used_robust_se=!is.null(result$robust),
          binary_risks=binary_risks, repro_spec=spec, population=result$population, eligible_rows=result$eligible,
          variable_labels=qs_label_note(shared$data, c(spec$outcome, spec$predictors)))
        n_total <- result$population$n_eligible
        n_used <- result$population$n_used
        n_dropped <- n_total-n_used
        model_missing_info(list(n_total=n_total,n_used=n_used,n_dropped=n_dropped,
                                 n_events=n_events_of(mod)))

        if (n_dropped > 0) {
          showNotification(
            paste0("Model fitted. ", n_dropped, " of ", n_total,
                   " observations (", round(100 * n_dropped / n_total, 1),
                   "%) excluded due to missing data."),
            type = "warning", duration = 10)
        } else {
          showNotification("Model fitted. All eligible rows were included.", type = "message")
        }

      }, error = function(e) {
        showNotification(paste("Model error:", friendly_model_error(conditionMessage(e))),
                         type = "error", duration = 12)
      })
    })

    output$binary_risks <- renderUI(qs_binary_risks_html(shared$model_result$binary_risks))

    output$model_results <- renderUI({
      tidy_df <- model_tidy()
      if (is.null(tidy_df)) {
        return(p(class = "text-muted", "Configure model and click 'Fit Model'"))
      }

      # Missing data summary banner
      miss_info <- model_missing_info()
      missing_banner <- NULL
      if (!is.null(miss_info)) {
        if (miss_info$n_dropped > 0) {
          missing_banner <- div(class = "alert alert-warning", style = "font-size: 13px;",
            tags$strong("Missing data: "),
            paste0(miss_info$n_dropped, " of ", miss_info$n_total, " observations (",
                   round(100 * miss_info$n_dropped / miss_info$n_total, 1),
                   "%) were excluded due to missing values (complete case analysis). ",
                   "Model fitted on ", miss_info$n_used, " complete observations."))
        } else {
          missing_banner <- div(class = "alert alert-success", style = "font-size: 13px;",
            tags$strong("Missing data: "),
            paste0("Model fitted on all ", miss_info$n_total, " eligible observations."))
        }
      }

      # ICC banner for mixed models
      icc_banner <- NULL
      icc_info <- mixed_model_icc()
      if (!is.null(icc_info) && shared$model_result$repro_spec$model_type == "lmer") {
        model_type_label <- if (mixed_model_binary()) "Binary" else "Linear"
        icc_banner <- div(class = "alert alert-info", style = "font-size: 13px;",
          tags$strong(paste0(model_type_label, " mixed model — ")),
          tags$strong("ICC: "), paste0(icc_info$icc,
            " (95% CI: ", icc_info$ci_low, " to ", icc_info$ci_high, ")"),
          br(),
          tags$span(class = "text-muted small",
            paste0("Grouping variable: ", icc_info$group_var,
                   " (", icc_info$n_groups, " groups). ",
                   "ICC represents the proportion of total variance attributable to between-group differences.")))
      }

      offset_info <- if (shared$model_result$type %in% c("poisson","negbin") &&
          length(shared$model_result$repro_spec$offset_var) &&
          nzchar(shared$model_result$repro_spec$offset_var))
        p(class="text-muted",paste("Log exposure-time offset:",
          shared$model_result$repro_spec$offset_var,paste0("(",shared$model_result$repro_spec$offset_unit,").")))

      # Discrimination (AUC) banner for logistic models
      auc_banner <- NULL
      if (shared$model_result$repro_spec$model_type == "glm") {
        mod_auc <- model_fit()
        a <- tryCatch(calc_auc(fitted(mod_auc), mod_auc$y), error = function(e) NULL)
        if (!is.null(a)) {
          shared$model_auc <- a
          auc_banner <- div(class = "alert alert-info", style = "font-size: 13px;",
            tags$strong("Discrimination - AUC: "),
            paste0(round(a$auc, 3), " (95% CI ", round(a$lo, 3), " to ", round(a$hi, 3), ")"),
            tags$span(class = "text-muted small",
              paste0("  [", a$n_events, " events / ", a$n_nonevents, " non-events; ",
                     "0.5 = no discrimination, 1.0 = perfect. See Plots tab for the ROC curve.]")))
        }
      } else {
        shared$model_auc <- NULL
      }

      # AIC / BIC model fit statistics
      fit_stats_banner <- NULL
      mod <- model_fit()
      if (!is.null(mod)) {
        fit_parts <- tryCatch({
          parts <- list()
          aic_val <- tryCatch(AIC(mod), error = function(e) NULL)
          bic_val <- tryCatch(BIC(mod), error = function(e) NULL)
          if (!is.null(aic_val) && is.finite(aic_val)) parts$AIC <- round(aic_val, 1)
          if (!is.null(bic_val) && is.finite(bic_val)) parts$BIC <- round(bic_val, 1)
          parts
        }, error = function(e) list())
        if (length(fit_parts) > 0) {
          stats_text <- paste(names(fit_parts), "=", unlist(fit_parts), collapse = "    ")
          fit_stats_banner <- div(style = "font-size: 13px; color: #555; margin-top: 8px; margin-bottom: 8px;",
            tags$strong("Model fit: "), stats_text)
        }
      }

      table_html <- HTML(qs_regression_table_html(shared$model_result, id = ns("model_results_html")))
      tagList(missing_banner, offset_info, icc_banner, auc_banner, table_html, fit_stats_banner)
    })

    # Copy regression results to clipboard
    observeEvent(input$copy_results, {
      if (is.null(model_tidy())) {
        showNotification("Fit a model first", type = "warning")
        return()
      }
      session$sendCustomMessage("copyTableToClipboard", ns("model_results_html"))
    })

    output$diagnostics_output <- renderUI({
      mod <- model_fit()
      if (is.null(mod)) return(p(class = "text-muted", "Fit a model first"))

      diag_parts <- list()

      # VIF
      if (input$show_vif && shared$model_result$repro_spec$model_type %in% c("lm", "glm", "poisson", "negbin")) {
        if (requireNamespace("car", quietly = TRUE)) {
          shared$pkgs_used <- union(shared$pkgs_used, "car")
          vif_html <- tryCatch({
            vif_vals <- car::vif(mod)
            if (is.matrix(vif_vals)) vif_vals <- vif_vals[, "GVIF"]
            vif_df <- data.frame(
              Variable = names(vif_vals),
              VIF = round(vif_vals, 3),
              Flag = ifelse(vif_vals > 10, "HIGH", ifelse(vif_vals > 5, "Moderate", "OK")),
              stringsAsFactors = FALSE
            )
            tbl_html <- df_to_html_table(vif_df)
            paste0("<h5>Variance Inflation Factors (VIF)</h5>",
              "<p class='text-muted small'>VIF > 5: moderate concern. VIF > 10: serious multicollinearity.</p>",
              tbl_html)
          }, error = function(e) {
            paste0("<p>VIF error: ", htmltools::htmlEscape(conditionMessage(e)), "</p>")
          })
          diag_parts <- c(diag_parts, list(vif_html))
        }
      }

      # Estimated marginal means (lm/glm/count models)
      if (shared$model_result$repro_spec$model_type %in% c("lm", "glm", "poisson", "negbin")) {
        if (requireNamespace("emmeans", quietly = TRUE)) {
          shared$pkgs_used <- union(shared$pkgs_used, "emmeans")
          emm_html <- tryCatch({
            preds <- shared$model_result$repro_spec$predictors
            factor_preds <- preds[sapply(shared$data[preds], function(x) {
              is.factor(x) || is.character(x) || (is.numeric(x) && length(unique(na.omit(x))) <= 10)
            })]
            if (length(factor_preds) > 0) {
              emm <- emmeans::emmeans(mod, factor_preds[1])
              emm_df <- as.data.frame(summary(emm))
              emm_df[] <- lapply(emm_df, function(x) if (is.numeric(x)) round(x, 3) else x)
              tbl_html <- df_to_html_table(emm_df)
              paste0("<h5>Estimated Marginal Means: ", factor_preds[1], "</h5>", tbl_html)
            } else NULL
          }, error = function(e) NULL)
          if (!is.null(emm_html)) diag_parts <- c(diag_parts, list(emm_html))
        }
      }

      # Cox regression diagnostics
      if (shared$model_result$repro_spec$model_type == "cox") {
        cox_html <- tryCatch({
          parts <- "<h5>Cox Model Diagnostics</h5>"

          # Concordance
          concordance_val <- tryCatch({
            gl <- summary(mod)
            if (!is.null(gl$concordance)) {
              c_val <- gl$concordance["C"]
              if (!is.na(c_val)) round(c_val, 3) else NULL
            } else NULL
          }, error = function(e) NULL)

          if (!is.null(concordance_val)) {
            parts <- paste0(parts,
              "<p><strong>Concordance (C-statistic):</strong> ", concordance_val,
              " <span class='text-muted small'>(0.5 = no discrimination, 1.0 = perfect)</span></p>")
          }

          # Proportional hazards test (Schoenfeld residuals)
          ph_test <- survival::cox.zph(mod)
          ph_df <- as.data.frame(ph_test$table)
          ph_df$Variable <- rownames(ph_df)
          ph_df <- ph_df[, c("Variable", "chisq", "df", "p"), drop = FALSE]
          names(ph_df) <- c("Variable", "Chi-sq", "df", "p-value")
          ph_df[["Chi-sq"]] <- round(ph_df[["Chi-sq"]], 3)
          ph_df[["p-value"]] <- ifelse(ph_df[["p-value"]] < 0.001, "<0.001",
                                       round(ph_df[["p-value"]], 4))

          tbl_html <- df_to_html_table(ph_df)
          paste0(parts,
            "<h5>Test of Proportional Hazards Assumption</h5>",
            "<p class='text-muted small'>Schoenfeld residuals test. ",
            "A significant p-value (p < 0.05) suggests the proportional hazards assumption may be violated.</p>",
            tbl_html)
        }, error = function(e) {
          paste0("<p>Cox diagnostics error: ", htmltools::htmlEscape(conditionMessage(e)), "</p>")
        })
        diag_parts <- c(diag_parts, list(cox_html))
      }

      if (length(diag_parts) == 0) {
        return(HTML("<p class='text-muted'>No diagnostics to show. Enable VIF or fit a model with factor predictors for marginal means.</p>"))
      }
      HTML(paste(diag_parts, collapse = ""))
    })

    # Diagnostics forest plot as a reactive (so we can reuse it for export)
    diagnostics_forest_plot <- reactive({
      tidy_df <- model_tidy()
      if (is.null(tidy_df)) return(NULL)

      plot_df <- tidy_df[tidy_df$term != "(Intercept)", ]
      if (nrow(plot_df) == 0) return(NULL)

      miss_info <- model_missing_info()
      n_diag <- if (!is.null(miss_info)) miss_info$n_used else "?"

      if ("OR_HR" %in% names(plot_df)) {
        plot_df$est <- exp(as.numeric(plot_df$estimate))
        plot_df$lo <- exp(as.numeric(plot_df$conf.low))
        plot_df$hi <- exp(as.numeric(plot_df$conf.high))
        build_forest_plot(plot_df,
          title = paste0("Forest Plot - All Predictors (N = ", n_diag, ")"),
          x_label = paste0(sub("s$", "", exp_label_full(shared$model_result$repro_spec$model_type)),
                           " (95% CI, log scale)"),
          ref_line = 1, log_scale = TRUE)
      } else {
        plot_df$est <- as.numeric(plot_df$estimate)
        plot_df$lo <- as.numeric(plot_df$conf.low)
        plot_df$hi <- as.numeric(plot_df$conf.high)
        build_forest_plot(plot_df,
          title = paste0("Forest Plot - All Predictors (N = ", n_diag, ")"),
          x_label = "Coefficient (95% CI)",
          ref_line = 0, log_scale = FALSE)
      }
    })

    output$forest_plot <- renderPlot({
      p <- diagnostics_forest_plot()
      if (!is.null(p)) {
        grid::grid.newpage()
        grid::grid.draw(qs_plot_caption(p))
      }
    })

    # Store diagnostics forest plot info for reports
    observe({
      mod <- model_fit()
      tidy_df <- model_tidy()
      if (is.null(mod) || is.null(tidy_df)) {
        shared$diagnostics_plot <- NULL
        return()
      }

      plot_df <- tidy_df[tidy_df$term != "(Intercept)", ]
      if (nrow(plot_df) == 0) {
        shared$diagnostics_plot <- NULL
        return()
      }

      # Build description
      mtype <- shared$model_result$repro_spec$model_type
      if (is_exp_model(mtype)) {
        label <- exp_label_full(mtype)
        desc_items <- sapply(seq_len(nrow(plot_df)), function(i) {
          r <- plot_df[i, ]
          paste0(r$term, ": ", round(r$OR_HR, 2),
                 " [", round(r$ci_lower, 2), "-", round(r$ci_upper, 2), "]",
                 ", p=", if (r$p.value < 0.001) "<0.001" else round(r$p.value, 3))
        })
        shared$diagnostics_plot <- list(
          type = "forest_plot_diagnostics",
          title = paste("Forest Plot:", label, "(All Predictors)"),
          description = paste0("Forest plot showing ", label,
            " with 95% CIs for all model predictors."),
          details = paste(desc_items, collapse = "; ")
        )
      } else {
        # Linear/mixed: coefficient plot
        desc_items <- sapply(seq_len(nrow(plot_df)), function(i) {
          r <- plot_df[i, ]
          paste0(r$term, ": ", round(r$estimate, 3),
                 " [", round(r$conf.low, 3), "-", round(r$conf.high, 3), "]",
                 ", p=", if (r$p.value < 0.001) "<0.001" else round(r$p.value, 3))
        })
        shared$diagnostics_plot <- list(
          type = "coefficient_plot",
          title = "Coefficient Plot (All Predictors)",
          description = "Coefficient plot showing regression coefficients with 95% CIs for all model predictors.",
          details = paste(desc_items, collapse = "; ")
        )
      }


    })

    # --- Plots tab: model-appropriate visualizations ---

    # Dynamic controls based on model type
    output$plot_controls <- renderUI({
      mod <- model_fit()
      if (is.null(mod)) {
        return(p(class = "text-muted", "Fit a model first (Results tab), then select variables to plot."))
      }
      mtype <- shared$model_result$repro_spec$model_type
      preds <- shared$model_result$repro_spec$predictors
      outcome <- shared$model_result$repro_spec$outcome
      if (length(preds) == 0) return(NULL)

      tidy_df <- model_tidy()
      if (is.null(tidy_df)) return(NULL)
      terms_no_int <- tidy_df$term[tidy_df$term != "(Intercept)"]

      # Forest plot term selection (all model types)
      forest_section <- tagList(
        p(strong("Forest Plot"), "— select terms to display:"),
        checkboxGroupInput(ns("plot_terms"), NULL,
          choices = terms_no_int, selected = terms_no_int)
      )

      if (mtype == "cox") {
        km_choices <- km_strata_choices(shared$data, preds)
        tagList(
          forest_section,
          hr(),
          p(strong("Kaplan-Meier Survival Curve")),
          selectInput(ns("km_strata"), "Stratify survival curve by:",
            choices = c(if (!length(km_choices)) c("Overall" = ""), km_choices),
            selected = if (length(km_choices)) km_choices[1] else ""),
          textInput(ns("km_times"), "Survival estimates at times (optional):",
            placeholder = "e.g. 6, 12, 24"),
          p(class = "text-muted small", "Use the same units as the follow-up variable."),
          uiOutput(ns("km_time_results"))
        )
      } else if (mtype %in% c("glm", "poisson", "negbin", "riskratio") ||
                 (mtype == "lmer" && mixed_model_binary())) {
        or_label <- if (mtype == "lmer") "Odds Ratios (mixed-effects)" else exp_label_full(mtype)
        tagList(
          p(tags$em(paste0("Showing: ", or_label))),
          forest_section
        )
      } else {
        # lm / continuous lmer
        tagList(
          forest_section,
          hr(),
          selectInput(ns("plot_type_lm"), "Additional plots:",
            choices = c("Forest Plot only" = "forest",
                        "Also show Exposure vs Outcome" = "scatter"),
            selected = "forest"),
          conditionalPanel(
            condition = paste0("input['", ns("plot_type_lm"), "'] == 'scatter'"),
            p(strong("Exposure vs Outcome"), "— select predictors:"),
            checkboxGroupInput(ns("plot_vars"), NULL,
              choices = preds, selected = preds),
            p(class = "text-muted small",
              "Numeric: scatter + regression line. Categorical: box plot.")
          )
        )
      }
    })

    km_plot_spec <- reactive({
      spec <- shared$model_result$repro_spec
      if (is.null(model_fit()) || !identical(spec$model_type,"cox") ||
          !requireNamespace("survival", quietly = TRUE)) return(NULL)
      df <- shared$data[shared$model_result$eligible_rows,,drop=FALSE]
      km_var <- input$km_strata
      choices <- km_strata_choices(df, spec$predictors)
      if (is.null(km_var) || !(km_var %in% choices))
        km_var <- if (length(choices)) choices[1] else ""
      tryCatch({
        data <- data.frame(time=qs_survival_time(df[[spec$time_var]]),
                           event=as.integer(as.character(df[[spec$outcome]])==spec$event))
        if (nzchar(km_var)) data$group <- df[[km_var]]
        f <- if (nzchar(km_var)) survival::Surv(time,event)~group else survival::Surv(time,event)~1
        fit <- survival::survfit(f,data=data)
        labs <- names(fit$strata)
        if (!is.null(labs)) names(fit$strata) <- paste0(km_var,"=",substring(labs,7L))
        list(fit=fit, variable=km_var)
      },error=function(e) NULL)
    })

    # Build from the current fit and inputs at export time, even when the
    # plot tab is hidden. Use the same table in the UI and in both reports.
    km_time_table <- reactive({
      spec <- km_plot_spec()
      if (is.null(spec)) return(NULL)
      times <- tryCatch(km_parse_times(input$km_times), error = identity)
      if (inherits(times, "error")) return(times)
      if (!length(times)) return(NULL)
      d <- km_at_times(spec$fit, times, spec$variable)
      fmt <- function(x) ifelse(is.na(x), "Not available", sprintf("%.1f%%", 100 * x))
      df_to_html_table(data.frame(Group = d$group, Time = d$time,
        "At risk" = d$n_risk, Survival = fmt(d$survival),
        "95% CI lower" = fmt(d$lower), "95% CI upper" = fmt(d$upper),
        check.names = FALSE), title = "Unadjusted survival estimates",
        footnote = "Survival is not reported beyond observed follow-up in a group.")
    })
    shared$km_report_time_table <- km_time_table
    output$km_time_results <- renderUI({
      tab <- km_time_table()
      if (inherits(tab, "error")) return(p(class = "text-danger", conditionMessage(tab)))
      if (!is.null(tab)) HTML(tab)
    })

    # The reactive that builds the list of model plots (forest, ROC, KM, ...).
    # Reports embed each figure separately (tall stacked composites get sliced
    # across PDF pages); the stacked view below is only for on-screen display.
    current_plot_list <- reactive({
      mod <- model_fit()
      if (is.null(mod)) return(NULL)
      mtype <- shared$model_result$repro_spec$model_type

      # Get analytical sample size for titles
      miss_info <- model_missing_info()
      n_analytical <- if (!is.null(miss_info)) miss_info$n_used else n_obs_used(mod)

      tidy_df <- model_tidy()
      if (is.null(tidy_df)) return(NULL)

      # Build plot list — always start with forest plot
      plot_list <- list()

      # --- Forest plot (all model types) ---
      # Use user-selected terms if available, otherwise all non-intercept terms
      all_terms <- tidy_df$term[tidy_df$term != "(Intercept)"]

      is_exp <- is_exp_model(mtype, mixed_model_binary())
      if (is_exp) {
        # Forest plot with OR/HR (exponentiated)
        sel <- if (!is.null(input$plot_terms) && length(input$plot_terms) > 0) {
          input$plot_terms
        } else {
          all_terms
        }
        plot_df <- tidy_df[tidy_df$term %in% sel, , drop = FALSE]
        if (nrow(plot_df) > 0) {
          plot_df$est <- exp(as.numeric(plot_df$estimate))
          plot_df$lo <- exp(as.numeric(plot_df$conf.low))
          plot_df$hi <- exp(as.numeric(plot_df$conf.high))
          est_label <- exp_label_full(mtype)
          forest_p <- build_forest_plot(plot_df,
            title = paste0("Forest Plot: ", est_label, " (N = ", n_analytical, ")"),
            x_label = paste0(est_label, " (95% CI, log scale)"),
            ref_line = 1, log_scale = TRUE)
          plot_list <- c(plot_list, list(forest_p))
        }
      } else {
        # Forest plot with coefficients (lm, continuous lmer)
        sel <- if (!is.null(input$plot_terms) && length(input$plot_terms) > 0) {
          input$plot_terms
        } else {
          all_terms
        }
        plot_df <- tidy_df[tidy_df$term %in% sel, , drop = FALSE]
        if (nrow(plot_df) > 0) {
          plot_df$est <- unname(as.numeric(plot_df$estimate))
          plot_df$lo <- unname(as.numeric(plot_df$conf.low))
          plot_df$hi <- unname(as.numeric(plot_df$conf.high))
          forest_p <- build_forest_plot(plot_df,
            title = paste0("Forest Plot: Coefficients (N = ", n_analytical, ")"),
            x_label = "Coefficient (95% CI)",
            ref_line = 0, log_scale = FALSE)
          plot_list <- c(plot_list, list(forest_p))
        }
      }

      # --- ROC curve (logistic only — always shown) ---
      if (mtype == "glm") {
        roc_p <- tryCatch({
          a <- calc_auc(fitted(mod), mod$y)
          rp <- roc_points(fitted(mod), mod$y)
          if (is.null(a)) NULL else {
            ggplot2::ggplot(rp, ggplot2::aes(x = fpr, y = tpr)) +
              ggplot2::geom_abline(intercept = 0, slope = 1,
                                   linetype = "dashed", color = "grey60") +
              ggplot2::geom_line(color = "#4e79a7", linewidth = 1) +
              ggplot2::coord_equal() +
              ggplot2::labs(
                title = paste0("ROC Curve"),
                subtitle = paste0("AUC = ", round(a$auc, 2),
                                  " (95% CI ", round(a$lo, 2), " to ", round(a$hi, 2), ")"),
                x = "False positive rate (1 - specificity)",
                y = "True positive rate (sensitivity)") +
              ggplot2::theme_minimal(base_size = 13) +
              ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                             plot.title.position = "plot")
          }
        }, error = function(e) NULL)
        if (!is.null(roc_p)) plot_list <- c(plot_list, list(roc_p))
      }

      # Compiled as one figure so Word/PDF/PNG keep curve and risk counts together.
      if (mtype == "cox") {
        spec <- km_plot_spec()
        if (!is.null(spec)) {
          km_p <- build_km_figure(spec$fit, spec$variable)
          plot_list <- c(plot_list, list(km_p))
        }
      }

      # --- Exposure vs outcome plots (lm/lmer scatter option) ---
      if (mtype %in% c("lm", "lmer") && !is.null(input$plot_type_lm) && input$plot_type_lm == "scatter") {
        sel <- input$plot_vars
        if (!is.null(sel) && length(sel) > 0) {
          outcome <- shared$model_result$repro_spec$outcome
          df <- shared$data
          if (!is.null(df) && !is.null(shared$var_types)) {
            df <- prepare_model_data(df, shared$var_types)
          }
          if (!is.null(df)) {
            scatter_plots <- lapply(sel, function(v) {
              vt <- shared$var_types
              is_cat <- (!is.null(vt) && v %in% vt$variable &&
                         vt$type[vt$variable == v] == "categorical") ||
                        is.factor(df[[v]]) || is.character(df[[v]])
              if (is_cat) {
                ggplot2::ggplot(df, ggplot2::aes(x = factor(.data[[v]]), y = .data[[outcome]])) +
                  ggplot2::geom_boxplot(fill = "#4e79a7", alpha = 0.5, outlier.size = 1) +
                  ggplot2::stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "#e15759") +
                  ggplot2::labs(title = paste0(outcome, " by ", v), x = v, y = outcome) +
                  ggplot2::theme_minimal(base_size = 12) +
                  ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 11))
              } else {
                ggplot2::ggplot(df, ggplot2::aes(x = .data[[v]], y = .data[[outcome]])) +
                  ggplot2::geom_point(alpha = 0.4, color = "#4e79a7", size = 1.5) +
                  ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#e15759", fill = "#e15759", alpha = 0.15) +
                  ggplot2::labs(title = paste0(outcome, " vs ", v), x = v, y = outcome) +
                  ggplot2::theme_minimal(base_size = 12) +
                  ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 11))
              }
            })
            plot_list <- c(plot_list, scatter_plots)
          }
        }
      }

      plot_list
    })

    # Stacked composite of all plots — for on-screen display and the
    # download/copy-plot buttons only (reports embed figures individually)
    current_plot <- reactive({
      plot_list <- lapply(current_plot_list(), qs_plot_caption)
      if (length(plot_list) == 0) return(NULL)
      if (length(plot_list) == 1) return(plot_list[[1]])
      tryCatch({
        install_if_needed("gridExtra")
        shared$pkgs_used <- union(shared$pkgs_used, "gridExtra")
        do.call(gridExtra::arrangeGrob, c(plot_list, ncol = 1))
      }, error = function(e) plot_list[[1]])
    })

    # Keep the output binding stable when the number of plots changes.
    plot_height <- function() {
      plots <- current_plot_list()
      if (!length(plots)) return(500)
      sum(vapply(plots,function(p) round(publication_plot_height(p) * 800 / 6),numeric(1)))
    }

    output$model_plot <- renderPlot({
      p <- tryCatch(current_plot(), error = function(e) {
        plot.new()
        text(0.5, 0.5, paste("Plot error:", conditionMessage(e)),
             cex = 1.1, col = "red")
        NULL
      })
      if (is.null(p)) return()
      if (inherits(p, "ggplot")) {
        p
      } else {
        # gridExtra gtable — must explicitly draw
        grid::grid.newpage()
        grid::grid.draw(p)
      }
    },height=plot_height)

    # Store plot info in shared for reports/LLM
    observe({
      mod <- model_fit()
      if (is.null(mod)) {
        shared$plots <- NULL
        return()
      }
      mtype <- shared$model_result$repro_spec$model_type

      # Build descriptions of what was plotted
      plot_descriptions <- list()

      # Forest plot description (all model types)
      is_exp <- is_exp_model(mtype, mixed_model_binary())
      sel <- input$plot_terms
      tidy_df <- model_tidy()
      # Fallback: use all non-intercept terms if checkboxes not yet available
      if ((is.null(sel) || length(sel) == 0) && !is.null(tidy_df)) {
        sel <- tidy_df$term[tidy_df$term != "(Intercept)"]
      }
      if (!is.null(sel) && length(sel) > 0 && !is.null(tidy_df)) {
        sub_df <- tidy_df[tidy_df$term %in% sel, , drop = FALSE]
        if (nrow(sub_df) > 0) {
          if (is_exp) {
            label <- exp_label_full(mtype)
            desc_items <- sapply(seq_len(nrow(sub_df)), function(i) {
              r <- sub_df[i, ]
              paste0(r$term, ": ", round(as.numeric(r$OR_HR), 2),
                     " [", round(as.numeric(r$ci_lower), 2), "-",
                     round(as.numeric(r$ci_upper), 2), "]",
                     ", p=", if (as.numeric(r$p.value) < 0.001) "<0.001"
                            else round(as.numeric(r$p.value), 3))
            })
          } else {
            label <- "Coefficients"
            desc_items <- sapply(seq_len(nrow(sub_df)), function(i) {
              r <- sub_df[i, ]
              paste0(r$term, ": ", round(as.numeric(r$estimate), 2),
                     " [", round(as.numeric(r$conf.low), 2), ", ",
                     round(as.numeric(r$conf.high), 2), "]",
                     ", p=", if (as.numeric(r$p.value) < 0.001) "<0.001"
                            else round(as.numeric(r$p.value), 3))
            })
          }
          plot_descriptions <- list(list(
            type = "forest_plot",
            title = paste("Forest Plot:", label),
            description = paste0("Forest plot showing ", label,
              " with 95% CIs for: ", paste(sel, collapse = ", "), "."),
            details = paste(desc_items, collapse = "; ")
          ))
        }
      }

      # ROC curve description (logistic) — order matches the plot list
      if (mtype == "glm" && !is.null(shared$model_auc)) {
        a <- shared$model_auc
        plot_descriptions <- c(plot_descriptions, list(list(
          type = "roc_curve",
          title = paste0("ROC Curve (AUC = ", round(a$auc, 3), ")"),
          description = paste0(
            "Receiver operating characteristic curve for the logistic model. ",
            "AUC = ", round(a$auc, 3), " (95% CI ", round(a$lo, 3), " to ",
            round(a$hi, 3), "); ", a$n_events, " events, ",
            a$n_nonevents, " non-events.")
        )))
      }

      # Use the same population and strata as the Kaplan-Meier graphic.
      if (mtype == "cox") {
        spec <- km_plot_spec()
        if (!is.null(spec)) {
          group_description <- if (nzchar(spec$variable))
            paste("stratified by", spec$variable) else "for all eligible observations"
          plot_descriptions <- c(plot_descriptions, list(list(
            type = "km_curve",
            title = "Unadjusted Kaplan-Meier Survival Curve",
            description = paste("Unadjusted Kaplan-Meier survival", group_description,
              "with the number at risk just before each tabulated time.")
          )))
        }
      }

      # Additional exposure vs outcome plots (lm/lmer scatter)
      if (mtype %in% c("lm", "lmer") && !is.null(input$plot_type_lm) && input$plot_type_lm == "scatter") {
        sel_vars <- input$plot_vars
        outcome <- shared$model_result$repro_spec$outcome
        if (!is.null(sel_vars) && length(sel_vars) > 0 && !is.null(outcome)) {
          vt <- shared$var_types
          if (length(sel_vars) > 1) {
            plot_descriptions <- c(plot_descriptions, list(list(
              type = "faceted_plot",
              title = paste("Outcome by Exposures:", paste(sel_vars, collapse = ", ")),
              description = paste0("Faceted plot showing ", outcome, " by ",
                length(sel_vars), " predictor variables: ", paste(sel_vars, collapse = ", "),
                ". Scatter plots for continuous; box plots for categorical.")
            )))
          } else {
            v <- sel_vars[1]
            is_cat <- (!is.null(vt) && v %in% vt$variable &&
                       vt$type[vt$variable == v] == "categorical")
            ptype <- if (is_cat) "box_plot" else "scatter_plot"
            pdesc <- if (is_cat) {
              paste0("Box plot of ", outcome, " by levels of ", v, " (categorical).")
            } else {
              paste0("Scatter plot of ", outcome, " vs ", v, " with regression line.")
            }
            plot_descriptions <- c(plot_descriptions, list(list(
              type = ptype, title = paste(outcome, if (is_cat) "by" else "vs", v),
              description = pdesc
            )))
          }
        }
      }

      shared$plots <- plot_descriptions
    })

    # Render one plot object to a base64 PNG data URI
    render_plot_b64 <- function(p, height = 500) {
      tryCatch({
        tmp <- tempfile(fileext = ".png")
        grDevices::png(tmp, width = 800, height = height, res = 120)
        # The Results tab supplies its numbered caption below the image.
        grid::grid.newpage()
        grid::grid.draw(qs_plot_caption(p, include_title = FALSE))
        grDevices::dev.off()
        raw <- readBin(tmp, "raw", file.info(tmp)$size)
        unlink(tmp)
        paste0("data:image/png;base64,", b64encode_raw(raw))
      }, error = function(e) {
        tryCatch(grDevices::dev.off(), error = function(e2) NULL)
        NULL
      })
    }

    # One image per figure — used by reports so no figure is taller than a
    # page (tall composites get sliced across PDF page boundaries)
    get_plot_base64_list <- function() {
      pl <- current_plot_list()
      if (length(pl) == 0) return(NULL)
      out <- lapply(pl, function(p) render_plot_b64(p, height = round(publication_plot_height(p) * 800 / 6)))
      out <- out[!vapply(out, is.null, logical(1))]
      if (length(out) == 0) NULL else out
    }

    output$vector_figure_choice <- renderUI({
      plots <- current_plot_list()
      if (!length(plots)) return(NULL)
      labels <- vapply(seq_along(plots), function(i) {
        title <- qs_plot_label(plots[[i]], "title")
        paste0(i, if (nzchar(title)) paste0(": ", title) else ": Figure")
      }, character(1))
      selectInput(ns("vector_figure"), "Figure to export:", setNames(seq_along(plots), labels))
    })
    observeEvent(input$download_vector, {
      plots <- current_plot_list()
      i <- suppressWarnings(as.integer(input$vector_figure))
      if (length(i) != 1L || is.na(i) || i < 1L || i > length(plots)) {
        showNotification("Fit a model and choose a figure first.", type = "warning")
        return()
      }
      bytes <- tryCatch(publication_vector_pdf(plots[[i]]), error = function(e) NULL)
      if (is.null(bytes)) {
        showNotification("The vector figure could not be exported.", type = "error")
        return()
      }
      session$sendCustomMessage("downloadPublicationPDF",
        list(data = b64encode_raw(bytes), filename = paste0("figure_", i, ".pdf")))
    })

    # Publication renders use the live plot objects and are made on demand.
    emit_raster <- function(action) {
      pl <- current_plot_list()
      i <- suppressWarnings(as.integer(input$vector_figure))
      if (!length(pl) || length(i) != 1L || is.na(i) || i < 1L || i > length(pl)) {
        showNotification("Fit a model and choose a figure first.", type = "warning")
        return()
      }
      tryCatch({
        bytes <- publication_png(pl[[i]])
        session$sendCustomMessage(action, list(data = paste0("data:image/png;base64,",
          b64encode_raw(bytes)), filename = paste0("figure_", i, "_600dpi.png")))
      }, error = function(e) showNotification("Could not render the 600 dpi figure.", type = "error"))
    }
    observeEvent(input$download_plot, emit_raster("downloadPlotPNG"))
    observeEvent(input$copy_plot, emit_raster("copyPlotToClipboard"))
    shared$publication_images <- function() {
      lapply(current_plot_list(), function(plot)
        structure(paste0("data:image/png;base64,",
                         b64encode_raw(publication_png(plot, include_title = FALSE))),
                  qs_title = qs_plot_label(plot, "title"),
                  qs_subtitle = qs_plot_label(plot, "subtitle")))
    }

    # Store per-figure base64 images for reports — re-generate once whenever
    # the plot list changes. (No invalidateLater here: a timer would re-render
    # the PNGs every tick for the rest of the session, burning CPU in WASM.)
    observe({
      pl <- tryCatch(current_plot_list(), error = function(e) NULL)
      if (is.null(pl) || length(pl) == 0) {
        shared$plot_base64_list <- NULL
        return()
      }
      shared$plot_base64_list <- tryCatch(get_plot_base64_list(),
                                          error = function(e) NULL)
    })
  })
}



# =============================================================================
# MODULE: Step 5 — Results & Export
# =============================================================================

# Saved analysis settings contain the model design, never the uploaded rows.
qs_repro_validate <- function(spec, data, depth = 0L) {
  if (!is.list(spec) || is.null(names(spec)) || anyDuplicated(names(spec)) || depth > 1L)
    stop("Invalid QuickStats model settings")
  if (length(spec[["restriction_rows"]]))
    stop("A row-indexed sample cannot be exported. Save the comparison recipe instead.")
  allowed <- c("model_type", "outcome", "predictors", "var_types", "event",
               "references", "time_var", "random_var", "cluster_var", "robust_se",
               "offset_var", "offset_unit", "population_group", "risk_exposure", "filters", "paired_spec", "restriction_rows")
  if (!all(names(spec) %in% allowed)) stop("Unrecognised field in model settings")
  scalar <- function(v, optional = FALSE) {
    if (is.null(v) && optional) return("")
    if (!is.character(v) || length(v) != 1L || is.na(v) || (!optional && !nzchar(v)))
      stop("Invalid model setting")
    v
  }
  vector <- function(v) {
    if (!length(v)) return(character())
    if (!is.character(v) || anyNA(v) || any(!nzchar(v))) stop("Invalid category or column selection")
    unname(v)
  }
  spec$model_type <- scalar(spec[["model_type"]])
  if (!spec$model_type %in% c("lm", "glm", "poisson", "negbin", "cox", "lmer", "riskratio"))
    stop("Unsupported model family")
  spec$outcome <- scalar(spec[["outcome"]])
  spec$predictors <- vector(spec[["predictors"]])
  if (!length(spec$predictors) || anyDuplicated(spec$predictors) || spec$outcome %in% spec$predictors)
    stop("Invalid predictor selection")
  for (nm in c("event", "time_var", "random_var", "cluster_var", "offset_var", "offset_unit", "population_group", "risk_exposure"))
    spec[[nm]] <- scalar(spec[[nm]], TRUE)
  cols <- c(spec$outcome, spec$predictors, spec$time_var, spec$random_var, spec$cluster_var,
            spec$offset_var, spec$population_group, spec$risk_exposure)
  if (!all(cols[nzchar(cols)] %in% names(data))) stop("The uploaded data do not contain all model columns")
  types <- spec[["var_types"]]
  if (!is.null(types)) {
    if (!is.data.frame(types) || !all(c("variable", "type") %in% names(types)) ||
        !is.character(types$variable) || !is.character(types$type) ||
        anyNA(types$variable) || anyNA(types$type) || anyDuplicated(types$variable))
      stop("Invalid variable types in settings")
    spec$var_types <- types[types$variable %in% names(data), c("variable", "type"), drop = FALSE]
  }
  refs <- spec[["references"]]
  if (!length(refs)) {
    spec$references <- setNames(character(), character())
  } else {
    if (is.null(names(refs)) || anyNA(names(refs)) || anyDuplicated(names(refs)) ||
        !all(names(refs) %in% spec$predictors)) stop("Invalid reference category selection")
    spec$references <- vapply(refs, scalar, character(1), optional = TRUE)
  }
  filter <- spec[["filters"]]
  if (length(filter)) {
    if (!is.list(filter) || !all(names(filter) %in% c("variable", "levels")) ||
        anyDuplicated(names(filter))) stop("Invalid eligibility filter")
    variable <- scalar(filter[["variable"]], TRUE)
    if (nzchar(variable) && !variable %in% names(data)) stop("Eligibility filter column is missing")
    spec$filters <- list(variable = variable, levels = vector(filter[["levels"]]))
  }
  robust <- spec[["robust_se"]]
  if (!is.null(robust) && (!is.logical(robust) || length(robust) != 1L || is.na(robust)))
    stop("Invalid standard error setting")
  spec$robust_se <- isTRUE(robust)
  if (!is.null(spec[["paired_spec"]]))
    spec$paired_spec <- qs_repro_validate(spec$paired_spec, data, depth + 1L)
  spec
}

qs_repro_settings <- function(spec, data) {
  spec <- qs_repro_validate(spec, data)
  # Force references to a JSON object and selected levels/predictors to arrays.
  pack <- function(s) {
    s$references <- as.list(s$references)
    s$predictors <- unname(as.list(s$predictors))
    if (length(s$filters)) s$filters$levels <- unname(as.list(s$filters$levels))
    if (!is.null(s$paired_spec)) s$paired_spec <- pack(s$paired_spec)
    s
  }
  jsonlite::toJSON(list(schema = "quickstats-model", version = 1L, model = pack(spec)),
                   auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA)
}

qs_repro_read <- function(json, data) {
  x <- jsonlite::fromJSON(json, simplifyVector = TRUE)
  if (!is.list(x) || !identical(x[["schema"]], "quickstats-model") ||
      !identical(x[["version"]], 1L))
    stop("Choose a version 1 QuickStats model settings file")
  qs_repro_validate(x[["model"]], data)
}

qs_repro_script <- function(spec, data, helpers, expected = NULL, package_versions = character()) {
  spec <- qs_repro_validate(spec, data)
  root <- environment(qs_repro_script)
  pending <- unique(c("safe_read_data", "qs_repro_validate", "qs_fit_spec", "qs_tidy_fit",
                      "n_obs_used", if (!is.null(spec$paired_spec)) "qs_fit_paired",
                      if (spec$model_type == "riskratio") "qs_binary_risks", helpers))
  seen <- character()
  body <- character()
  while (length(pending)) {
    nm <- pending[[1]]
    pending <- pending[-1L]
    if (nm %in% c(seen, "install_if_needed")) next
    if (!exists(nm, envir = root, inherits = FALSE))
      stop("This analysis uses an unsupported replay helper: ", nm)
    f <- get(nm, envir = root, inherits = FALSE)
    if (!is.function(f) || !identical(environment(f), root))
      stop("This analysis uses an unsupported replay helper: ", nm)
    seen <- c(seen, nm)
    symbols <- intersect(all.names(base::body(f), unique = TRUE), ls(root, all.names = TRUE))
    deps <- symbols[vapply(symbols, function(x) {
      y <- get(x, envir = root, inherits = FALSE)
      is.function(y) && identical(environment(y), root)
    }, logical(1))]
    pending <- unique(c(pending, setdiff(deps, seen)))
    body <- c(body, paste0(nm, " <- ", paste(deparse(f, width.cutoff = 500L), collapse = "\n")), "")
  }
  dump <- function(x) paste(capture.output(dput(x, control = c("keepNA", "keepInteger", "niceNames",
                                                             "showAttributes"))), collapse = "\n")
  c("# QuickStats model replay. No participant-level data are included.",
    "# Usage: Rscript quickstats-analysis.R path/to/original-data.csv",
    "# The script uses your original data locally and writes quickstats-estimates.csv.",
    paste0("# R and packages at export: ", paste(c(R.version.string, package_versions), collapse = "; ")),
    "", body,
    "install_if_needed <- function(pkg) {",
    "  if (!requireNamespace(pkg, quietly = TRUE)) stop('Install the R package before running: ', pkg)",
    "}",
    paste0("spec <- ", dump(spec)), paste0("expected <- ", dump(expected)),
    "args <- commandArgs(trailingOnly = TRUE)",
    "if (length(args) != 1L) stop('Supply the path to the original analysis data file.')",
    "loaded <- safe_read_data(args[1], basename(args[1]))",
    "if (!is.null(loaded$error)) stop(loaded$error)",
    "spec <- qs_repro_validate(spec, loaded$data)",
    if (is.null(spec$paired_spec)) "analysis <- qs_fit_spec(loaded$data, spec)" else
      "analysis <- qs_fit_paired(loaded$data, spec, spec$paired_spec)$left",
    "if (is.null(analysis$fit)) stop('Could not replay the saved model.')",
    "estimates <- qs_tidy_fit(analysis, spec$model_type)",
    "if (!is.data.frame(estimates)) stop('The replay did not return a result table.')",
    "if (!is.null(expected)) {",
    "  same <- isTRUE(all.equal(expected$tidy, estimates, tolerance = 1e-8, check.attributes = FALSE))",
    "  if (!same || !identical(as.integer(expected$n), as.integer(n_obs_used(analysis$fit))))",
    "    stop('Replay differs from the original fit. Check input data and R package versions.')",
    "}",
    "cat('Analysed N:', n_obs_used(analysis$fit), '\\n')",
    "write.csv(estimates, 'quickstats-estimates.csv', row.names = FALSE)",
    if (spec$model_type == "riskratio") c(
      "risks <- qs_binary_risks(analysis$fit, analysis$df, spec$risk_exposure, analysis$cluster)",
      "if (!is.null(expected$binary_risks) &&",
      "    !isTRUE(all.equal(expected$binary_risks, risks, tolerance = 1e-8, check.attributes = FALSE)))",
      "  stop('Replay differs from the original adjusted-risk analysis.')",
      "for (nm in intersect(c('observed','adjusted','contrasts'), names(risks)))",
      "  if (is.data.frame(risks[[nm]]) && nrow(risks[[nm]]))",
      "    write.csv(risks[[nm]], paste0('quickstats-risks-', nm, '.csv'), row.names = FALSE)",
      "if (length(risks$warning)) warning(paste(risks$warning, collapse = '; '))"
    ))
}


results_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(12,
        div(class = "card",
          div(class = "card-header",
            h4("Results Summary"),
            p(class = "text-muted small",
              "All analysis was performed in your browser. No data was uploaded to any server.")
          ),
          div(class = "card-body",
            tabsetPanel(
              selected = "Table 1",
              tabPanel("Reproduce model",
                h5("Save or rerun this model"),
                p("Files do not include uploaded rows. Settings include variable names and selected categories. The script includes the fitted coefficient table to verify replay against the original analysis."),
                actionButton(ns("repro_download_script"), "Download reproducible R code"),
                actionButton(ns("repro_download_settings"), "Download model settings"),
                hr(),
                fileInput(ns("repro_settings_file"), "Restore model settings",
                          accept = c(".json", "application/json")),
                p("First load the original data, then select a saved settings file. Review the restored model choices and click Fit Model.")
              ),
              tabPanel("Table 1",
                uiOutput(ns("show_table1"))
              ),
              tabPanel("Regression",
                uiOutput(ns("show_regression"))
              ),
              tabPanel("Plots",
                uiOutput(ns("show_plots"))
              ),
              tabPanel("Export",
                h5("Download Report"),
                p("Download a report containing all your results, including a statistical methods summary."),
                div(style = "display: flex; gap: 10px; flex-wrap: wrap;",
                  actionButton(ns("download_pdf"), "Download as PDF",
                               class = "btn-primary"),
                  actionButton(ns("download_txt"), "Download as Text",
                               class = "btn-outline-primary"),
                  actionButton(ns("download_word"), "Download editable Word (.docx)",
                               class = "btn-outline-primary"),
                  actionButton(ns("download_model_csv"), "Download regression CSV", class="btn-outline-primary"),
                  actionButton(ns("download_table_csv"), "Download Table 1 CSV", class="btn-outline-primary")
                )
              )
            )
          )
        )
      )
    )
  )
}

results_server <- function(id, shared) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    active_repro <- function() {
      res <- shared$model_result
      if (is.null(res$repro_spec) || is.null(shared$data))
        stop("Fit a model before exporting its settings or code")
      qs_repro_validate(res$repro_spec, shared$data)
    }

    repro_error <- function(e) showNotification(conditionMessage(e), type = "error", duration = 10)
    observeEvent(input$repro_download_settings, {
      tryCatch({
        spec <- active_repro()
        session$sendCustomMessage("downloadTextFile", list(
          filename = "quickstats-model-settings.json",
          content = as.character(qs_repro_settings(spec, shared$data))
        ))
      }, error = repro_error)
    })

    observeEvent(input$repro_download_script, {
      tryCatch({
        spec <- active_repro()
        res <- shared$model_result
        versions <- vapply(intersect(c("broom", "sandwich", "lmtest", "MASS", "survival",
                                     "nlme", "lme4", "readxl", "haven"), loadedNamespaces()),
                           function(name) paste(name, as.character(utils::packageVersion(name))),
                           character(1))
        expected <- list(n = n_obs_used(res$fit), tidy = res$tidy, binary_risks = res$binary_risks)
        lines <- qs_repro_script(spec, shared$data, character(), expected, versions)
        session$sendCustomMessage("downloadTextFile", list(
          filename = "quickstats-analysis.R", content = paste0(paste(lines, collapse = "\n"), "\n")
        ))
      }, error = repro_error)
    })

    observeEvent(input$repro_settings_file, {
      tryCatch({
        if (is.null(shared$data)) stop("Load the original data before restoring model settings")
        file <- input$repro_settings_file
        if (!isTRUE(file$size <= 1024^2)) stop("Settings file is too large")
        spec <- qs_repro_read(paste(readLines(file$datapath, encoding = "UTF-8", warn = FALSE),
                                    collapse = "\n"), shared$data)
        shared$restore_spec <- spec
        showNotification("Model settings loaded. Go to Regression Model to review and fit.",
                         type = "message")
      }, error = repro_error)
    })

    output$show_table1 <- renderUI({
      # Show the exact same table HTML that was generated in Step 3
      html <- shared$table1_html
      if (!is.null(html) && nchar(html) > 0) return(tagList(HTML(html), qs_binary_risks_html(shared$model_result$binary_risks)))
      # Fallback: render from data frame
      tbl <- shared$table1
      if (is.null(tbl)) return(p(class = "text-muted", "No Table 1 generated yet. Go to Step 3."))
      if (is.data.frame(tbl)) {
        n_total <- if (!is.null(shared$data)) nrow(shared$data) else "?"
        HTML(df_to_html_table(tbl, title = paste0("Table 1. Characteristics of participants (N = ", n_total, ")")))
      } else {
        HTML(paste("<pre>", paste(capture.output(print(tbl)), collapse = "\n"), "</pre>"))
      }
    })

    output$show_plots <- renderUI({
      b64_list <- shared$plot_base64_list
      plots_desc <- shared$plots

      has_plots <- !is.null(b64_list) && length(b64_list) > 0

      if (!has_plots) {
        return(p(class = "text-muted", "No plots generated yet. Go to Step 4 > Plots tab or Diagnostics tab."))
      }

      items <- list()
      fig_num <- 0

      # Model plots — one figure per image, captioned by position
      if (!is.null(b64_list) && length(b64_list) > 0) {
        for (i in seq_along(b64_list)) {
          fig_num <- fig_num + 1
          pd <- if (!is.null(plots_desc) && length(plots_desc) >= i) plots_desc[[i]] else NULL
          plot_title <- if (!is.null(pd) && !is.null(pd$title)) pd$title else "Model plot"
          items <- c(items, list(
            tags$img(src = b64_list[[i]],
                     style = "max-width:100%; height:auto; border:1px solid #ddd; margin-bottom:10px;"),
            h5(paste0("Figure ", fig_num, ": ", plot_title)),
            if (!is.null(pd) && !is.null(pd$description))
              p(style = "color:#666; font-size:0.9em;", pd$description),
            hr()
          ))
        }
      }

      tagList(items)
    })

    output$show_regression <- renderUI({
      res <- shared$model_result
      if (is.null(res)) return(p(class = "text-muted", "No model fitted yet. Go to Step 4."))
      HTML(qs_regression_table_html(res))
    })

    # --- Analysis manifest builder ---
    build_analysis_manifest <- function() {
      manifest <- list()

      # Data summary
      if (!is.null(shared$data)) {
        df <- shared$data
        manifest$data <- list(
          n_rows = nrow(df),
          n_cols = ncol(df),
          n_missing = sum(is.na(df)),
          pct_missing = round(100 * sum(is.na(df)) / (nrow(df) * ncol(df)), 1),
          variables = names(df)
        )
        if (!is.null(shared$var_types)) {
          vt <- shared$var_types
          manifest$data$n_numeric <- sum(vt$type == "numeric")
          manifest$data$n_categorical <- sum(vt$type == "categorical")
          manifest$data$var_types <- paste(
            apply(vt, 1, function(r) paste0(r["variable"], " [", r["type"], "]")),
            collapse = ", "
          )
        }
      }

      # Table 1 — extract as formatted text for LLM consumption
      if (!is.null(shared$table1) && is.data.frame(shared$table1)) {
        t1_df <- shared$table1
        col_widths <- sapply(names(t1_df), function(cn) {
          max(nchar(cn), max(nchar(as.character(t1_df[[cn]])), na.rm = TRUE), na.rm = TRUE)
        })
        header <- paste(mapply(function(nm, w) formatC(nm, width = w, flag = "-"),
                               names(t1_df), col_widths), collapse = " | ")
        sep_line <- paste(sapply(col_widths, function(w) paste(rep("-", w), collapse = "")),
                          collapse = "-+-")
        rows <- apply(t1_df, 1, function(row) {
          paste(mapply(function(val, w) formatC(as.character(val), width = w, flag = "-"),
                       row, col_widths), collapse = " | ")
        })
        manifest$table1 <- paste(c(header, sep_line, rows), collapse = "\n")
      }

      # Regression model
      if (!is.null(shared$model_result)) {
        res <- shared$model_result
        model_label <- switch(res$type,
          "lm" = "Linear regression (OLS)",
          "glm" = "Logistic regression (binomial, logit link)",
          "riskratio" = "Modified-Poisson regression with robust inference",
          "poisson" = "Poisson regression (log link)",
          "negbin" = "Negative binomial regression (log link)",
          "cox" = "Cox proportional hazards regression",
          "lmer" = "Linear mixed-effects model (REML)",
          res$type)
        tidy_df <- res$tidy
        coef_table <- paste(capture.output(print(
          data.frame(
            Term = tidy_df$term,
            Estimate = round(tidy_df$estimate, 4),
            SE = round(tidy_df$std.error, 4),
            Statistic = round(tidy_df$statistic, 3),
            P = ifelse(tidy_df$p.value < 0.001, "<0.001", round(tidy_df$p.value, 4)),
            CI_low = if ("conf.low" %in% names(tidy_df)) round(tidy_df$conf.low, 4) else NA,
            CI_high = if ("conf.high" %in% names(tidy_df)) round(tidy_df$conf.high, 4) else NA,
            stringsAsFactors = FALSE
          ), row.names = FALSE
        )), collapse = "\n")

        # Add OR/HR if logistic or Cox
        or_hr_text <- ""
        if (is_exp_model(res$type) && "OR_HR" %in% names(tidy_df)) {
          or_hr_text <- paste(capture.output(print(
            data.frame(
              Term = tidy_df$term,
              OR_HR = round(tidy_df$OR_HR, 3),
              CI_low = round(tidy_df$ci_lower, 3),
              CI_high = round(tidy_df$ci_upper, 3),
              stringsAsFactors = FALSE
            ), row.names = FALSE
          )), collapse = "\n")
        }

        # Model fit statistics
        fit_stats <- ""
        if (!is.null(res$fit)) {
          tryCatch({
            gl <- broom::glance(res$fit)
            stat_parts <- c()
            if ("r.squared" %in% names(gl)) stat_parts <- c(stat_parts, paste0("R-squared = ", round(gl$r.squared, 4)))
            if ("adj.r.squared" %in% names(gl)) stat_parts <- c(stat_parts, paste0("Adj. R-squared = ", round(gl$adj.r.squared, 4)))
            if ("AIC" %in% names(gl)) stat_parts <- c(stat_parts, paste0("AIC = ", round(gl$AIC, 1)))
            if ("BIC" %in% names(gl)) stat_parts <- c(stat_parts, paste0("BIC = ", round(gl$BIC, 1)))
            stat_parts <- c(stat_parts,paste0("N = ", n_obs_used(res$fit)))
            if ("concordance" %in% names(gl)) stat_parts <- c(stat_parts, paste0("Concordance = ", round(gl$concordance, 3)))
            fit_stats <- paste(stat_parts, collapse = "; ")
          }, error = function(e) NULL)
        }

        manifest$model <- list(
          type = model_label,
          formula = if (!is.null(res$fit)) deparse(formula(res$fit)) else "Not captured",
          coefficients = coef_table,
          or_hr = or_hr_text,
          fit_stats = fit_stats
        )
      }

      # Plots (from Plots tab)
      if (!is.null(shared$plots) && length(shared$plots) > 0) {
        manifest$plots <- shared$plots
      }

      # Diagnostics plot (forest plot from Diagnostics tab)
      if (!is.null(shared$diagnostics_plot)) {
        manifest$diagnostics_plot <- shared$diagnostics_plot
      }

      # Software — report only packages actually used in this analysis
      pkg_ver_list <- c()
      for (pkg in get_used_packages()) {
        ver <- tryCatch(as.character(packageVersion(pkg)), error = function(e) NULL)
        if (!is.null(ver)) {
          pkg_ver_list <- c(pkg_ver_list, paste0(pkg, " v", ver))
        } else {
          pkg_ver_list <- c(pkg_ver_list, pkg)
        }
      }
      manifest$software <- list(
        r_version = R.version.string,
        packages = paste(pkg_ver_list, collapse = ", "),
        platform = "WebR (R compiled to WebAssembly, running in-browser)"
      )

      manifest
    }

    # Display the manifest
    output$analysis_manifest_display <- renderUI({
      manifest <- build_analysis_manifest()
      items <- list()

      if (!is.null(manifest$data)) {
        items <- c(items, list(
          p(strong("Data:"), manifest$data$n_rows, "observations,",
            manifest$data$n_cols, "variables.",
            manifest$data$n_numeric, "numeric,",
            manifest$data$n_categorical, "categorical.",
            manifest$data$n_missing, "missing values",
            paste0("(", manifest$data$pct_missing, "%)."))
        ))
      }

      if (!is.null(manifest$table1)) {
        items <- c(items, list(
          p(strong("Table 1:"), "Descriptive statistics generated in QuickStats.")
        ))
      }

      if (!is.null(manifest$model)) {
        items <- c(items, list(
          p(strong("Model:"), manifest$model$type),
          p(strong("Formula:"), tags$code(manifest$model$formula))
        ))
      }

      if (!is.null(manifest$plots) && length(manifest$plots) > 0) {
        plot_types <- sapply(manifest$plots, function(pd) pd$type)
        items <- c(items, list(
          p(strong("Plots:"), length(manifest$plots), "figure(s) generated —",
            paste(unique(plot_types), collapse = ", "))
        ))
      }

      if (!is.null(manifest$diagnostics_plot)) {
        items <- c(items, list(
          p(strong("Diagnostics plot:"), manifest$diagnostics_plot$title)
        ))
      }

      items <- c(items, list(
        p(strong("Software:"), manifest$software$r_version,
          "via", manifest$software$platform)
      ))

      if (length(items) == 1) {
        return(p(class = "text-muted", "Run some analyses first (Steps 3-4) to populate the manifest."))
      }

      tagList(items)
    })

    # Generate the LLM prompt
    observeEvent(input$generate_prompt, {
      manifest <- build_analysis_manifest()

      # Get study info from form
      design <- input$study_design
      if (design == "Other" && nchar(trimws(input$study_design_other)) > 0) {
        design <- trimws(input$study_design_other)
      }
      setting <- trimws(input$study_setting)
      participants <- trimws(input$participants)
      timepoints <- trimws(input$timepoints)
      outcome_defs <- trimws(input$outcome_defs)

      # Build prompt
      prompt_lines <- c(
        "# TASK: Draft Methods and Results Sections for a Peer-Reviewed Publication",
        "",
        "## MANDATORY INSTRUCTIONS",
        "",
        "- Use ONLY the information provided below.",
        "- Do NOT invent, infer, assume, or embellish any methods, results, study characteristics, or interpretations.",
        "- Do NOT introduce statistical methods, analyses, covariates, or outcomes that are not explicitly listed.",
        "- Do NOT report values, sample sizes, p-values, confidence intervals, or effect estimates that are not present in the supplied results.",
        "- If required information is missing, state this explicitly (e.g. 'The study setting was not specified').",
        "- Do not add causal language unless explicitly appropriate for the stated study design.",
        "- Do not include a discussion or interpretation of findings beyond factual reporting.",
        "- Write in a neutral, precise style appropriate for submission to a peer-reviewed journal.",
        "",
        "---",
        "",
        "## SECTION 1: USER-PROVIDED STUDY INFORMATION",
        "",
        paste0("### Study Design: ", if (nchar(design) > 0) design else "[Not specified]"),
        "",
        paste0("### Study Setting: ", if (nchar(setting) > 0) setting else "[Not specified]"),
        "",
        paste0("### Participants: ", if (nchar(participants) > 0) participants else "[Not specified]"),
        "",
        paste0("### Timepoint Definitions: ", if (nchar(timepoints) > 0) timepoints else "[Not specified]"),
        "",
        paste0("### Outcome Definitions: ", if (nchar(outcome_defs) > 0) outcome_defs else "[Not specified]"),
        "",
        "---",
        "",
        "## SECTION 2: ANALYSIS MANIFEST (auto-captured from app)",
        ""
      )

      # Data summary
      if (!is.null(manifest$data)) {
        prompt_lines <- c(prompt_lines,
          "### Data Summary",
          paste0("- Sample size: ", manifest$data$n_rows, " observations"),
          paste0("- Variables: ", manifest$data$n_cols,
                 " (", manifest$data$n_numeric, " numeric, ",
                 manifest$data$n_categorical, " categorical)"),
          paste0("- Missing values: ", manifest$data$n_missing,
                 " (", manifest$data$pct_missing, "% of all cells)"),
          paste0("- Variable classifications: ", manifest$data$var_types),
          "")
      }

      # Table 1
      if (!is.null(manifest$table1)) {
        prompt_lines <- c(prompt_lines,
          "### Table 1: Descriptive Statistics",
          "```",
          manifest$table1,
          "```",
          "")
      }

      # Model
      if (!is.null(manifest$model)) {
        prompt_lines <- c(prompt_lines,
          "### Statistical Model",
          paste0("- Type: ", manifest$model$type),
          paste0("- Formula: ", manifest$model$formula),
          "",
          "### Model Coefficients",
          "```",
          manifest$model$coefficients,
          "```",
          "")

        if (nchar(manifest$model$or_hr) > 0) {
          label <- if (grepl("ogistic", manifest$model$type)) "Odds Ratios" else "Hazard Ratios"
          prompt_lines <- c(prompt_lines,
            paste0("### ", label, " (exponentiated)"),
            "```",
            manifest$model$or_hr,
            "```",
            "")
        }

        if (nchar(manifest$model$fit_stats) > 0) {
          prompt_lines <- c(prompt_lines,
            "### Model Fit Statistics",
            paste0("- ", manifest$model$fit_stats),
            "")
        }
      }

      # Plots / Figures
      fig_num <- 0
      if (!is.null(manifest$plots) && length(manifest$plots) > 0) {
        if (fig_num == 0) {
          prompt_lines <- c(prompt_lines, "### Figures Generated", "")
        }
        for (i in seq_along(manifest$plots)) {
          fig_num <- fig_num + 1
          pd <- manifest$plots[[i]]
          prompt_lines <- c(prompt_lines,
            paste0("**Figure ", fig_num, ": ", pd$title, "**"),
            paste0("- Type: ", pd$type),
            paste0("- Description: ", pd$description))
          if (!is.null(pd$details) && nchar(pd$details) > 0) {
            prompt_lines <- c(prompt_lines,
              paste0("- Key values: ", pd$details))
          }
          prompt_lines <- c(prompt_lines, "")
        }
      }

      # Diagnostics plot (forest plot)
      if (!is.null(manifest$diagnostics_plot)) {
        if (fig_num == 0) {
          prompt_lines <- c(prompt_lines, "### Figures Generated", "")
        }
        fig_num <- fig_num + 1
        pd <- manifest$diagnostics_plot
        prompt_lines <- c(prompt_lines,
          paste0("**Figure ", fig_num, ": ", pd$title, "**"),
          paste0("- Type: ", pd$type),
          paste0("- Description: ", pd$description))
        if (!is.null(pd$details) && nchar(pd$details) > 0) {
          prompt_lines <- c(prompt_lines,
            paste0("- Key values: ", pd$details))
        }
        prompt_lines <- c(prompt_lines, "")
      }

      # Software
      prompt_lines <- c(prompt_lines,
        "### Software",
        paste0("- ", manifest$software$r_version),
        paste0("- Packages: ", manifest$software$packages),
        paste0("- Platform: ", manifest$software$platform),
        "",
        "---",
        "",
        "## REQUESTED OUTPUT",
        "",
        "Please generate the following sections. ALL tables must be **journal-ready**:",
        "formatted for direct inclusion in a peer-reviewed manuscript, with proper",
        "headers, footnotes, units, and formatting conventions (e.g. mean (SD),",
        "n (%), OR [95% CI]).",
        "",
        "### 1. Methods Section",
        "   - Study design and setting",
        "   - Participants and eligibility criteria",
        "   - Outcome definitions",
        "   - Statistical analysis methods (matching exactly what was performed)",
        "   - Software and reproducibility statement",
        "",
        "### 2. Results Section",
        "   - Participant flow and sample characteristics",
        "   - Primary and secondary outcome results",
        "   - In-text references to tables and figures (e.g. 'Table 1', 'Table 2', 'Figure 1')",
        "   - Effect estimates with confidence intervals and p-values reported in-text",
        "   - Reference any generated figures with appropriate captions (see 'Figures Generated' above)",
        "",
        "### 3. Table 1 — Baseline Characteristics",
        "Generate a **journal-ready Table 1** from the descriptive statistics above.",
        "   - Title: 'Table 1. Baseline characteristics of study participants'",
        "   - Format continuous variables as: mean (SD) or median [IQR] as appropriate",
        "   - Format categorical variables as: n (%)",
        "   - Include column headers for each group (if stratified) and overall",
        "   - Add a footnote row listing statistical tests used (e.g. t-test, chi-squared, Fisher's exact)",
        "   - Use the exact variable names and values from the supplied data — do NOT invent additional variables",
        "",
        "### 4. Table 2 — Regression Results",
        "Generate a **journal-ready Table 2** from the model coefficients above.",
        "   - Title: 'Table 2. Association between [exposure] and [outcome]'",
        "     (fill in exposure/outcome from the model formula)",
        "   - For linear regression: report beta coefficients (95% CI), p-values",
        "   - For logistic regression: report odds ratios (95% CI), p-values",
        "   - For Cox regression: report hazard ratios (95% CI), p-values",
        "   - For mixed models: report fixed-effect estimates (95% CI), p-values, and random-effect variance components",
        "   - Include intercept/reference categories as appropriate",
        "   - Add a footnote row with: model type, sample size, R-squared or C-statistic (if available),",
        "     and any notes about robust standard errors or clustering",
        "   - Use the exact terms and values from the supplied coefficients — do NOT invent additional results",
        "",
        "### 5. Figure Captions",
        "For each figure listed in the 'Figures Generated' section above,",
        "provide a journal-ready figure caption including:",
        "   - Figure number (e.g. 'Figure 1.')",
        "   - A descriptive title",
        "   - Explanation of what is shown (axes, error bars, reference lines)",
        "   - Any abbreviations used",
        "   - Use ONLY figures that were actually generated — do NOT invent additional figures",
        "",
        "Write for a general medical/scientific journal audience (e.g. BMJ, JAMA style).",
        "Tables should be formatted in plain text with clear column alignment,",
        "ready to be pasted into a manuscript or converted to a formatted table."
      )

      prompt_text <- paste(prompt_lines, collapse = "\n")
      session$sendCustomMessage("updateReportText",
        list(id = ns("prompt_text"), text = prompt_text))
      showNotification("LLM prompt generated. Copy and paste into your preferred LLM.",
                       type = "message")
    })

    # Copy prompt to clipboard
    observeEvent(input$copy_prompt, {
      session$sendCustomMessage("copyTextareaToClipboard", ns("prompt_text"))
    })

    # --- HTML report for PDF export ---
    # Determine which R packages were actually used in the current analysis
    get_used_packages <- function() {
      # Start with packages recorded at their call sites
      used_pkgs <- union(c("htmltools"), shared$pkgs_used)
      # Infer additional packages from shared state
      if (!is.null(shared$plots) && length(shared$plots) > 0) used_pkgs <- c(used_pkgs, "ggplot2")
      if (!is.null(shared$diagnostics_plot)) used_pkgs <- c(used_pkgs, "ggplot2")
      if (!is.null(shared$file_ext) && shared$file_ext %in% c("xlsx", "xls")) used_pkgs <- c(used_pkgs, "readxl")
      if (!is.null(shared$file_ext) && shared$file_ext %in% c("dta", "sav", "sas7bdat")) used_pkgs <- c(used_pkgs, "haven")
      if (!is.null(shared$model_result)) {
        mt <- shared$model_result$type
        # stats provides lm(), glm(), AIC(), BIC() — always used when a model is fitted
        used_pkgs <- c(used_pkgs, "stats")
        if (mt == "cox") used_pkgs <- c(used_pkgs, "survival")
        if (mt == "negbin") used_pkgs <- c(used_pkgs, "MASS")
        if (mt == "lmer") {
          if (isTRUE(shared$model_result$is_binary_mixed)) {
            used_pkgs <- c(used_pkgs, "lme4")
          } else {
            used_pkgs <- c(used_pkgs, "nlme")
          }
        }
        if (isTRUE(shared$model_result$used_robust_se)) {
          used_pkgs <- c(used_pkgs, "sandwich", "lmtest")
        }
      }
      unique(used_pkgs)
    }

    # Generate a statistical methods summary paragraph
    build_methods_summary <- function() {
      parts <- c()

      # Data description
      if (!is.null(shared$data)) {
        df <- shared$data
        n_obs <- nrow(df)
        n_vars <- ncol(df)
        n_miss <- sum(is.na(df))
        parts <- c(parts, paste0(
          "The input dataset comprised ", n_obs, " observations across ",
          n_vars, " variables", if (n_miss > 0) paste0(
            " (", n_miss, " missing values, ",
            round(100 * n_miss / (n_obs * n_vars), 1), "% of all cells)") else "",
          "."))
      }

      # Descriptive statistics
      if (!is.null(shared$table1)) {
        parts <- c(parts,
          "Descriptive statistics were summarised using frequencies and percentages for categorical variables and means (standard deviations) or medians (interquartile ranges) for continuous variables, as appropriate.")
      }

      # Regression model
      if (!is.null(shared$model_result)) {
        res <- shared$model_result
        n_model <- tryCatch(n_obs_used(res$fit), error = function(e) NULL)
        is_binary_mixed <- isTRUE(res$is_binary_mixed)
        model_desc <- switch(res$type,
          "lm" = "Multivariable linear regression was used to estimate regression coefficients with 95% confidence intervals.",
          "glm" = "Multivariable logistic regression was used to estimate odds ratios (ORs) with 95% confidence intervals.",
          "poisson" = "Multivariable Poisson regression was used to estimate incidence rate ratios (IRRs) with 95% confidence intervals.",
          "riskratio" = "Modified-Poisson regression with robust standard errors estimated risk ratios and 95% confidence intervals for the binary outcome.",
          "negbin" = "Multivariable negative binomial regression was used to estimate incidence rate ratios (IRRs) with 95% confidence intervals, allowing for overdispersion.",
          "cox" = "Cox proportional hazards regression was used to estimate hazard ratios (HRs) with 95% confidence intervals.",
          "lmer" = if (is_binary_mixed) {
            "A mixed-effects logistic regression model (generalised linear mixed model with a logit link) was fitted to estimate odds ratios (ORs) with 95% confidence intervals, accounting for clustering using random intercepts."
          } else {
            "A linear mixed-effects model was fitted to estimate regression coefficients with 95% confidence intervals, accounting for clustering using random intercepts."
          },
          "")
        parts <- c(parts, model_desc)

        pinfo <- res$population
        spec <- res$repro_spec
        if (!is.null(pinfo)) parts <- c(parts,sprintf(
          "Of %d input rows, %d met the eligibility rules; %d eligible rows were incomplete for this model, and %d were analysed.",
          pinfo$n_input,pinfo$n_eligible,pinfo$n_eligible-pinfo$n_complete,pinfo$n_used))
        if (length(spec$event) && nzchar(spec$event))
          parts <- c(parts,paste0("The event was coded as ",spec$event,"."))
        if (res$type %in% c("poisson","negbin") && length(spec$offset_var) && nzchar(spec$offset_var))
          parts <- c(parts,paste0("Log exposure time (",spec$offset_var,", ",spec$offset_unit,") was included as an offset."))
        if (isTRUE(res$used_robust_se) && isTRUE(spec$robust_se) &&
            length(spec$cluster_var) && nzchar(spec$cluster_var))
          parts <- c(parts,paste0("Inference used cluster-robust standard errors by ",spec$cluster_var,"."))
        if (!is.null(res$binary_risks))
          parts <- c(parts,"Adjusted absolute risks were standardised to the analysed sample using a separate logistic model.")

        # AIC/BIC
        tryCatch({
          aic_val <- tryCatch(round(AIC(res$fit), 1), error = function(e) NULL)
          bic_val <- tryCatch(round(BIC(res$fit), 1), error = function(e) NULL)
          fit_parts <- c()
          if (!is.null(aic_val) && is.finite(aic_val)) fit_parts <- c(fit_parts, paste0("AIC = ", aic_val))
          if (!is.null(bic_val) && is.finite(bic_val)) fit_parts <- c(fit_parts, paste0("BIC = ", bic_val))
          if (length(fit_parts) > 0) {
            parts <- c(parts, paste0("Model fit indices: ", paste(fit_parts, collapse = ", "), "."))
          }
        }, error = function(e) NULL)
      }

      # Software — report only packages actually used in this analysis
      pkg_versions <- c()
      for (pkg in get_used_packages()) {
        if (requireNamespace(pkg, quietly = TRUE)) {
          ver <- tryCatch(as.character(packageVersion(pkg)), error = function(e) NULL)
          if (!is.null(ver)) pkg_versions <- c(pkg_versions, paste0(pkg, " v", ver))
        }
      }
      software_text <- paste0(
        "All analyses were conducted in R (", R.version.string, ") running in the browser via WebR")
      if (length(pkg_versions) > 0) {
        software_text <- paste0(software_text, ", using the following packages: ",
                                paste(pkg_versions, collapse = ", "))
      }
      software_text <- paste0(software_text, ".")
      parts <- c(parts, software_text)

      paste(parts, collapse = " ")
    }

    figure_contents <- function(img, pd) {
      title <- qs_plot_label(img, "title")
      if (!nzchar(title)) title <- if (!is.null(pd$title)) pd$title else "Model plot"
      subtitle <- qs_plot_label(img, "subtitle")
      notes <- c(subtitle, pd$description)
      list(title = title, caption = paste(notes[nzchar(notes)], collapse = ". "))
    }

    generate_html_report <- function(include_figures = TRUE, publication_figures = NULL) {
      # Table 1's rendered HTML already includes its title and footnote.
      table1_html <- ""
      if (!is.null(shared$table1_html) && nchar(shared$table1_html) > 0) {
        table1_html <- shared$table1_html
      } else if (!is.null(shared$table1)) {
        # Fallback: rebuild from data frame
        n_t1 <- if (!is.null(shared$data)) nrow(shared$data) else "?"
        table1_title <- paste0("Table 1. Characteristics of participants (N = ", n_t1, ")")
        table1_html <- df_to_html_table(shared$table1, title = table1_title)
      }

      # Use the same formatter as the visible table; report headings supply its title.
      res <- shared$model_result
      regression_html <- qs_regression_table_html(res, include_title = FALSE)
      table2_title <- if (is.null(res)) "" else qs_regression_title(res)
      fit_stats_html <- ""
      if (!is.null(res)) {
        fit_stats_html <- tryCatch({
          vals <- c(AIC = tryCatch(AIC(res$fit), error = function(e) NA_real_),
                    BIC = tryCatch(BIC(res$fit), error = function(e) NA_real_))
          vals <- vals[is.finite(vals)]
          if (!length(vals)) "" else
            paste0('<p style="color:#555; font-size:0.9em;"><strong>Model fit:</strong> ',
                   paste(names(vals), "=", round(vals, 1), collapse = " &nbsp;&nbsp; "), '</p>')
        }, error = function(e) "")
      }

      # Data summary section
      data_html <- ""
      if (!is.null(shared$data)) {
        df <- shared$data
        vt <- shared$var_types
        if (is.null(vt)) vt <- classify_variables(df)
        data_html <- paste0(
          "<ul>",
          "<li><strong>Rows:</strong> ", nrow(df), "</li>",
          "<li><strong>Columns:</strong> ", ncol(df), "</li>",
          "<li><strong>Continuous analysis variables:</strong> ", sum(vt$type == "numeric"), "</li>",
          "<li><strong>Categorical analysis variables:</strong> ", sum(vt$type == "categorical"), "</li>",
          if (any(!vt$type %in% c("numeric", "categorical"))) paste0("<li><strong>Other variables:</strong> ", sum(!vt$type %in% c("numeric", "categorical")), "</li>") else "",
          "<li><strong>Missing values:</strong> ", sum(is.na(df)), "</li>",
          "</ul>")
      }

      # Assemble full HTML page
      html <- paste0(
        '<!DOCTYPE html><html><head><meta charset="UTF-8">',
        '<title>Statistical Analysis Report</title>',
        '<style>',
        '  body { font-family: "Segoe UI", Tahoma, Geneva, Verdana, sans-serif;',
        '         max-width: 900px; margin: 0 auto; padding: 30px; color: #333;',
        '         font-size: 14px; line-height: 1.5; }',
        '  h1 { color: #667eea; border-bottom: 2px solid #667eea; padding-bottom: 10px; }',
        '  h2 { color: #444; margin-top: 30px; border-bottom: 1px solid #ddd; padding-bottom: 5px; }',
        '  table { border-collapse: collapse; width: 100%; margin: 15px 0; }',
        '  th, td { border: 1px solid #ddd; padding: 8px 12px; text-align: left; }',
        '  th { background-color: #f8f9fa; font-weight: bold; }',
        '  tr:nth-child(even) { background-color: #f9f9f9; }',
        '  .meta { color: #666; font-size: 0.9em; }',
        '  .privacy { background: #d4edda; border: 1px solid #c3e6cb; ',
        '             padding: 8px 15px; border-radius: 4px; margin: 15px 0; ',
        '             color: #155724; font-size: 0.9em; }',
        '  @media print { body { padding: 0; } }',
        '</style></head><body>',
        '<h1>Statistical Analysis Report</h1>',
        '<p class="meta"><strong>Generated:</strong> ', format(Sys.time(), "%Y-%m-%d %H:%M"), '</p>',
        '<p class="meta"><strong>Data:</strong> ',
          if (!is.null(shared$data_name)) htmltools::htmlEscape(shared$data_name) else "Unknown", '</p>',
        '<p class="meta"><strong>R Version:</strong> ', R.version.string, '</p>',
        '<div class="privacy">All analysis performed in-browser via WebR. ',
        'No data was uploaded to any server.</div>')

      if (nchar(data_html) > 0) {
        html <- paste0(html, '<h2>Data Summary</h2>', data_html)
      }

      # Statistical methods summary
      methods_text <- build_methods_summary()
      if (nchar(methods_text) > 0) {
        html <- paste0(html, '<h2>Statistical Methods</h2>',
                        '<p>', htmltools::htmlEscape(methods_text), '</p>')
      }

      if (nchar(table1_html) > 0) {
        html <- paste0(html, table1_html)
      }

      if (nchar(regression_html) > 0) {
        html <- paste0(html, '<h2>', htmltools::htmlEscape(table2_title), '</h2>',
                        regression_html, fit_stats_html)
      }

      if (!is.null(shared$model_result$binary_risks))
        html <- paste0(html,
                                  as.character(qs_binary_risks_html(shared$model_result$binary_risks)))

      if (identical(shared$model_result$type, "cox") && is.function(shared$km_report_time_table)) {
        tab <- shared$km_report_time_table()
        if (inherits(tab, "error")) {
          html <- paste0(html, '<p>Requested survival time points were not included: ',
                         htmltools::htmlEscape(conditionMessage(tab)), '</p>')
        } else if (!is.null(tab)) {
          html <- paste0(html, tab)
        }
      }

      # Plots section — one figure per image. For the PDF export figures are
      # excluded here and appended as native jsPDF pages instead (html2canvas
      # paints images unreliably inside the shinylive iframe). Word keeps
      # them inline. (The Diagnostics-tab forest is not repeated: it
      # duplicates the Figure 1 forest.)
      fig_num <- 0
      b64_list <- if (include_figures) publication_figures else NULL
      has_figures <- !is.null(b64_list) && length(b64_list) > 0

      if (has_figures) {
        html <- paste0(html, '<h2>Figures</h2>')
      }

      fig_block <- function(fig_num, title, img_src, desc, alt) {
        paste0(
          # Mark the figure for the Word converter to keep image and notes together.
          '<div class="qs-report-figure" style="page-break-before: always; break-before: page; ',
          'page-break-inside: avoid; break-inside: avoid;">',
          '<img src="', img_src, '" ',
          'style="max-width:100%; height:auto; border:1px solid #ddd; margin:10px 0;" ',
          'alt="', htmltools::htmlEscape(alt), '" />',
          '<p><strong>Figure ', fig_num, ': ', htmltools::htmlEscape(title), '</strong></p>',
          if (!is.null(desc) && nchar(desc) > 0) {
            paste0('<p style="font-size:0.9em; color:#666;">',
                   htmltools::htmlEscape(desc), '</p>')
          } else "",
          '</div>')
      }

      # Model plots (forest / ROC / KM / exposure plots)
      if (!is.null(b64_list) && length(b64_list) > 0) {
        for (i in seq_along(b64_list)) {
          fig_num <- fig_num + 1
          pd <- if (!is.null(shared$plots) && length(shared$plots) >= i) shared$plots[[i]] else NULL
          fig <- figure_contents(b64_list[[i]], pd)
          html <- paste0(html, fig_block(
            fig_num, fig$title, b64_list[[i]], fig$caption, fig$title))
        }
      }

      html <- paste0(html, '</body></html>')
      html
    }

    # Build plain text report content
    build_text_report <- function() {
      lines <- c(
        "STATISTICAL ANALYSIS REPORT",
        paste0("Generated: ", Sys.time()),
        paste0("Data: ", if (!is.null(shared$data_name)) shared$data_name else "Unknown"),
        ""
      )

      if (!is.null(shared$data)) {
        df <- shared$data
        vt <- shared$var_types
        if (is.null(vt)) vt <- classify_variables(df)
        lines <- c(lines,
          "DATA SUMMARY",
          paste0("  Rows: ", nrow(df)),
          paste0("  Columns: ", ncol(df)),
          paste0("  Continuous analysis variables: ", sum(vt$type == "numeric")),
          paste0("  Categorical analysis variables: ", sum(vt$type == "categorical")),
          if (any(!vt$type %in% c("numeric", "categorical"))) paste0("  Other variables: ", sum(!vt$type %in% c("numeric", "categorical"))),
          paste0("  Missing values: ", sum(is.na(df))),
          "")
      }

      # Methods summary
      methods_text <- build_methods_summary()
      if (nchar(methods_text) > 0) {
        lines <- c(lines, "STATISTICAL METHODS", "",
          strwrap(methods_text, width = 80), "")
      }

      if (!is.null(shared$table1)) {
        n_t1 <- if (!is.null(shared$data)) nrow(shared$data) else "?"
        # Strip **bold** markdown from variable labels for plain text
        tbl_txt <- shared$table1
        if (is.data.frame(tbl_txt) && "Variable" %in% names(tbl_txt)) {
          tbl_txt$Variable <- gsub("\\*\\*(.+?)\\*\\*", "\\1", tbl_txt$Variable)
        }
        lines <- c(lines,
          paste0("TABLE 1. CHARACTERISTICS OF PARTICIPANTS (N = ", n_t1, ")"), "",
          paste(capture.output(print(tbl_txt, row.names = FALSE)), collapse = "\n"), "",
          shared$table1_footnote, "")
      }

      if (!is.null(shared$model_result)) {
        res <- shared$model_result
        tidy_df <- res$tidy
        n_model <- tryCatch(n_obs_used(res$fit), error = function(e) "?")
        is_binary_mixed <- isTRUE(res$is_binary_mixed)
        estimate_desc <- toupper(estimate_description(res$type, is_binary_mixed))

        # Build text table matching the app column order
        is_exp <- is_exp_model(res$type, is_binary_mixed)
        txt_df <- data.frame(
          Term = tidy_df$term,
          Estimate = unname(round(as.numeric(tidy_df$estimate), 2)),
          stringsAsFactors = FALSE
        )
        if (is_exp && "OR_HR" %in% names(tidy_df)) {
          or_label <- exp_label(res$type)
          txt_df[[or_label]] <- unname(round(as.numeric(tidy_df$OR_HR), 2))
        }
        if ("conf.low" %in% names(tidy_df)) {
          txt_df[["CI Lower"]] <- unname(round(as.numeric(tidy_df$conf.low), 2))
          txt_df[["CI Upper"]] <- unname(round(as.numeric(tidy_df$conf.high), 2))
        }
        if (is_exp && "ci_lower" %in% names(tidy_df)) {
          txt_df[["CI Lower"]] <- unname(round(as.numeric(tidy_df$ci_lower), 2))
          txt_df[["CI Upper"]] <- unname(round(as.numeric(tidy_df$ci_upper), 2))
        }
        txt_df[["P-value"]] <- ifelse(as.numeric(tidy_df$p.value) < 0.001, "<0.001",
                                       as.character(round(as.numeric(tidy_df$p.value), 3)))
        txt_df[["Std. Error"]] <- unname(round(as.numeric(tidy_df$std.error), 2))
        txt_df[["Statistic"]] <- unname(round(as.numeric(tidy_df$statistic), 2))

        lines <- c(lines,
          paste0("TABLE 2. ", estimate_desc, " (N = ", n_model, ")"), "",
          paste(capture.output(print(txt_df, row.names = FALSE)), collapse = "\n"), "",
          res$variable_labels, "")
        # AIC/BIC
        tryCatch({
          aic_val <- tryCatch(round(AIC(res$fit), 1), error = function(e) NULL)
          bic_val <- tryCatch(round(BIC(res$fit), 1), error = function(e) NULL)
          parts <- c()
          if (!is.null(aic_val) && is.finite(aic_val)) parts <- c(parts, paste0("AIC = ", aic_val))
          if (!is.null(bic_val) && is.finite(bic_val)) parts <- c(parts, paste0("BIC = ", bic_val))
          if (length(parts) > 0) lines <- c(lines, paste("Model fit:", paste(parts, collapse = "  ")), "")
        }, error = function(e) NULL)
      }

      # Figures
      fig_num <- 0
      has_figures <- (!is.null(shared$plots) && length(shared$plots) > 0) ||
                     !is.null(shared$diagnostics_plot)

      if (has_figures) {
        lines <- c(lines, "FIGURES", "")
      }

      if (!is.null(shared$plots) && length(shared$plots) > 0) {
        for (i in seq_along(shared$plots)) {
          fig_num <- fig_num + 1
          pd <- shared$plots[[i]]
          lines <- c(lines, paste0("  Figure ", fig_num, ": ", pd$title),
                     paste0("  ", pd$description))
          if (!is.null(pd$details) && nchar(pd$details) > 0) {
            lines <- c(lines, paste0("  Values: ", pd$details))
          }
          lines <- c(lines, "")
        }
      }

      if (!is.null(shared$diagnostics_plot)) {
        fig_num <- fig_num + 1
        pd <- shared$diagnostics_plot
        lines <- c(lines, paste0("  Figure ", fig_num, ": ", pd$title),
                   paste0("  ", pd$description))
        if (!is.null(pd$details) && nchar(pd$details) > 0) {
          lines <- c(lines, paste0("  Values: ", pd$details))
        }
        lines <- c(lines, "")
      }

      risk <- shared$model_result$binary_risks
      if (!is.null(risk)) {
        lines <- c(lines, "", "Observed binary risks (fitted sample):",
                   capture.output(print(risk$observed, row.names = FALSE)), risk$warning)
        if (!is.null(risk$adjusted)) lines <- c(lines, "",
          "Logistic standardised risks and differences (robust 95% confidence intervals):",
          capture.output(print(risk$adjusted, row.names = FALSE)),
          capture.output(print(risk$contrasts, row.names = FALSE)))
      }
      paste(lines, collapse = "\n")
    }

    report_figures <- function() {
      if (!is.function(shared$publication_images)) return(list())
      shared$publication_images()
    }
    report_render_error <- function(e) {
      showNotification("Could not render the publication-quality report figures.", type = "error")
    }

    # Download as PDF: explicitly paginated native text, tables and figures.
    observeEvent(input$download_pdf, {
      html_report <- generate_html_report(include_figures = FALSE)
      figs <- list()
      b64l <- tryCatch(report_figures(), error = identity)
      if (inherits(b64l, "error")) return(report_render_error(b64l))
      if (!is.null(b64l) && length(b64l) > 0) {
        for (i in seq_along(b64l)) {
          pd <- if (!is.null(shared$plots) && length(shared$plots) >= i) {
            shared$plots[[i]]
          } else NULL
          fig <- figure_contents(b64l[[i]], pd)
          figs[[length(figs) + 1]] <- c(fig, list(img = as.character(b64l[[i]])))
        }
      }
      session$sendCustomMessage("downloadPDF",
        list(content = html_report, figures = figs))
    })

    # Download as plain text file
    observeEvent(input$download_txt, {
      text_content <- build_text_report()
      session$sendCustomMessage("downloadTextFile",
        list(content = text_content, filename = "analysis_report.txt"))
    })

    observeEvent(input$download_word, {
      figures <- tryCatch(report_figures(), error = identity)
      if (inherits(figures, "error")) return(report_render_error(figures))
      session$sendCustomMessage("downloadWordFile",
        list(content = generate_html_report(publication_figures = figures), filename = "analysis_report.docx"))
    })

    send_csv <- function(d, filename) {
      if (is.null(d) || !nrow(d)) {
        showNotification("Generate this table before downloading it.", type = "warning")
        return()
      }
      session$sendCustomMessage("downloadTextFile",
        list(content = publication_csv(d), filename = filename))
    }
    observeEvent(input$download_model_csv, {
      res <- shared$model_result
      d <- res$tidy
      if (!is.null(d)) {
        # Preserve unrounded coefficient estimates, SEs and CIs. Derived
        # ratios are recomputed rather than using the rounded display columns.
        if ("OR_HR" %in% names(d)) {
          d$effect_ratio <- exp(d$estimate)
          d$effect_ratio_ci_low <- exp(d$conf.low)
          d$effect_ratio_ci_high <- exp(d$conf.high)
          d[c("OR_HR", "ci_lower", "ci_upper")] <- NULL
        }
        d$model_type <- res$type
      }
      send_csv(d, "regression_results.csv")
    })
    observeEvent(input$download_table_csv, {
      send_csv(shared$table1, "table_1.csv")
    })
  })
}


# =============================================================================
# MAIN UI
# =============================================================================

ui <- fluidPage(
  theme = NULL,
  tags$head(
    # html2pdf.js is vendored in docs/ so PDF export never depends on a
    # third-party CDN at runtime. The app runs inside a shinylive iframe under
    # a virtual /app_xxx/ path, so resolve the script URL against the parent
    # page (the site root), which works at a domain root or under a subpath.
    tags$script(HTML("
      (function() {
        var base = '/';
        try { base = window.parent.location.href; } catch (e) {}
        var s = document.createElement('script');
        s.src = new URL('html2pdf.bundle.min.js', base).href;
        document.head.appendChild(s);
      })();
    ")),
    tags$style(HTML("
      .step-header {
        background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
        color: white; padding: 15px 20px; margin-bottom: 15px;
        border-radius: 4px;
      }
      .step-header h3 { margin: 0 0 5px 0; }
      .step-header p { margin: 0; opacity: 0.9; font-size: 14px; }
      .wizard-nav {
        background-color: #f8f9fa; padding: 10px 20px;
        border-top: 1px solid #dee2e6; margin-top: 20px;
        display: flex; justify-content: space-between; align-items: center;
      }
      .step-indicator {
        display: flex; gap: 8px; align-items: center;
      }
      .step-dot {
        width: 32px; height: 32px; border-radius: 50%;
        display: flex; align-items: center; justify-content: center;
        font-size: 14px; font-weight: bold; cursor: pointer;
        border: 2px solid #dee2e6; background: white; color: #6c757d;
        padding: 0; font-family: inherit;
      }
      .step-dot:focus-visible {
        outline: 3px solid #4e79a7; outline-offset: 2px;
      }
      .step-dot.active {
        background: #667eea; color: white; border-color: #667eea;
      }
      .step-dot.completed {
        background: #28a745; color: white; border-color: #28a745;
      }
      .privacy-banner {
        background-color: #d4edda; border: 1px solid #c3e6cb;
        padding: 8px 15px; text-align: center; font-size: 13px;
        color: #155724; margin-bottom: 10px; border-radius: 4px;
      }
      .card { border: 1px solid #dee2e6; border-radius: 4px; margin-bottom: 15px; }
      .card-header { background-color: #f8f9fa; padding: 10px 15px; border-bottom: 1px solid #dee2e6; }
      .card-body { padding: 15px; }
      .well { background-color: #f8f9fa; border: 1px solid #dee2e6; border-radius: 4px; padding: 15px; }
      #loading-overlay {
        position: fixed; top: 0; left: 0; width: 100%; height: 100%;
        background: rgba(255,255,255,0.95); z-index: 9999;
        display: flex; flex-direction: column;
        justify-content: center; align-items: center;
      }
      #loading-overlay h2 { color: #667eea; margin-bottom: 20px; }
      #loading-overlay .progress-bar-container {
        width: 400px; max-width: 80%; height: 24px;
        background: #e9ecef; border-radius: 12px; overflow: hidden;
      }
      #loading-overlay .progress-bar-fill {
        height: 100%; background: linear-gradient(90deg, #667eea, #764ba2);
        border-radius: 12px; transition: width 0.3s ease;
        width: 0%;
      }
      #loading-overlay .progress-text {
        margin-top: 10px; color: #6c757d; font-size: 14px;
      }
    ")),
    # JS handlers for clipboard, download, and loading screen
    tags$script(HTML("
      // Copy table HTML to clipboard
      Shiny.addCustomMessageHandler('copyTableToClipboard', function(elementId) {
        var el = document.getElementById(elementId);
        if (!el) {
          alert('No table to copy. Generate results first.');
          return;
        }
        // Copy as rich HTML (for pasting into Word/Docs)
        var range = document.createRange();
        range.selectNodeContents(el);
        var sel = window.getSelection();
        sel.removeAllRanges();
        sel.addRange(range);
        try {
          document.execCommand('copy');
          sel.removeAllRanges();
        } catch(e) {
          // Fallback: copy as plain text
          navigator.clipboard.writeText(el.innerText);
        }
      });

      // Lay out real text and cells on A4 pages. A tiny blank canvas is only
      // used to acquire the bundled jsPDF constructor, never as report content.
      async function qsBuildReportPDF(msg) {
        const seed = document.createElement('canvas');
        seed.width = seed.height = 1;
        const pdf = await html2pdf().set({margin:0,jsPDF:{unit:'mm',format:'a4',compress:true,putOnlyUsedFonts:true}})
          .from(seed,'canvas').toPdf().get('pdf');
        pdf.addPage();
        pdf.deletePage(1);
        pdf.setPage(1);
        const base = window.parent.location.href;
        const fonts = await Promise.all(['Regular','Bold'].map(async weight => {
          const path = 'shinylive/webr/vfs/usr/share/fonts/NotoSans-' + weight + '.ttf';
          const response = await fetch(new URL(path,base));
          if (!response.ok) throw Error('Report font unavailable: ' + weight);
          const bytes = new Uint8Array(await response.arrayBuffer());
          let s = '';
          for (let i = 0; i < bytes.length; i += 8192) s += String.fromCharCode(...bytes.subarray(i,i+8192));
          return [weight,btoa(s)];
        }));
        for (const [weight,encoded] of fonts) {
          pdf.addFileToVFS(weight + '.ttf',encoded);
          pdf.addFont(weight + '.ttf','QuickStats',weight === 'Bold' ? 'bold' : 'normal');
        }
        const M = 15, WIDTH = 180, TOP = 17, BOTTOM = 280;
        let y = TOP;
        const face = (size,bold) => {pdf.setFont('QuickStats',bold ? 'bold' : 'normal');pdf.setFontSize(size);};
        const page = () => {pdf.addPage(); y=TOP;};
        const clean = t => String(t || '').replace(/\\s+/g,' ').trim();
        function lines(t,w) { return pdf.splitTextToSize(clean(t),Math.max(2,w)); }
        function paragraphs(text,size=10,bold=false,keep=0) {
          if (!clean(text)) return;
          face(size,bold);
          const ls = lines(text,WIDTH), step = size * 0.46;
          if (y + Math.min(ls.length*step+keep,BOTTOM-TOP) > BOTTOM) page();
          for (const line of ls) {
            if (y+step > BOTTOM) page();
            pdf.text(line,M,y+step*0.78);
            y+=step;
          }
          y+=2;
        }
        function table(node) {
          const rows = Array.from(node.rows);
          const n = Math.max(0,...rows.map(r=>Array.from(r.cells).reduce((sum,c)=>sum+c.colSpan,0)));
          if (!n) return;
          const headerCount = rows.findIndex(r=>r.parentElement.tagName !== 'THEAD' && !Array.from(r.cells).every(c=>c.tagName==='TH'));
          const headerN = headerCount < 0 ? rows.length : headerCount;
          // Wide stratified tables repeat their label column in horizontal panels.
          const panels = n <= 8 ? [Array.from({length:n},(_,i)=>i)] : [];
          for (let i=1; i<n && n>8; i+=7) panels.push([0,...Array.from({length:Math.min(7,n-i)},(_,j)=>i+j)]);
          panels.forEach((cols,panel) => {
            if (panel) page();
            if (panels.length>1) paragraphs('Table columns • part ' + (panel+1) + ' of ' + panels.length,10,true,12);
            const widths = cols.length === 1 ? [WIDTH] : [WIDTH*(cols.length>4 ? 0.27 : 0.36), ...cols.slice(1).map(()=>WIDTH*(cols.length>4 ? 0.73 : 0.64)/(cols.length-1))];
            const measure = (r,head) => {
              let pos=0;
              return Array.from(r.cells).map(c=>{
                const matches=cols.map((col,i)=>col >= pos && col < pos+c.colSpan ? i : -1).filter(i=>i>=0);
                pos+=c.colSpan;
                if (!matches.length) return null;
                const left=widths.slice(0,matches[0]).reduce((a,b)=>a+b,0);
                const w=matches.reduce((a,i)=>a+widths[i],0);
                const bold=head || c.tagName==='TH' || !!c.querySelector('strong,b');
                face(8.5,bold);
                return {left,w,bold,ls:lines(c.textContent,w-3)};
              }).filter(Boolean);
            };
            const height = cs => Math.max(1,...cs.map(c=>c.ls.length))*4+2;
            const headers=rows.slice(0,headerN).map(r=>measure(r,true));
            const headerHeight=headers.reduce((acc,c)=>acc+height(c),0);
            function draw(cs,begin,count,head) {
              const h=count*4+2;
              for(const c of cs){
                pdf.setFillColor(head?239:255,head?242:255,head?248:255);
                pdf.setDrawColor(204,210,221);
                pdf.rect(M+c.left,y,c.w,h,'FD');
                face(8.5,c.bold);
                c.ls.slice(begin,begin+count).forEach((s,i)=>pdf.text(s,M+c.left+1.5,y+4+i*4));
              }
              y+=h;
            }
            function repeatHeader(){
              for(const h of headers) draw(h,0,Math.max(1,...h.map(c=>c.ls.length)),true);
            }
            if (headerHeight+6 > BOTTOM-TOP) throw Error('Table column headings do not fit a page');
            if(y+headerHeight+6>BOTTOM) page();
            repeatHeader();
            for(const r of rows.slice(headerN)){
              const cells=measure(r,false);
              let count=Math.max(1,...cells.map(c=>c.ls.length)), from=0;
              if(y+height(cells)>BOTTOM && height(cells)<=BOTTOM-TOP-headerHeight){page();repeatHeader();}
              while(count>0){
                let take=Math.min(count,Math.floor((BOTTOM-y-2)/4));
                if(take<1){page();repeatHeader();continue;}
                draw(cells,from,take,false);
                count-=take;from+=take;
                if(count){page();repeatHeader();}
              }
            }
            y+=3;
          });
        }
        function block(node){
          if(node.nodeType===3){paragraphs(node.textContent);return;}
          const tag=node.tagName;
          if(tag==='TABLE'){table(node);return;}
          if(/^H[1-6]$/.test(tag)){paragraphs(node.textContent,tag==='H1'?18:13,true,18);return;}
          if(['P','LI','PRE','FIGCAPTION'].includes(tag)){paragraphs(node.textContent,10,!!node.querySelector('strong,b'));return;}
          if(['SCRIPT','STYLE','IMG'].includes(tag))return;
          Array.from(node.childNodes||[]).forEach(block);
        }
        const dom = new DOMParser().parseFromString(msg.content,'text/html');
        block(dom.body);
        const inputFigs=msg.figures||[];
        const figs=Array.isArray(inputFigs)?inputFigs:[inputFigs];
        figs.forEach((fig,i)=>{
          if(!fig || !fig.img)return;
          page();
          const title='Figure '+(i+1)+': '+(fig.title||'');
          const png=pdf.getImageProperties(fig.img);
          const cap=clean(fig.caption), gap=5;
          face(13,true);
          const titleHeight=lines(title,WIDTH).length*13*0.46+2;
          face(10,false);
          const captionHeight=cap ? lines(cap,WIDTH).length*10*0.46+2 : 0;
          const reserve=titleHeight+captionHeight+gap+1;
          const scale=Math.min(152.4/png.width,152.4/png.height,(BOTTOM-y-reserve)/png.height);
          if(!(scale>0))throw Error('Figure title and caption do not fit the report page');
          const w=png.width*scale,h=png.height*scale;
          pdf.addImage(fig.img,'PNG',M+(WIDTH-w)/2,y,w,h);
          y+=h+gap;
          paragraphs(title,13,true,captionHeight);
          paragraphs(cap);
        });
        for(let i=1;i<=pdf.getNumberOfPages();i++){
          pdf.setPage(i);face(8,false);
          pdf.text(i + ' / ' + pdf.getNumberOfPages(),195,289,{align:'right'});
        }
        return pdf;
      }
      Shiny.addCustomMessageHandler('downloadPDF', async function(msg) {
        try {
          const pdf = await qsBuildReportPDF(msg);
          pdf.save('analysis_report.pdf');
        } catch(e) {
          console.error(e);
          alert('Could not generate the PDF. You can still export an editable Word document.');
        }
      });

      // Download as plain text file
      Shiny.addCustomMessageHandler('downloadTextFile', function(msg) {
        var blob = new Blob([msg.content], {type: 'text/plain;charset=utf-8'});
        var a = document.createElement('a');
        a.href = URL.createObjectURL(blob);
        a.download = msg.filename || 'report.txt';
        document.body.appendChild(a);
        a.click();
        document.body.removeChild(a);
        URL.revokeObjectURL(a.href);
      });

      // Open XML document with native Word paragraphs/tables and embedded PNGs.
      // No dependencies, uploads or HTML compatibility mode.
      function qsBuildDocx(html) {
        const enc = new TextEncoder(), entries = [];
        const doc = new DOMParser().parseFromString(html, 'text/html');
        const ns = 'http://schemas.openxmlformats.org/';
        const rel = ns + 'officeDocument/2006/relationships';
        const pkg = ns + 'package/2006/';
        const xml = s => String(s).replace(/[\\x00-\\x08\\x0B\\x0C\\x0E-\\x1F]/g, '').replace(/[&<>\"']/g, c =>
          ({'&':'&amp;', '<':'&lt;', '>':'&gt;', '\"':'&quot;', \"'\":'&apos;'})[c]);
        const p = (s,bold,keep) => '<w:p>' + (keep ? '<w:pPr><w:keepNext/></w:pPr>' : '') + '<w:r>' + (bold ? '<w:rPr><w:b/></w:rPr>' : '') +
          '<w:t xml:space=\"preserve\">' + xml(s) + '</w:t></w:r></w:p>';
        const media = [];
        function image(el,keep) {
          const src = el.getAttribute('src') || '';
          if (!/^data:image\\/png;base64,[A-Za-z0-9+/=]+$/.test(src)) return '';
          const bin = Uint8Array.from(atob(src.split(',')[1]), c => c.charCodeAt(0));
          if (bin.length < 24 || bin[0] !== 137) return '';
          const view = new DataView(bin.buffer);
          const width = view.getUint32(16), height = view.getUint32(20);
          if (!width || !height) return '';
          const scale = Math.min(5486400 / width, 5486400 / height);
          const x = Math.floor(width * scale), y = Math.floor(height * scale);
          const id = media.push(bin);
          const extent = ' cx=\"' + x + '\" cy=\"' + y + '\"';
          return '<w:p>' + (keep ? '<w:pPr><w:keepNext/></w:pPr>' : '') + '<w:r><w:drawing><wp:inline><wp:extent' + extent +
            '/><wp:docPr id=\"' + id + '\" name=\"Figure ' + id + '\"/><a:graphic><a:graphicData uri=\"' +
            ns + 'drawingml/2006/picture\"><pic:pic><pic:nvPicPr><pic:cNvPr id=\"0\" name=\"Figure ' + id +
            '\"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed=\"rId' + id +
            '\"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext' +
            extent + '/></a:xfrm><a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom></pic:spPr></pic:pic>' +
            '</a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>';
        }
        function block(node) {
          if (node.nodeType === 3) return node.textContent.trim() ? p(node.textContent, false) : '';
          const tag = node.tagName;
          if (tag === 'IMG') return image(node);
          if (node.classList && node.classList.contains('qs-report-figure')) {
            const pic = node.querySelector('img');
            const notes = Array.from(node.querySelectorAll('p'));
            return (pic ? image(pic,notes.length>0) : '') +
              (notes.length ? p(notes[0].textContent.trim(),true,notes.length>1) : '') +
              notes.slice(1).map((caption,i) => p(caption.textContent.trim(),false,i<notes.length-2)).join('');
          }
          if (tag === 'TABLE') {
            const rows = Array.from(node.rows);
            const count = Math.max(1, ...rows.map(row => Array.from(row.cells).reduce((n,c) => n + c.colSpan, 0)));
            const borders = ['top','left','bottom','right','insideH','insideV'].map(side =>
              '<w:' + side + ' w:val=\"single\" w:sz=\"4\" w:color=\"CCCCCC\"/>').join('');
            return '<w:tbl><w:tblPr><w:tblW w:w=\"0\" w:type=\"auto\"/><w:tblBorders>' + borders +
              '</w:tblBorders></w:tblPr><w:tblGrid>' + '<w:gridCol/>'.repeat(count) + '</w:tblGrid>' +
              rows.map(row => '<w:tr><w:trPr><w:cantSplit/>' +
                (row.parentElement.tagName === 'THEAD' ? '<w:tblHeader/>' : '') + '</w:trPr>' + Array.from(row.cells).map(cell =>
                '<w:tc>' + (cell.colSpan > 1 ? '<w:tcPr><w:gridSpan w:val=\"' + cell.colSpan + '\"/></w:tcPr>' : '') +
                p(cell.textContent.trim(),cell.tagName === 'TH') + '</w:tc>').join('') + '</w:tr>').join('') + '</w:tbl>';
          }
          if (/^H[1-6]$/.test(tag)) return p(node.textContent.trim(), true, true);
          if (['P','LI','PRE','FIGCAPTION'].includes(tag) && !node.querySelector('img')) {
            return node.textContent.trim().split(/\\n+/).map(t => p(t,false)).join('');
          }
          if (['STYLE','SCRIPT'].includes(tag)) return '';
          return Array.from(node.childNodes || []).map(block).join('');
        }
        const body = block(doc.body);
        const add = (name,data) => entries.push([enc.encode(name), typeof data === 'string' ? enc.encode(data) : data]);
        add('[Content_Types].xml', '<Types xmlns=\"' + pkg + 'content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/><Default Extension=\"png\" ContentType=\"image/png\"/><Override PartName=\"/word/document.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/></Types>');
        add('_rels/.rels', '<Relationships xmlns=\"' + pkg + 'relationships\"><Relationship Id=\"rId1\" Type=\"' + rel + '/officeDocument\" Target=\"word/document.xml\"/></Relationships>');
        add('word/document.xml', '<w:document xmlns:w=\"' + ns + 'wordprocessingml/2006/main\" xmlns:r=\"' + rel +
          '\" xmlns:wp=\"' + ns + 'drawingml/2006/wordprocessingDrawing\" xmlns:a=\"' + ns + 'drawingml/2006/main\" xmlns:pic=\"' +
          ns + 'drawingml/2006/picture\"><w:body>' + body + '<w:sectPr><w:pgSz w:w=\"11906\" w:h=\"16838\"/><w:pgMar w:top=\"1440\" w:right=\"1440\" w:bottom=\"1440\" w:left=\"1440\"/></w:sectPr></w:body></w:document>');
        if (media.length) {
          add('word/_rels/document.xml.rels', '<Relationships xmlns=\"' + pkg + 'relationships\">' + media.map((_,i) =>
            '<Relationship Id=\"rId' + (i+1) + '\" Type=\"' + rel + '/image\" Target=\"media/image' + (i+1) + '.png\"/>').join('') + '</Relationships>');
          media.forEach((bin,i) => add('word/media/image' + (i+1) + '.png',bin));
        }
        // ZIP store (PKZIP). Chunked Blob avoids a second full-size JS buffer.
        const crcTable = Uint32Array.from({length:256}, (_,n) => {
          for(let k=0; k<8; k++) n = (n >>> 1) ^ ((n & 1) ? 0xEDB88320 : 0);
          return n >>> 0;
        });
        const chunks = [], central = [];
        let offset = 0, size = 0;
        for (const [name,data] of entries) {
          let crc = 0xFFFFFFFF;
          for(const b of data) crc = (crc >>> 8) ^ crcTable[(crc ^ b) & 255];
          crc = (crc ^ 0xFFFFFFFF) >>> 0;
          const local = new Uint8Array(30), c = new Uint8Array(46);
          const l = new DataView(local.buffer), d = new DataView(c.buffer);
          l.setUint32(0,0x04034b50,true); l.setUint16(4,20,true); l.setUint16(12,33,true);
          l.setUint32(14,crc,true); l.setUint32(18,data.length,true); l.setUint32(22,data.length,true); l.setUint16(26,name.length,true);
          d.setUint32(0,0x02014b50,true); d.setUint16(4,20,true); d.setUint16(6,20,true); d.setUint16(14,33,true);
          d.setUint32(16,crc,true); d.setUint32(20,data.length,true); d.setUint32(24,data.length,true); d.setUint16(28,name.length,true); d.setUint32(42,offset,true);
          chunks.push(local,name,data); central.push(c,name);
          offset += local.length + name.length + data.length; size += c.length + name.length;
        }
        const end = new Uint8Array(22), d = new DataView(end.buffer);
        d.setUint32(0,0x06054b50,true); d.setUint16(8,entries.length,true); d.setUint16(10,entries.length,true);
        d.setUint32(12,size,true); d.setUint32(16,offset,true);
        return new Blob([...chunks,...central,end], {type:'application/vnd.openxmlformats-officedocument.wordprocessingml.document'});
      }

      function qsDownloadPublication(blob,filename) {
        const a = document.createElement('a');
        a.href = URL.createObjectURL(blob);
        a.download = filename;
        document.body.appendChild(a);
        a.click();
        a.remove();
        setTimeout(() => URL.revokeObjectURL(a.href), 1000);
      }
      Shiny.addCustomMessageHandler('downloadWordFile', msg => {
        try {
          qsDownloadPublication(qsBuildDocx(msg.content), msg.filename);
        } catch (e) {
          console.error(e);
          alert('Could not generate the editable Word document.');
        }
      });
      Shiny.addCustomMessageHandler('downloadPublicationPDF', msg => {
        const bytes = Uint8Array.from(atob(msg.data), c => c.charCodeAt(0));
        qsDownloadPublication(new Blob([bytes], {type:'application/pdf'}), msg.filename);
      });


      // Update report textarea
      Shiny.addCustomMessageHandler('updateReportText', function(msg) {
        var el = document.getElementById(msg.id);
        if (el) el.value = msg.text;
      });

      // Copy textarea content to clipboard
      Shiny.addCustomMessageHandler('copyTextareaToClipboard', function(elementId) {
        var el = document.getElementById(elementId);
        if (!el || !el.value || el.value.indexOf('Complete the study') === 0) {
          alert('Generate the prompt first, then copy.');
          return;
        }
        navigator.clipboard.writeText(el.value).then(function() {
          // Brief visual feedback
        }).catch(function() {
          el.select();
          document.execCommand('copy');
        });
      });

      // Download plot as PNG from base64
      Shiny.addCustomMessageHandler('downloadPlotPNG', function(msg) {
        var a = document.createElement('a');
        a.href = msg.data;
        a.download = msg.filename || 'plot.png';
        document.body.appendChild(a);
        a.click();
        document.body.removeChild(a);
      });

      // Copy plot to clipboard as PNG
      Shiny.addCustomMessageHandler('copyPlotToClipboard', function(msg) {
        fetch(msg.data)
          .then(function(res) { return res.blob(); })
          .then(function(blob) {
            var item = new ClipboardItem({'image/png': blob});
            navigator.clipboard.write([item]).then(function() {
              // success
            }).catch(function(err) {
              alert('Could not copy plot to clipboard. Try the download button instead.');
            });
          })
          .catch(function() {
            alert('Could not process plot image. Try the download button instead.');
          });
      });

      // Loading progress updates
      Shiny.addCustomMessageHandler('updateLoadingProgress', function(msg) {
        var bar = document.querySelector('#loading-overlay .progress-bar-fill');
        var text = document.querySelector('#loading-overlay .progress-text');
        if (bar) bar.style.width = msg.pct + '%';
        if (text) text.textContent = msg.message;
      });
      Shiny.addCustomMessageHandler('hideLoadingOverlay', function(msg) {
        var overlay = document.getElementById('loading-overlay');
        if (overlay) overlay.style.display = 'none';
      });
    "))
  ),

  # Loading overlay (shown until packages are installed)
  div(id = "loading-overlay",
    h2("Statistical Analysis"),
    p("Initializing R environment in your browser..."),
    div(class = "progress-bar-container",
      div(class = "progress-bar-fill")
    ),
    p(class = "progress-text", "Loading WebR runtime...")
  ),

  # Privacy banner
  div(class = "privacy-banner",
    "Your data never leaves your computer. All analysis runs locally in your browser."
  ),

  # Title
  titlePanel(
    div(style = "display: flex; align-items: center; gap: 15px;",
      div(
        h3("Statistical Analysis", style = "margin: 0;"),
        p("In-browser analysis powered by WebR", style = "margin: 0; color: #6c757d; font-size: 14px;")
      )
    )
  ),

  # Step indicator
  uiOutput("step_indicators"),

  hr(style = "margin: 5px 0 10px 0;"),

  # Wizard content (hidden tabset)
  tabsetPanel(
    id = "wizard",
    type = "hidden",

    tabPanelBody("step1",
      div(class = "step-header",
        h3("Step 1: Upload Data"),
        p("Import your dataset. Supported formats: CSV, Excel, Stata, SPSS.")
      ),
      upload_ui("upload")
    ),

    tabPanelBody("step2",
      div(class = "step-header",
        h3("Step 2: Explore Data"),
        p("Review variable distributions, missing data, and set labels.")
      ),
      explore_ui("explore")
    ),

    tabPanelBody("step3",
      div(class = "step-header",
        h3("Step 3: Table 1"),
        p("Generate publication-ready descriptive statistics table.")
      ),
      table1_ui("table1")
    ),

    tabPanelBody("step4",
      div(class = "step-header",
        h3("Step 4: Regression Model"),
        p("Fit linear, logistic, Cox, or mixed models with robust SEs and diagnostics.")
      ),
      model_ui("model")
    ),

    tabPanelBody("step5",
      div(class = "step-header",
        h3("Step 5: Results & Export"),
        p("Review all results and download your analysis report.")
      ),
      results_ui("results")
    )
  ),

  # Navigation
  div(class = "wizard-nav",
    actionButton("prev_step", "Previous", class = "btn-outline-secondary"),
    uiOutput("step_label"),
    actionButton("next_step", "Next", class = "btn-primary")
  )
)


# =============================================================================
# MAIN SERVER
# =============================================================================

server <- function(input, output, session) {

  # Shared state across all modules
  shared <- reactiveValues(
    data = NULL,
    data_epoch = 0L,
    restore_spec = NULL,
    data_name = NULL,
    var_types = NULL,
    table1 = NULL,
    table1_html = NULL,
    model_result = NULL,
    plots = NULL,
    plot_base64_list = NULL,
    diagnostics_plot = NULL,
    last_export = NULL,
    packages_ready = TRUE,
    modeling_ready = FALSE,
    file_ext = NULL,
    pkgs_used = character(0)
  )

  # --- Package installation -----------------------------------------------------
  # ZERO packages installed at startup — app shows immediately.
  # Phase 1: Background install ALL packages via later() so UI is responsive.
  # Phase 2: On-demand install for haven/readxl if user uploads non-CSV before
  #           background install finishes (handled in safe_read_data via
  #           install_if_needed).
  observe({
    session$sendCustomMessage("hideLoadingOverlay", list())

    # Install all packages in background after UI renders
    later::later(function() {
      # Infrastructure deps first (needed by top-level packages)
      infra_pkgs <- c("pkgconfig", "R6", "cli", "rlang", "lifecycle",
                       "glue", "fansi", "utf8", "magrittr", "withr",
                       "Rcpp", "digest")
      for (pkg in infra_pkgs) {
        install_if_needed(pkg)
      }
      # Top-level app packages
      all_pkgs <- c("haven", "readxl", "labelled",
                     "munsell", "ggplot2", "broom",
                     "survival", "sandwich", "lmtest", "car", "emmeans",
                     "writexl", "lme4", "gridExtra")
      for (pkg in all_pkgs) {
        install_if_needed(pkg)
      }
      # Force-load ggplot2 into the namespace
      tryCatch(library(ggplot2), error = function(e) NULL)
      shared$modeling_ready <- TRUE
    }, delay = 0.1)
  }) |> bindEvent(TRUE, once = TRUE)

  # Current step tracker
  current_step <- reactiveVal(1)
  total_steps <- 5
  step_names <- c("Upload", "Explore", "Table 1", "Model", "Results")
  step_ids <- paste0("step", 1:total_steps)

  # Step indicator — real buttons so the wizard is keyboard-navigable
  output$step_indicators <- renderUI({
    step <- current_step()
    dots <- lapply(1:total_steps, function(i) {
      cls <- "step-dot"
      if (i == step) cls <- paste(cls, "active")
      else if (i < step) cls <- paste(cls, "completed")
      tag <- tags$button(class = cls, i,
                         type = "button",
                         title = paste("Step", i, "-", step_names[i]),
                         `aria-label` = paste0("Go to step ", i, ": ", step_names[i]),
                         `aria-current` = if (i == step) "step" else NULL,
                         onclick = sprintf("Shiny.setInputValue('goto_step', %d, {priority: 'event'})", i))
      tagList(tag,
        if (i < total_steps) tags$div(style = "width:30px; height:2px; background:#dee2e6;",
                                      `aria-hidden` = "true"))
    })
    tags$nav(class = "step-indicator", style = "justify-content: center; margin: 10px 0; display: flex; gap: 8px; align-items: center;",
             `aria-label` = "Analysis steps", dots)
  })

  output$step_label <- renderUI({
    step <- current_step()
    p(style = "margin: 0; font-weight: bold;",
      paste0("Step ", step, " of ", total_steps, ": ", step_names[step]))
  })

  # Helper: check if modeling packages are ready before allowing Step 3+
  navigate_to_step <- function(target_step) {
    if (target_step >= 3 && !isTRUE(shared$modeling_ready)) {
      showNotification(
        "Additional packages are still loading. Please wait a moment...",
        type = "warning", duration = 3
      )
      return(FALSE)
    }
    current_step(target_step)
    updateTabsetPanel(session, "wizard", selected = step_ids[target_step])
    return(TRUE)
  }

  # Navigation
  observeEvent(input$next_step, {
    step <- current_step()
    if (step < total_steps) {
      navigate_to_step(step + 1)
    }
  })

  observeEvent(input$prev_step, {
    step <- current_step()
    if (step > 1) {
      navigate_to_step(step - 1)
    }
  })

  observeEvent(input$goto_step, {
    step <- input$goto_step
    if (step >= 1 && step <= total_steps) {
      navigate_to_step(step)
    }
  })

  # Module servers
  upload_server("upload", shared)
  explore_server("explore", shared)
  table1_server("table1", shared)
  model_server("model", shared)
  results_server("results", shared)
}


# =============================================================================
# Launch
# =============================================================================
shinyApp(ui, server)
