

# ── SHELF: fit candidate distributions to expert percentiles ────────────────
# Uses the SHELF package's fitdist() to least-squares-fit several parametric
# families to the three elicited percentiles, rather than forcing a symmetric
# Normal — this preserves genuine skew in the expert's stated range. Families
# are restricted to the four that cover BOAM's realistic attribute types:
# unbounded (Normal), right-skewed positive (Log-normal, Gamma), and
# proportions bounded on both sides (Beta, needs both bounds to be finite).
SHELF_FAMILIES <- c("normal", "lognormal", "gamma", "beta")

# Returns list(fit = <SHELF fit object>, eligible = <family names available
# given the bounds>, best_family = <lowest sum-of-squares family>), or NULL
# if no fit could be obtained at all (e.g. non-increasing percentiles).
shelf_fit <- function(p_low, p50, p_high, ci_level, lower = 0, upper = Inf) {
  ci <- as.numeric(ci_level)
  probs <- c((1 - ci) / 2, 0.5, (1 + ci) / 2)
  vals  <- c(p_low, p50, p_high)
  lower <- if (is.null(lower) || is.na(lower)) -Inf else lower
  upper <- if (is.null(upper) || is.na(upper)) Inf  else upper

  try_fit <- function(lo) tryCatch(
    SHELF::fitdist(vals = vals, probs = probs, lower = lo, upper = upper),
    error = function(e) NULL
  )

  fit <- try_fit(lower)
  # SHELF's optimiser can fail when an elicited percentile sits exactly on the
  # bound (e.g. P_low = 0 with a Plausible minimum of 0, a common ecological
  # case) — nudge the bound off it rather than losing the whole fit.
  if (is.null(fit) && is.finite(lower)) {
    fit <- try_fit(lower - max(abs(lower), 1) * 1e-6)
  }
  if (is.null(fit)) return(NULL)

  ssq <- fit$ssq[1, SHELF_FAMILIES, drop = FALSE]
  eligible <- SHELF_FAMILIES[!is.na(as.numeric(ssq[1, ]))]
  if (length(eligible) == 0) return(NULL)
  best <- eligible[which.min(as.numeric(ssq[1, eligible]))]

  list(fit = fit, eligible = eligible, best_family = best)
}

# Resolve which family to actually sample from: the user's override if they
# picked one and it is eligible for these bounds, otherwise the best fit.
# `override` is "" ("Best fitting") or one of "Normal"/"Log-normal"/"Gamma"/
# "Beta" (the UI labels); returns the lowercase SHELF column name to sample.
shelf_resolve_family <- function(shelf, override) {
  override_key <- if (is.null(override) || !nzchar(trimws(override))) {
    ""
  } else {
    tolower(gsub("-", "", trimws(override)))
  }
  if (nzchar(override_key) && override_key %in% shelf$eligible) {
    list(family = override_key, overridden = TRUE)
  } else {
    list(family = shelf$best_family, overridden = FALSE)
  }
}

# Pre-flight checks for one Expert-elicited measurement point, returning a
# character vector of human-readable error messages (empty if OK, or if the
# point isn't Expert-elicited / isn't fully filled in yet).
shelf_ordering_errors <- function(data_type, p_low, p50, p_high, shelf_lower, label) {
  if (is.null(data_type) || data_type != "Expert elicited") return(character())
  p_low  <- suppressWarnings(as.numeric(p_low))
  p50    <- suppressWarnings(as.numeric(p50))
  p_high <- suppressWarnings(as.numeric(p_high))
  if (any(is.na(c(p_low, p50, p_high)))) return(character())

  errs <- character()
  if (!(p_low < p50 && p50 < p_high)) {
    errs <- c(errs, paste0(label, ": P_low, Median and P_high must be in strictly increasing order."))
  }
  lower <- suppressWarnings(as.numeric(shelf_lower))
  if (!is.na(lower) && lower >= p_low) {
    errs <- c(errs, paste0(label, ": Plausible minimum must be strictly less than P_low."))
  }
  errs
}

validate_and_run_simulation <- function(input, results, numeric_ids, session, confidence_levels) {

  # Build distribution-appropriate required numeric fields
  dist <- input$distribution
  base_ids <- c("benchmark_value", "impact_area", "offset_area",
                "discount_rate", "time_till_end")

  # Helper: for one measurement point, return the IDs that must be numeric.
  # If the data_type is "Expert elicited", require the SHELF inputs.
  # Otherwise require mean + distribution-appropriate secondary param.
  point_ids <- function(data_type_val, mean_id, sd_id, poisson_n_id, nb_var_id,
                        shelf_p_low, shelf_p50, shelf_p_high) {
    if (!is.null(data_type_val) && data_type_val == "Expert elicited") {
      c(shelf_p_low, shelf_p50, shelf_p_high)
    } else if (dist == "Normal" || is.null(dist) || dist == "") {
      c(mean_id, sd_id)
    } else if (dist == "Poisson") {
      c(mean_id, poisson_n_id)
    } else if (dist == "Negative Binomial") {
      c(mean_id, nb_var_id)
    } else {
      c(mean_id, sd_id)
    }
  }

  active_ids <- c(
    base_ids,
    point_ids(input$prior_impact_data_type,
              "mx_prior_impact_mean", "mx_prior_impact_sd",
              "impact_sample_size_prior", "mx_prior_impact_var",
              "prior_impact_p_low", "prior_impact_p50", "prior_impact_p_high"),
    point_ids(input$post_impact_data_type,
              "mx_post_impact_mean", "mx_post_impact_sd",
              "impact_sample_size_post", "mx_post_impact_var",
              "post_impact_p_low", "post_impact_p50", "post_impact_p_high"),
    point_ids(input$prior_offset_data_type,
              "mx_prior_offset_mean", "mx_prior_offset_sd",
              "offset_sample_size_prior", "mx_prior_offset_var",
              "prior_offset_p_low", "prior_offset_p50", "prior_offset_p_high"),
    point_ids(input$post_offset_data_type,
              "mx_post_offset_mean", "mx_post_offset_sd",
              "offset_sample_size_post", "mx_post_offset_var",
              "post_offset_p_low", "post_offset_p50", "post_offset_p_high")
  )

  # Clear any leftover red outlines from previously required fields
  all_possible <- c(numeric_ids,
                    "impact_sample_size_prior","impact_sample_size_post",
                    "offset_sample_size_prior","offset_sample_size_post",
                    "mx_prior_impact_k","mx_post_impact_k",
                    "mx_prior_offset_k","mx_post_offset_k")
  session$sendCustomMessage("clearAllInvalidInputs", all_possible)

  invalid <- validate_numeric_inputs(active_ids, input, session)

  if (length(invalid) > 0) {
    showModal(modalDialog(
      title = "Invalid inputs: Please enter valid values",
      # paste(
      #   "The following inputs must be valid numbers:",
      #   tags$ul(lapply(invalid, tags$li)),
      #   sep = ""
      # ),
      easyClose = TRUE
    ))
    return(FALSE)  # stop calculation
  }

  # Expert-elicited points feed straight into SHELF::fitdist(), which
  # requires P_low < Median < P_high and a Plausible minimum strictly below
  # P_low — check these up front with a clear message instead of letting
  # the fit fail silently later.
  shelf_errors <- c(
    shelf_ordering_errors(input$prior_impact_data_type, input$prior_impact_p_low,
                          input$prior_impact_p50, input$prior_impact_p_high,
                          input$prior_impact_shelf_lower, "Prior Impact"),
    shelf_ordering_errors(input$post_impact_data_type, input$post_impact_p_low,
                          input$post_impact_p50, input$post_impact_p_high,
                          input$post_impact_shelf_lower, "Post Impact"),
    shelf_ordering_errors(input$prior_offset_data_type, input$prior_offset_p_low,
                          input$prior_offset_p50, input$prior_offset_p_high,
                          input$prior_offset_shelf_lower, "Prior Offset"),
    shelf_ordering_errors(input$post_offset_data_type, input$post_offset_p_low,
                          input$post_offset_p50, input$post_offset_p_high,
                          input$post_offset_shelf_lower, "Post Offset")
  )

  if (length(shelf_errors) > 0) {
    showModal(modalDialog(
      title = "Invalid expert elicitation inputs",
      tags$ul(lapply(shelf_errors, tags$li)),
      easyClose = TRUE
    ))
    return(FALSE)
  }

  # If we reach here → all inputs valid
  sim_results <- simulate_impact_scores(input, confidence_levels)

  results$impact <- sim_results$impact
  results$offset <- sim_results$offset
  results$npbv   <- sim_results$npbv

  enable("save_and_reset")
  TRUE
}

validate_numeric_inputs <- function(ids, input, session) {
  invalid <- c()

  for (id in ids) {
    val <- input[[id]]
    is_bad <- is.null(val) || is.na(suppressWarnings(as.numeric(val)))

    # Add/remove red outline
    if (is_bad) {
      invalid <- c(invalid, id)
      session$sendCustomMessage("addInvalidClass", id)
    } else {
      session$sendCustomMessage("removeInvalidClass", id)
    }
  }

    return(invalid)
  }

simulate_impact_scores <- function(input, confidence_levels) {

  confidence_score <- confidence_levels$scores[confidence_levels$levels == input$selected_confidence]
  discount_factor <- (1 + input$discount_rate / 100)^input$time_till_end

  set.seed(2548)
  n_sims <- 10000
  dist <- input$distribution

  # ── Draw n_sims samples for one measurement point ──────────────────────────
  # Expert-elicited points are fit with SHELF::fitdist() against the elicited
  # percentiles and sampled from the best (or user-overridden) parametric
  # family — this preserves genuine skew instead of forcing a symmetric
  # Normal. All other data types use the globally selected distribution.
  # Falls back to the old symmetric-Normal MoM approximation only if SHELF
  # can't fit at all (e.g. non-increasing percentiles slipping past validation).
  draw_point <- function(data_type, mean_val, sec_val,
                         p_low, p50, p_high, ci_level,
                         shelf_lower, shelf_upper, shelf_override) {
    if (!is.null(data_type) && data_type == "Expert elicited") {
      shelf <- shelf_fit(p_low, p50, p_high, ci_level, shelf_lower, shelf_upper)
      if (is.null(shelf)) {
        ci <- as.numeric(ci_level)
        sd_est <- max((p_high - p_low) / (2 * qnorm((1 + ci) / 2)), 1e-6)
        return(rnorm(n_sims, mean = p50, sd = sd_est))
      }
      resolved <- shelf_resolve_family(shelf, shelf_override)
      SHELF::sampleFit(shelf$fit, n = n_sims)[, resolved$family]
    } else if (dist == "Poisson") {
      lambda <- max(mean_val, 0.001); n <- max(sec_val, 1)
      # Simulate the total count over n observations, then divide by n to
      # recover the mean estimate (preserves mean = lambda, SD = sqrt(lambda)/sqrt(n)).
      rpois(n_sims, lambda = lambda * n) / n
    } else if (dist == "Negative Binomial") {
      mu  <- max(mean_val, 0.001)
      var <- max(sec_val, mu + 0.001)          # variance must exceed mean
      k   <- mu^2 / (var - mu)                 # MoM: k = mu^2 / (s^2 - mu)
      rnbinom(n_sims, size = k, mu = mu)
    } else {
      rnorm(n_sims, mean = mean_val, sd = max(sec_val, 1e-6))
    }
  }

  # Secondary parameter for non-expert points: distribution-dependent.
  sec_for <- function(sd_val, poisson_n, nb_var) {
    if (dist == "Poisson") poisson_n
    else if (dist == "Negative Binomial") nb_var
    else sd_val
  }

  mx_prior_impact <- draw_point(
    input$prior_impact_data_type, input$mx_prior_impact_mean,
    sec_for(input$mx_prior_impact_sd, input$impact_sample_size_prior, input$mx_prior_impact_var),
    input$prior_impact_p_low, input$prior_impact_p50, input$prior_impact_p_high, input$prior_impact_ci_level,
    input$prior_impact_shelf_lower, input$prior_impact_shelf_upper, input$prior_impact_shelf_dist
  )
  mx_post_impact <- draw_point(
    input$post_impact_data_type, input$mx_post_impact_mean,
    sec_for(input$mx_post_impact_sd, input$impact_sample_size_post, input$mx_post_impact_var),
    input$post_impact_p_low, input$post_impact_p50, input$post_impact_p_high, input$post_impact_ci_level,
    input$post_impact_shelf_lower, input$post_impact_shelf_upper, input$post_impact_shelf_dist
  )
  mx_prior_offset <- draw_point(
    input$prior_offset_data_type, input$mx_prior_offset_mean,
    sec_for(input$mx_prior_offset_sd, input$offset_sample_size_prior, input$mx_prior_offset_var),
    input$prior_offset_p_low, input$prior_offset_p50, input$prior_offset_p_high, input$prior_offset_ci_level,
    input$prior_offset_shelf_lower, input$prior_offset_shelf_upper, input$prior_offset_shelf_dist
  )
  mx_post_offset <- draw_point(
    input$post_offset_data_type, input$mx_post_offset_mean,
    sec_for(input$mx_post_offset_sd, input$offset_sample_size_post, input$mx_post_offset_var),
    input$post_offset_p_low, input$post_offset_p50, input$post_offset_p_high, input$post_offset_ci_level,
    input$post_offset_shelf_lower, input$post_offset_shelf_upper, input$post_offset_shelf_dist
  )

  # Calculate raw changes
  raw_impact_change <- mx_post_impact - mx_prior_impact
  raw_offset_change <- mx_post_offset - mx_prior_offset

  # Convert to proportion of benchmark
  impact_proportion <- raw_impact_change / input$benchmark_value
  offset_proportion <- raw_offset_change / input$benchmark_value

  # Apply area weighting and other multipliers to the full simulation vectors.
  # Uncertainty is represented by the distribution of these vectors — 
  # prediction intervals are derived via quantiles at the display/save layer.
  impact_score <- impact_proportion * input$impact_area
  offset_score <- offset_proportion * confidence_score / discount_factor * input$offset_area
  npbv_score   <- impact_score + offset_score

  list(
    impact = impact_score,
    offset = offset_score,
    npbv   = npbv_score
  )
}

make_summary_datatable <- function(df) {

  if (nrow(df) == 0) {
    return(DT::datatable(df))
  }

  DT::datatable(
    df,
    escape = FALSE,
    selection = 'none',
    options = list(dom = 't', paging = FALSE)
  )
}

compute_summary_df <- function(df, fmt_pi, npbv_colorize, draw_store = NULL) {

  if (nrow(df) == 0) return(df)

  summary_df <- compute_summary(df, draw_store)

  summary_df %>%
    dplyr::mutate(
      Impact = fmt_pi(Impact_Mean, Impact_P5, Impact_P95),
      Offset = fmt_pi(Offset_Mean, Offset_P5, Offset_P95),
      NPBV   = npbv_colorize(NPBV_Mean, NPBV_P5, NPBV_P95,
                             fmt_pi(NPBV_Mean, NPBV_P5, NPBV_P95))
    ) %>%
    dplyr::select(Component, Impact, Offset, NPBV) %>%
    clean_names()
}



compute_summary <- function(df, draw_store = NULL) {
  if (is.null(df) || !nrow(df)) {
    return(data.frame(
      Biodiversity_Type = character(),
      Component   = character(),
      Impact_Mean = numeric(), Impact_P5 = numeric(), Impact_P95 = numeric(),
      Offset_Mean = numeric(), Offset_P5 = numeric(), Offset_P95 = numeric(),
      NPBV_Mean   = numeric(), NPBV_P5   = numeric(), NPBV_P95   = numeric(),
      stringsAsFactors = FALSE
    ))
  }

  # ── Pooled-draws aggregation (Option 5: equal-weight, asymmetry-preserving) ──

  # For each component, average the per-attribute draw vectors element-wise,
  # then take empirical quantiles of the resulting component-level distribution.
  # This gives an equally-weighted mean (per the BOAM manual) with honestly

  # asymmetric prediction intervals — no back-solving SDs, no Normality assumption.
  #
  # Fallback: if draw_store is NULL or missing entries (e.g. report render before
  # re-simulation on draft import), use simple unweighted mean of summary stats
  # with approximate uncertainty via averaging P5s and P95s. This is less precise
  # but directionally correct and avoids the inverse-variance weighting problem.

  # Determine which rows have draws available
  has_draws <- function(row_idx) {
    if (is.null(draw_store)) return(FALSE)
    key <- paste0("row_", row_idx)
    !is.null(draw_store[[key]])
  }

  # Add original row indices to df for draw_store lookup
  df$.row_idx <- seq_len(nrow(df))

  # Group by the (Type, Component) pair, not Component alone, so that two
  # components sharing a name under different Types stay distinct rows.
  group_key <- paste(df$biodiversity_type, df$biodiversity_component, sep = "\u0001")
  groups <- unique(group_key)
  out_list <- vector("list", length(groups))

  for (ci in seq_along(groups)) {
    rows <- df[group_key == groups[ci], , drop = FALSE]
    comp <- rows$biodiversity_component[1]
    row_indices <- rows$.row_idx
    comp_type <- rows$biodiversity_type[1]

    # Check if ALL rows in this component have draws
    all_have_draws <- all(vapply(row_indices, has_draws, logical(1)))

    if (all_have_draws && length(row_indices) > 0) {
      # ── Pooled-draws path ──────────────────────────────────────────────────
      # Stack draw vectors into matrices (n_attributes × n_sims), take colMeans
      impact_mat <- do.call(rbind, lapply(row_indices, function(ri) {
        draw_store[[paste0("row_", ri)]]$impact
      }))
      offset_mat <- do.call(rbind, lapply(row_indices, function(ri) {
        draw_store[[paste0("row_", ri)]]$offset
      }))
      npbv_mat <- do.call(rbind, lapply(row_indices, function(ri) {
        draw_store[[paste0("row_", ri)]]$npbv
      }))

      # Equal-weight component mean: colMeans across attributes
      comp_impact <- colMeans(impact_mat)
      comp_offset <- colMeans(offset_mat)
      comp_npbv   <- colMeans(npbv_mat)

      out_list[[ci]] <- data.frame(
        Biodiversity_Type = comp_type,
        Component   = comp,
        Impact_Mean = round(mean(comp_impact), 2),
        Impact_P5   = round(quantile(comp_impact, 0.05), 2),
        Impact_P95  = round(quantile(comp_impact, 0.95), 2),
        Offset_Mean = round(mean(comp_offset), 2),
        Offset_P5   = round(quantile(comp_offset, 0.05), 2),
        Offset_P95  = round(quantile(comp_offset, 0.95), 2),
        NPBV_Mean   = round(mean(comp_npbv), 2),
        NPBV_P5     = round(quantile(comp_npbv, 0.05), 2),
        NPBV_P95    = round(quantile(comp_npbv, 0.95), 2),
        stringsAsFactors = FALSE
      )
    } else {
      # ── Fallback: simple unweighted mean of summary stats ──────────────────
      out_list[[ci]] <- data.frame(
        Biodiversity_Type = comp_type,
        Component   = comp,
        Impact_Mean = round(mean(rows$Impact_Mean), 2),
        Impact_P5   = round(mean(rows$Impact_P5),   2),
        Impact_P95  = round(mean(rows$Impact_P95),  2),
        Offset_Mean = round(mean(rows$Offset_Mean), 2),
        Offset_P5   = round(mean(rows$Offset_P5),   2),
        Offset_P95  = round(mean(rows$Offset_P95),  2),
        NPBV_Mean   = round(mean(rows$NPBV_Mean),   2),
        NPBV_P5     = round(mean(rows$NPBV_P5),     2),
        NPBV_P95    = round(mean(rows$NPBV_P95),    2),
        stringsAsFactors = FALSE
      )
    }
  }

  # Clean up temp column
  df$.row_idx <- NULL

  result <- do.call(rbind, out_list)
  result[is.na(result)] <- 0
  rownames(result) <- NULL
  result
}

save_and_reset_logic <- function(input, results, project_calc_fields,
                                 saved_results, editing, edit_row_idx,
                                 summary_results, session, draw_store = NULL) {

  # --- 1. Safety check
  if (is.null(results$impact) || is.null(results$offset) || is.null(results$npbv)) {
    showNotification("Please run or re-run simulations before saving.", type = "error")
    return(NULL)
  }

  # --- 2. Compute stats: use empirical prediction intervals from simulation vectors
  pi_low  <- function(x) round(quantile(x, 0.05), 2)
  pi_high <- function(x) round(quantile(x, 0.95), 2)

  stats <- list(
    Impact_Mean = round(mean(results$impact), 2),
    Impact_P5   = pi_low(results$impact),
    Impact_P95  = pi_high(results$impact),
    Offset_Mean = round(mean(results$offset), 2),
    Offset_P5   = pi_low(results$offset),
    Offset_P95  = pi_high(results$offset),
    NPBV_Mean   = round(mean(results$npbv), 2),
    NPBV_P5     = pi_low(results$npbv),
    NPBV_P95    = pi_high(results$npbv)
  )

  # --- 3. Collect raw input values
  vals <- lapply(project_calc_fields, function(id) input[[id]])
  names(vals) <- project_calc_fields

  # Row to write into the table
  new_row <- as.data.frame(
    c(vals, stats),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  # --- 4. Write logic: overwrite or append
  df <- saved_results()
  if (is.null(df)) df <- data.frame(stringsAsFactors = FALSE)

  # Capture draws for draw_store before they get nulled
  current_draws <- list(
    impact = results$impact,
    offset = results$offset,
    npbv   = results$npbv
  )

  if (isTRUE(editing()) && !is.null(edit_row_idx()) && nrow(df) > 0) {

    # Add any missing columns to df (typed NA)
    for (nm in setdiff(names(new_row), names(df))) {
      cls <- class(new_row[[nm]])
      if ("character" %in% cls) {
        df[[nm]] <- rep(NA_character_, nrow(df))
      } else if (any(c("numeric", "double") %in% cls)) {
        df[[nm]] <- rep(NA_real_, nrow(df))
      } else if ("integer" %in% cls) {
        df[[nm]] <- rep(NA_integer_, nrow(df))
      } else {
        df[[nm]] <- NA
      }
    }

    # Add any missing columns to new_row (typed NA)
    for (nm in setdiff(names(df), names(new_row))) {
      cls <- class(df[[nm]])
      if ("character" %in% cls) {
        new_row[[nm]] <- NA_character_
      } else if (any(c("numeric", "double") %in% cls)) {
        new_row[[nm]] <- NA_real_
      } else if ("integer" %in% cls) {
        new_row[[nm]] <- NA_integer_
      } else {
        new_row[[nm]] <- NA
      }
    }

    # Align columns
    new_row <- new_row[, names(df), drop = FALSE]

    # Overwrite the row
    i <- edit_row_idx()
    if (!is.na(i) && i >= 1 && i <= nrow(df)) {
      df[i, ] <- new_row[1, ]
      # Update draw_store at the edited index
      if (!is.null(draw_store)) {
        draw_store[[paste0("row_", i)]] <- current_draws
      }
    } else {
      showNotification("Edit index out of range; appending new row.", type = "warning")
      df <- dplyr::bind_rows(df, new_row)
      # Stash draws for the new row
      if (!is.null(draw_store)) {
        draw_store[[paste0("row_", nrow(df))]] <- current_draws
      }
    }

    # Exit edit mode
    editing(FALSE)
    edit_row_idx(NULL)

    updateActionButton(session, "calculate",      label = "Run Simulations")
    updateActionButton(session, "save_and_reset", label = "Save to Report & Reset")

  } else {
    # Simple append
    df <- dplyr::bind_rows(df, new_row)
    # Stash draws for the new row
    if (!is.null(draw_store)) {
      draw_store[[paste0("row_", nrow(df))]] <- current_draws
    }
  }

  # Store updated table
  saved_results(df)

  # --- 5. Update summary and reset UI
  summary_results(compute_summary(saved_results(), draw_store))

  results$impact <- results$offset <- results$npbv <- NULL

  reset_project_calc_inputs(session)
  disable("save_and_reset")

  session$sendCustomMessage("scrollToBottom", "now")

  print_saved_results(saved_results(), title = "SAVED RESULTS TABLE AFTER SAVE")

  return(df)
}

# * remove underscores in table column names
clean_names <- function(df) {
  if (is.null(df)) return(df)
  names(df) <- gsub("_", " ", names(df))
  df
}


# * Format mean with asymmetric prediction interval: "mean (P5, P95)"
fmt_pi <- function(m, p5, p95) {
  ifelse(is.na(m) | is.na(p5) | is.na(p95), "",
         sprintf("%.2f (%.2f, %.2f)", m, p5, p95))
}

# Backwards-compatible alias so any remaining fmt_pm references still work
fmt_pm <- fmt_pi

# Wrap NPBV text red if lower PI bound (P5) <= 0 — offset unlikely to cover impact
npbv_colorize <- function(mean, p5, p95, text) {
  ifelse(p5 <= 0,
         sprintf('<span class="npbv-alert">%s</span>', text),
         text)
}

prepare_saved_results_df <- function(df) {

  if (nrow(df) == 0) {
    return(df)
  }

  # Delete button
  delete_btns <- sprintf(
    '<button class="btn btn-sm btn-danger delete-btn" data-row="%s">Delete</button>',
    seq_len(nrow(df))
  )

  # Edit button
  edit_btns <- sprintf(
    '<button class="btn btn-sm btn-danger edit-btn" data-row="%s">Edit</button>',
    seq_len(nrow(df))
  )

  # Add columns
  df <- cbind(Delete = delete_btns, Edit = edit_btns, df)

  # Apply formatters + select columns
  df <- df %>%
    dplyr::mutate(
      Impact = fmt_pi(Impact_Mean, Impact_P5, Impact_P95),
      Offset = fmt_pi(Offset_Mean, Offset_P5, Offset_P95),
      NPBV   = npbv_colorize(
        NPBV_Mean, NPBV_P5, NPBV_P95,
        fmt_pi(NPBV_Mean, NPBV_P5, NPBV_P95)
      )
    ) %>%
    dplyr::select(
      Delete, Edit,
      biodiversity_type, biodiversity_component, biodiversity_attribute,
      measurement_unit,
      Impact, Offset, NPBV
    )

  df <- clean_names(df)

  df
}

make_saved_results_datatable <- function(df, edit_row_idx) {

  # Empty table case
  if (nrow(df) == 0) {
    return(DT::datatable(df))
  }

  col_labels <- c(
    "", "",                     # Delete, Edit
    "Biodiversity Type",
    "Component",
    "Attribute",
    "Measurement Unit",
    "Impact", "Offset", "NPBV"
  )

  js_idx <- ifelse(is.null(edit_row_idx), "null", edit_row_idx)

  DT::datatable(
    df,
    colnames = col_labels,
    escape = FALSE,
    selection = "none",
    options = list(
      dom = "t",
      paging = FALSE,
      columnDefs = list(
        list(targets = c(1,2), orderable = FALSE, searchable = FALSE)
      ),
      rowCallback = DT::JS(sprintf(
        "function(row, data, displayNum, displayIndex, dataIndex){
           var editIdx = %s;
           var thisIdx = dataIndex + 1;
           var $row = $(row);
           if (editIdx !== null && thisIdx === editIdx){
             $row.addClass('editing-row');
             $row.find('.edit-btn').text('EDITING');
           } else {
             $row.removeClass('editing-row');
             $row.find('.edit-btn').text('Edit');
           }
         }",
        js_idx
      ))
    ),
    callback = DT::JS("
      table.on('click', '.delete-btn', function() {
        Shiny.setInputValue('delete_row', this.getAttribute('data-row'), {priority:'event'});
      });
      table.on('click', '.edit-btn', function() {
        var $tr = $(this).closest('tr');
        table.$('tr').removeClass('editing-row');
        table.$('.edit-btn').text('Edit');
        $tr.addClass('editing-row');
        $(this).text('EDITING');
        var rowIdx = table.row($tr).index() + 1;
        Shiny.setInputValue('edit_row', rowIdx, {priority:'event'});
      });
    ")
  )
}




# ── Re-simulate draws from a saved row's inputs ─────────────────────────────
# Used on draft import to repopulate draw_store from persisted input values.
# Each row in saved_results contains all the input fields needed to re-run
# simulate_impact_scores(). We build a mock input list from those fields.
resimulate_row <- function(row_list, confidence_levels) {
  # row_list is a named list (one row of saved_results coerced via as.list)
  # simulate_impact_scores expects an input-like list with $ access
  mock_input <- row_list
  simulate_impact_scores(mock_input, confidence_levels)
}

# ── Re-index draw_store after a row deletion ─────────────────────────────────
# When row i is deleted, rows i+1..n shift down by one. The draw_store keys
# (row_1, row_2, ...) need to be re-indexed to match.
reindex_draw_store <- function(draw_store, deleted_row, old_nrow) {
  if (is.null(draw_store)) return(invisible(NULL))

  # Remove the deleted row's draws
  draw_store[[paste0("row_", deleted_row)]] <- NULL

  # Shift all keys above the deleted row down by one
  if (deleted_row < old_nrow) {
    for (i in (deleted_row + 1):old_nrow) {
      old_key <- paste0("row_", i)
      new_key <- paste0("row_", i - 1)
      draw_store[[new_key]] <- draw_store[[old_key]]
      draw_store[[old_key]] <- NULL
    }
  }
  invisible(NULL)
}

# ── Repopulate draw_store from saved_results after draft import ──────────────
# Loops through all rows, re-runs simulate_impact_scores for each, and stashes
# the draw vectors. Deterministic because simulate_impact_scores calls set.seed.
repopulate_draw_store <- function(df, draw_store, confidence_levels) {
  if (is.null(df) || nrow(df) == 0) return(invisible(NULL))

  for (i in seq_len(nrow(df))) {
    row_list <- as.list(df[i, , drop = FALSE])
    sim <- tryCatch(
      resimulate_row(row_list, confidence_levels),
      error = function(e) NULL
    )
    if (!is.null(sim)) {
      draw_store[[paste0("row_", i)]] <- sim
    }
  }
  invisible(NULL)
}


# build_saved_table_df <- function(df, idx, fmt_pm, npbv_colorize) {
#
#   if (nrow(df) == 0) {
#     return(list(
#       df = df,
#       labels = colnames(df)
#     ))
#   }
#
#   # --- Add Delete buttons
#   delete_btns <- sprintf(
#     '<button class="btn btn-sm btn-danger delete-btn" data-row="%s">Delete</button>',
#     seq_len(nrow(df))
#   )
#   df <- cbind(Delete = delete_btns, df)
#
#   # --- Add Edit buttons
#   edit_btns <- sprintf(
#     '<button class="btn btn-sm btn-danger edit-btn" data-row="%s">Edit</button>',
#     seq_len(nrow(df))
#   )
#   df <- cbind(Edit = edit_btns, df)
#
#   # --- Collapse mean + CI into single text fields
#   df <- df %>%
#     dplyr::mutate(
#       Impact = fmt_pm(Impact_Mean, Impact_CI),
#       Offset = fmt_pm(Offset_Mean, Offset_CI),
#       NPBV   = npbv_colorize(NPBV_Mean, NPBV_CI, fmt_pm(NPBV_Mean, NPBV_CI))
#     ) %>%
#     dplyr::select(
#       Delete, Edit,
#       biodiversity_type, biodiversity_component, biodiversity_attribute, measurement_unit,
#       Impact, Offset, NPBV
#     )
#
#   # --- Clean column headers
#   df <- clean_names(df)
#
#   # --- Labels
#   col_labels <- c(
#     "", "",                    # Delete, Edit
#     "Biodiversity Type",
#     "Component",
#     "Attribute",
#     "Measurement Unit",
#     "Impact", "Offset", "NPBV"
#   )
#
#   list(
#     df = df,
#     labels = col_labels,
#     idx = idx
#   )
# }


