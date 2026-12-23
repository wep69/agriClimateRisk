.acr_binary01 <- function(x, arg) {
  if (is.logical(x)) x <- as.integer(x)
  if (!is.numeric(x) || anyNA(x) || any(!is.finite(x)) || any(!x %in% c(0, 1))) {
    .acr_abort("{.arg {arg}} must contain only non-missing binary values 0/1 or FALSE/TRUE.")
  }
  as.integer(x)
}

.acr_auc_binary <- function(probability, observed) {
  ok <- is.finite(probability) & !is.na(observed)
  p <- probability[ok]
  y <- observed[ok]
  n1 <- sum(y == 1L)
  n0 <- sum(y == 0L)
  if (!n1 || !n0) return(NA_real_)
  r <- rank(p, ties.method = "average")
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

.acr_forecast_reference <- function(z, method) {
  n <- nrow(z)
  total <- sum(z$observed)
  if (method == "leave_one_out_climatology") {
    if (n < 2L) return(rep(NA_real_, n))
    return((total - z$observed) / (n - 1L))
  }
  rep(total / n, n)
}

.acr_exact_brier_decomposition <- function(probability, observed) {
  n <- length(probability)
  if (!n) return(c(reliability = NA_real_, resolution = NA_real_, uncertainty = NA_real_, residual = NA_real_))
  key <- format(probability, digits = 17, scientific = FALSE, trim = TRUE)
  sp <- split(seq_len(n), key)
  o_bar <- mean(observed)
  reliability <- 0
  resolution <- 0
  for (ii in sp) {
    w <- length(ii) / n
    p_bar <- mean(probability[ii])
    o_bin <- mean(observed[ii])
    reliability <- reliability + w * (p_bar - o_bin)^2
    resolution <- resolution + w * (o_bin - o_bar)^2
  }
  uncertainty <- o_bar * (1 - o_bar)
  bs <- mean((probability - observed)^2)
  c(
    reliability = reliability,
    resolution = resolution,
    uncertainty = uncertainty,
    residual = bs - (reliability - resolution + uncertainty)
  )
}

.acr_forecast_scores <- function(prob, group_by, reference, fair, min_cases) {
  key <- if (length(group_by)) .acr_group_key(prob, group_by) else rep("__all__", nrow(prob))
  sp <- split(seq_len(nrow(prob)), key)
  rows <- lapply(sp, function(ii) {
    z <- prob[ii, , drop = FALSE]
    ref <- .acr_forecast_reference(z, reference)
    bs_case <- (z$probability - z$observed)^2
    fair_case <- ifelse(z$n_members > 1L,
      bs_case - z$probability * (1 - z$probability) / (z$n_members - 1L),
      NA_real_)
    bs_ref_case <- (ref - z$observed)^2
    bs <- mean(bs_case)
    fair_bs <- if (isTRUE(fair) && any(is.finite(fair_case))) mean(fair_case[is.finite(fair_case)]) else NA_real_
    bs_ref <- if (any(is.finite(bs_ref_case))) mean(bs_ref_case[is.finite(bs_ref_case)]) else NA_real_
    dec <- .acr_exact_brier_decomposition(z$probability, z$observed)
    first <- if (length(group_by)) z[1, group_by, drop = FALSE] else data.frame(.row = 1)[FALSE, , drop = FALSE]
    out <- tibble::tibble(
      n_cases = nrow(z), prevalence = mean(z$observed), mean_members = mean(z$n_members),
      brier_score = bs,
      fair_brier_score = fair_bs,
      reference_brier_score = bs_ref,
      brier_skill_score = if (is.finite(bs_ref) && bs_ref > 0) 1 - bs / bs_ref else NA_real_,
      fair_brier_skill_score = if (isTRUE(fair) && is.finite(fair_bs) && is.finite(bs_ref) && bs_ref > 0) 1 - fair_bs / bs_ref else NA_real_,
      reliability_component = unname(dec[["reliability"]]),
      resolution_component = unname(dec[["resolution"]]),
      uncertainty_component = unname(dec[["uncertainty"]]),
      decomposition_residual = unname(dec[["residual"]]),
      roc_auc = .acr_auc_binary(z$probability, z$observed),
      sufficient_cases = nrow(z) >= min_cases
    )
    if (length(group_by)) cbind(first, out) else out
  })
  tibble::as_tibble(do.call(rbind, rows))
}

.acr_forecast_reliability <- function(prob, group_by, bins, conf) {
  gkey <- if (length(group_by)) .acr_group_key(prob, group_by) else rep("__all__", nrow(prob))
  gsp <- split(seq_len(nrow(prob)), gkey)
  rows <- list(); k <- 0L
  breaks <- seq(0, 1, length.out = bins + 1L)
  for (ii in gsp) {
    z <- prob[ii, , drop = FALSE]
    b <- cut(z$probability, breaks = breaks, include.lowest = TRUE, right = TRUE, labels = FALSE)
    for (bj in sort(unique(b[!is.na(b)]))) {
      jj <- which(b == bj)
      events <- sum(z$observed[jj])
      n <- length(jj)
      ci <- .acr_wilson(events, n, conf = conf)
      first <- if (length(group_by)) z[1, group_by, drop = FALSE] else NULL
      row <- tibble::tibble(
        bin = as.integer(bj), bin_lower = breaks[bj], bin_upper = breaks[bj + 1L],
        n = n, sharpness = n / nrow(z), forecast_probability = mean(z$probability[jj]),
        observed_frequency = events / n, lower = ci[1, "lower"], upper = ci[1, "upper"]
      )
      k <- k + 1L
      rows[[k]] <- if (length(group_by)) cbind(first, row) else row
    }
  }
  if (!length(rows)) return(tibble::tibble())
  tibble::as_tibble(do.call(rbind, rows))
}

.acr_forecast_roc <- function(prob, group_by, thresholds) {
  gkey <- if (length(group_by)) .acr_group_key(prob, group_by) else rep("__all__", nrow(prob))
  gsp <- split(seq_len(nrow(prob)), gkey)
  rows <- list(); k <- 0L
  for (ii in gsp) {
    z <- prob[ii, , drop = FALSE]
    auc <- .acr_auc_binary(z$probability, z$observed)
    th <- if (is.null(thresholds)) sort(unique(c(0, z$probability, 1)), decreasing = TRUE) else sort(unique(thresholds), decreasing = TRUE)
    for (t in th) {
      action <- z$probability >= t
      tp <- sum(action & z$observed == 1L); fp <- sum(action & z$observed == 0L)
      fn <- sum(!action & z$observed == 1L); tn <- sum(!action & z$observed == 0L)
      first <- if (length(group_by)) z[1, group_by, drop = FALSE] else NULL
      row <- tibble::tibble(
        threshold = t, hit_rate = if (tp + fn) tp / (tp + fn) else NA_real_,
        false_alarm_rate = if (fp + tn) fp / (fp + tn) else NA_real_,
        true_positive = tp, false_positive = fp, false_negative = fn, true_negative = tn,
        auc = auc
      )
      k <- k + 1L
      rows[[k]] <- if (length(group_by)) cbind(first, row) else row
    }
  }
  if (!length(rows)) return(tibble::tibble())
  tibble::as_tibble(do.call(rbind, rows))
}

.acr_forecast_calibration <- function(prob, group_by, min_cases) {
  gkey <- if (length(group_by)) .acr_group_key(prob, group_by) else rep("__all__", nrow(prob))
  gsp <- split(seq_len(nrow(prob)), gkey)
  rows <- lapply(gsp, function(ii) {
    z <- prob[ii, , drop = FALSE]
    first <- if (length(group_by)) z[1, group_by, drop = FALSE] else NULL
    can_fit <- nrow(z) >= min_cases && length(unique(z$observed)) == 2L && length(unique(z$probability)) > 1L
    intercept <- slope <- NA_real_; converged <- FALSE
    if (can_fit) {
      pp <- pmin(1 - 1e-6, pmax(1e-6, z$probability))
      dd <- data.frame(y = z$observed, lp = stats::qlogis(pp))
      fit <- tryCatch(suppressWarnings(stats::glm(y ~ lp, data = dd, family = stats::binomial())), error = function(e) NULL)
      if (!is.null(fit) && length(stats::coef(fit)) == 2L) {
        cf <- stats::coef(fit)
        intercept <- unname(cf[[1L]]); slope <- unname(cf[[2L]])
        converged <- isTRUE(fit$converged) && all(is.finite(c(intercept, slope)))
      }
    }
    row <- tibble::tibble(n_cases = nrow(z), intercept = intercept, slope = slope, converged = converged,
      ideal_intercept = 0, ideal_slope = 1, diagnostic_only = TRUE)
    if (length(group_by)) cbind(first, row) else row
  })
  tibble::as_tibble(do.call(rbind, rows))
}

.acr_forecast_decisions <- function(prob, group_by, thresholds, cost_loss) {
  if (is.null(thresholds) || !length(thresholds)) return(tibble::tibble())
  gkey <- if (length(group_by)) .acr_group_key(prob, group_by) else rep("__all__", nrow(prob))
  gsp <- split(seq_len(nrow(prob)), gkey)
  has_value <- !is.null(cost_loss)
  if (has_value) {
    if (!is.list(cost_loss) || !all(c("cost", "loss") %in% names(cost_loss))) .acr_abort("{.arg cost_loss} must be NULL or a list with numeric `cost` and `loss`.")
    C <- as.numeric(cost_loss$cost); L <- as.numeric(cost_loss$loss)
    if (length(C) != 1L || length(L) != 1L || !is.finite(C) || !is.finite(L) || C < 0 || L <= 0 || C >= L) .acr_abort("`cost_loss$cost` must satisfy 0 <= cost < loss, with finite `loss > 0`.")
  } else C <- L <- NA_real_
  rows <- list(); k <- 0L
  for (ii in gsp) {
    z <- prob[ii, , drop = FALSE]
    event_rate <- mean(z$observed)
    for (t in sort(unique(thresholds))) {
      action <- z$probability >= t
      tp <- sum(action & z$observed == 1L); fp <- sum(action & z$observed == 0L)
      fn <- sum(!action & z$observed == 1L); tn <- sum(!action & z$observed == 0L)
      n <- nrow(z)
      expense <- reference_expense <- perfect_expense <- value <- NA_real_
      if (has_value) {
        expense <- C * (tp + fp) / n + L * fn / n
        reference_expense <- min(C, L * event_rate)
        perfect_expense <- C * event_rate
        den <- reference_expense - perfect_expense
        value <- if (is.finite(den) && den > 0) (reference_expense - expense) / den else NA_real_
      }
      first <- if (length(group_by)) z[1, group_by, drop = FALSE] else NULL
      row <- tibble::tibble(
        threshold = t, n_cases = n, action_rate = mean(action),
        hit_rate = if (tp + fn) tp / (tp + fn) else NA_real_,
        false_alarm_rate = if (fp + tn) fp / (fp + tn) else NA_real_,
        precision = if (tp + fp) tp / (tp + fp) else NA_real_,
        accuracy = (tp + tn) / n,
        expense = expense, climatology_expense = reference_expense,
        perfect_expense = perfect_expense, relative_economic_value = value
      )
      k <- k + 1L
      rows[[k]] <- if (length(group_by)) cbind(first, row) else row
    }
  }
  if (!length(rows)) return(tibble::tibble())
  tibble::as_tibble(do.call(rbind, rows))
}

#' Verify probabilistic agroclimatic event forecasts with hindcasts
#'
#' Converts ensemble-member binary agroclimatic outcomes into forecast
#' probabilities and verifies them against observed event outcomes. The event
#' definition should already encode the relevant crop, cultivar, phenological
#' stage, sowing date, hazard, and lead time. The function verifies forecast
#' quality; it does not retrieve seasonal forecasts or infer agronomic benefit
#' from meteorological skill.
#'
#' @param forecast A data frame with one row per hindcast ensemble member and
#'   verification case.
#' @param observed A data frame with one observed binary outcome per case and
#'   verification stratum.
#' @param case Name of the verification-case column in both tables.
#' @param member Name of the ensemble-member column in `forecast`.
#' @param event Name of the binary member-event column in `forecast`.
#' @param observed_event Name of the binary verifying-event column in `observed`.
#' @param group_by Character vector of common stratification columns. `NULL`
#'   auto-detects common columns among `hazard_id`, `stage_id`, `sowing_key`,
#'   and `lead`.
#' @param reference Reference probability for Brier Skill Score: leave-one-out
#'   climatology or in-sample climatology.
#' @param fair Apply the finite-ensemble fair Brier correction when at least
#'   two members are available.
#' @param reliability_bins Number of fixed probability bins for the reliability
#'   diagram table.
#' @param roc_thresholds Optional probability thresholds for ROC diagnostics.
#' @param decision_thresholds Optional thresholds for decision diagnostics.
#' @param cost_loss Optional list with `cost` and `loss`. Relative economic
#'   value assumes a binary protective action that completely avoids the loss
#'   when taken before an event.
#' @param conf Confidence level for Wilson intervals in reliability bins.
#' @param min_cases Minimum cases used as a sufficiency flag and for calibration
#'   slope/intercept diagnostics.
#' @return An `acr_forecast` object with probabilities, Brier/fair-Brier skill,
#'   reliability, ROC/AUC, calibration diagnostics, and optional decision value.
#' @export
#' @seealso [climaterisk_probability()], [climaterisk_conformal()]
#'   Extended executable examples are installed in
#'   `inst/examples/climaterisk_forecast.R`.
#' @references
#'
#'   Brier, G. W. (1950). Verification of forecasts expressed in
#'   terms of probability. Monthly Weather Review, 78(1), 1-3.
#'
#'   Hanley, J. A. and McNeil, B. J. (1982). The meaning and use
#'   of the area under a receiver operating characteristic (ROC) curve.
#'   Radiology, 143(1), 29-36.
#'
#'   Wilson, E. B. (1927). Probable inference, the law of
#'   succession, and statistical inference. Journal of the American
#'   Statistical Association, 22(158), 209-212.
#' @examples
#'
#' fc <- read.csv(system.file("extdata", "acr_demo_hindcast.csv",
#'                            package = "agriClimateRisk"))
#' obs <- read.csv(system.file("extdata",
#'                             "acr_demo_hindcast_obs.csv",
#'                             package = "agriClimateRisk"))
#' skill <- climaterisk_forecast(
#'   fc[fc$hazard_id == "heat35", ],
#'   obs[obs$hazard_id == "heat35", ],
#'   group_by = c("hazard_id", "stage_id", "sowing_key", "lead"))
#' summary(skill)
climaterisk_forecast <- function(
  forecast,
  observed,
  case = "case_id",
  member = "member",
  event = "occurred",
  observed_event = "observed",
  group_by = NULL,
  reference = c("leave_one_out_climatology", "climatology"),
  fair = TRUE,
  reliability_bins = 5L,
  roc_thresholds = NULL,
  decision_thresholds = seq(0, 1, by = 0.1),
  cost_loss = NULL,
  conf = 0.95,
  min_cases = 10L
) {
  if (!is.data.frame(forecast) || !is.data.frame(observed)) .acr_abort("{.arg forecast} and {.arg observed} must be data frames.")
  reference <- .acr_match_arg(reference, c("leave_one_out_climatology", "climatology"), "reference")
  if (!is.numeric(reliability_bins) || length(reliability_bins) != 1L || is.na(reliability_bins) || reliability_bins < 2 || reliability_bins != as.integer(reliability_bins)) .acr_abort("{.arg reliability_bins} must be an integer >= 2.")
  reliability_bins <- as.integer(reliability_bins)
  if (!is.numeric(conf) || length(conf) != 1L || !is.finite(conf) || conf <= 0 || conf >= 1) .acr_abort("{.arg conf} must be between 0 and 1.")
  if (!is.numeric(min_cases) || length(min_cases) != 1L || is.na(min_cases) || min_cases < 2 || min_cases != as.integer(min_cases)) .acr_abort("{.arg min_cases} must be an integer >= 2.")
  min_cases <- as.integer(min_cases)
  for (nm in c(case, member, event)) if (!nm %in% names(forecast)) .acr_abort("Missing {.field {nm}} in {.arg forecast}.")
  for (nm in c(case, observed_event)) if (!nm %in% names(observed)) .acr_abort("Missing {.field {nm}} in {.arg observed}.")

  defaults <- c("hazard_id", "stage_id", "sowing_key", "lead")
  if (is.null(group_by)) group_by <- defaults[defaults %in% names(forecast) & defaults %in% names(observed)]
  if (!is.character(group_by) || anyNA(group_by)) .acr_abort("{.arg group_by} must be NULL or a character vector.")
  if (any(group_by %in% c(case, member, event, observed_event))) .acr_abort("{.arg group_by} must contain stratification columns, not case/member/event columns.")
  one_sided <- group_by[xor(group_by %in% names(forecast), group_by %in% names(observed))]
  if (length(one_sided)) .acr_abort("Grouping columns must exist in both forecast and observed tables: {paste(one_sided, collapse=', ')}.")
  miss_group <- setdiff(group_by, intersect(names(forecast), names(observed)))
  if (length(miss_group)) .acr_abort("Missing grouping columns: {paste(miss_group, collapse=', ')}.")

  fc <- as.data.frame(forecast, stringsAsFactors = FALSE)
  ob <- as.data.frame(observed, stringsAsFactors = FALSE)
  fc$.case_id <- as.character(fc[[case]])
  fc$.member <- as.character(fc[[member]])
  fc$.occurred <- .acr_binary01(fc[[event]], event)
  ob$.case_id <- as.character(ob[[case]])
  ob$.observed <- .acr_binary01(ob[[observed_event]], observed_event)
  if (anyNA(fc$.case_id) || any(!nzchar(fc$.case_id)) || anyNA(fc$.member) || any(!nzchar(fc$.member))) .acr_abort("Case and member identifiers must be non-missing, non-empty values.")
  if (anyNA(ob$.case_id) || any(!nzchar(ob$.case_id))) .acr_abort("Observed case identifiers must be non-missing and non-empty.")

  member_keys <- c(".case_id", group_by, ".member")
  if (anyDuplicated(.acr_group_key(fc, member_keys))) .acr_abort("Each ensemble member must occur at most once per case and verification stratum.")
  obs_keys <- c(".case_id", group_by)
  if (anyDuplicated(.acr_group_key(ob, obs_keys))) .acr_abort("Observed outcomes must have exactly one row per case and verification stratum.")

  fk <- .acr_group_key(fc, obs_keys)
  fsp <- split(seq_len(nrow(fc)), fk)
  prob_rows <- lapply(fsp, function(ii) {
    z <- fc[ii, , drop = FALSE]
    first <- z[1, c(".case_id", group_by), drop = FALSE]
    p_hat <- mean(z$.occurred)
    cbind(first, tibble::tibble(n_members = nrow(z), event_members = sum(z$.occurred), probability = p_hat,
      mc_se = sqrt(p_hat*(1-p_hat)/nrow(z)),
      mc_se_definition = "finite_ensemble_binomial_se_sqrt(p(1-p)/n_members)"))
  })
  prob <- tibble::as_tibble(do.call(rbind, prob_rows))
  prob$.join_key <- .acr_group_key(prob, obs_keys)
  ob$.join_key <- .acr_group_key(ob, obs_keys)
  idx <- match(prob$.join_key, ob$.join_key)
  if (anyNA(idx)) {
    missing_cases <- unique(prob$.case_id[is.na(idx)])
    .acr_abort("Observed outcomes are missing for forecast cases: {paste(head(missing_cases, 8), collapse=', ')}.")
  }
  prob$observed <- ob$.observed[idx]
  extra_observed <- sum(!ob$.join_key %in% prob$.join_key)
  prob$.join_key <- NULL

  group_key <- if (length(group_by)) .acr_group_key(prob, group_by) else rep("__all__", nrow(prob))
  sp <- split(seq_len(nrow(prob)), group_key)
  refp <- rep(NA_real_, nrow(prob))
  for (ii in sp) refp[ii] <- .acr_forecast_reference(prob[ii, , drop = FALSE], reference)
  prob$reference_probability <- refp
  prob$brier_case <- (prob$probability - prob$observed)^2
  prob$fair_brier_case <- if (isTRUE(fair)) ifelse(prob$n_members > 1L,
    prob$brier_case - prob$probability * (1 - prob$probability) / (prob$n_members - 1L), NA_real_) else NA_real_
  prob$reference_brier_case <- (prob$reference_probability - prob$observed)^2

  scores <- .acr_forecast_scores(prob, group_by, reference, fair, min_cases)
  reliability <- .acr_forecast_reliability(prob, group_by, reliability_bins, conf)
  roc <- .acr_forecast_roc(prob, group_by, roc_thresholds)
  calibration <- .acr_forecast_calibration(prob, group_by, min_cases)
  decisions <- .acr_forecast_decisions(prob, group_by, decision_thresholds, cost_loss)

  insufficient <- if (nrow(scores)) sum(!scores$sufficient_cases) else 0L
  if (insufficient) .acr_warn("{insufficient} verification stratum/strata contain fewer than {.val {min_cases}} cases; skill estimates should be treated cautiously.")

  .acr_new_s3(
    "acr_forecast",
    probabilities = prob,
    scores = scores,
    reliability = reliability,
    roc = roc,
    calibration = calibration,
    decisions = decisions,
    definitions = list(
      case = case, member = member, event = event, observed_event = observed_event,
      group_by = group_by, reference = reference, fair = isTRUE(fair),
      reliability_bins = reliability_bins, conf = conf, min_cases = min_cases,
      cost_loss = cost_loss,
      semantics = "Binary stage/crop-aware agroclimatic event verification; forecast skill is not automatically agronomic value."
    ),
    diagnostics = list(
      n_member_rows = nrow(fc), n_observed_rows = nrow(ob), n_cases = nrow(prob),
      extra_observed_rows = extra_observed,
      finite_ensemble_correction = isTRUE(fair),
      calibration = "diagnostic intercept/slope only; no probability recalibration is applied",
      runtime_validation = "pending local final validation"
    ),
    provenance = .acr_provenance("climaterisk_forecast", .acr_hash(list(forecast, observed)))
  )
}

#' @exportS3Method
print.acr_forecast <- function(x, ...) {
  ok <- is.finite(x$scores$brier_skill_score)
  skill <- if (any(ok)) stats::weighted.mean(x$scores$brier_skill_score[ok], x$scores$n_cases[ok]) else NA_real_
  .acr_compact_print(x, "acr_forecast", c(
    paste0("verification cases: ", nrow(x$probabilities)),
    paste0("strata: ", nrow(x$scores)),
    paste0("case-weighted mean Brier skill: ", if (is.finite(skill)) format(round(skill, 3), nsmall = 3) else "NA",
           " (", sum(ok), "/", nrow(x$scores), " strata with finite BSS; ",
           sum(!ok), " omitted as NA)"),
    paste0("reference: ", x$definitions$reference)
  ))
}

#' @exportS3Method
summary.acr_forecast <- function(object, ...) object$scores
#' @exportS3Method
as.data.frame.acr_forecast <- function(x, row.names = NULL, optional = FALSE, ...) as.data.frame(x$scores, row.names = row.names, optional = optional)
