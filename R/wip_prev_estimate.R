#' @title Prevalence Estimates
#' @description
#' Produce estimates of prevalence proportions, optionally directly adjusted.
#' @eval codedoc::pkg_doc_fun("popEpi::prev_estimate")
#' @inheritParams prop_estimate
#' @examples
#' # popEpi::prev_estimate
#'
#' # this data.table::setDTthreads call is included here only to
#' # conform to the CRAN submission requirement to only use at most 2
#' # threads. you do not need to set this to use popEpi.
#' # however some long calculations may benefit from using more threads.
#' data.table::setDTthreads(2L)
#'
#' dt <- data.table::CJ(
#'   sex = 0:1,
#'   year = 2001:2002,
#'   age_group = 1:18
#' )
#' dt[j = "n_at_risk" := rpois(n = .N, lambda = 10000)]
#' dt[j = "n_prev" := rbinom(n = .N, size = n_at_risk, prob = 0.01)]
#' dt[j = "n_cens" := rpois(n = .N, lambda = 5)]
#' dt[j = "n_prev_eff" := n_prev + runif(n = .N, min = 0, max = n_cens)]
#'
#' # both n_prev and n_prev_eff
#' pdt_1 <- popEpi::prev_estimate(
#'   dt = dt,
#'   stratum_col_nms = c("sex", "year", "age_group")
#' )
#' stopifnot(
#'   c("sex", "year", "age_group") %in% names(pdt_1),
#'   c("n_prev", "n_prev_eff", "n_cens", "n_at_risk") %in% names(pdt_1),
#'   # n_cens comes after n_prev and n_prev_eff, as in prev_lexis output
#'   names(pdt_1)[4:6] == c("n_prev", "n_prev_eff", "n_cens"),
#'   all.equal(pdt_1[["n_cens"]], dt[["n_cens"]]),
#'   c("p_prev", "p_prev_se", "p_prev_eff", "p_prev_eff_se") %in% names(pdt_1),
#'   all.equal(pdt_1[["p_prev"]], pdt_1[["n_prev"]] / pdt_1[["n_at_risk"]]),
#'   all.equal(
#'     pdt_1[["p_prev_eff_se"]],
#'     sqrt(
#'       pdt_1[["p_prev_eff"]] * (1 - pdt_1[["p_prev_eff"]]) /
#'         pdt_1[["n_at_risk"]]
#'     )
#'   )
#' )
#'
#' # only n_prev
#' pdt_2 <- popEpi::prev_estimate(
#'   dt = dt[j = .SD, .SDcols = c("sex", "year", "age_group", "n_prev", "n_at_risk")],
#'   stratum_col_nms = c("sex", "year", "age_group")
#' )
#' stopifnot(
#'   c("p_prev", "p_prev_se") %in% names(pdt_2),
#'   !"p_prev_eff" %in% names(pdt_2),
#'   # n_cens was not in input so it is not in output
#'   !"n_cens" %in% names(pdt_2)
#' )
#'
#' # only n_prev_eff
#' pdt_3 <- popEpi::prev_estimate(
#'   dt = dt[j = .SD, .SDcols = c("sex", "year", "age_group", "n_prev_eff", "n_at_risk")],
#'   stratum_col_nms = c("sex", "year", "age_group")
#' )
#' stopifnot(
#'   c("p_prev_eff", "p_prev_eff_se") %in% names(pdt_3),
#'   !"p_prev" %in% names(pdt_3)
#' )
#'
#' # direct adjusting by age group using the world standard population
#' # (2000 edition) in 5-year age groups
#' wdt <- data.table::data.table(
#'   age_group = 1:18,
#'   weight = c(
#'     0.088569,
#'     0.08687,
#'     0.08597,
#'     0.08467,
#'     0.082171,
#'     0.079272,
#'     0.076073,
#'     0.071475,
#'     0.065877,
#'     0.060379,
#'     0.053681,
#'     0.045484,
#'     0.037187,
#'     0.02959,
#'     0.022092,
#'     0.015195,
#'     0.009097,
#'     0.006348
#'   )
#' )
#' pdt_4 <- popEpi::prev_estimate(
#'   dt = dt,
#'   stratum_col_nms = c("sex", "year", "age_group"),
#'   weight_dt = wdt
#' )
#' stopifnot(
#'   c("sex", "year") %in% names(pdt_4),
#'   !"age_group" %in% names(pdt_4),
#'   nrow(pdt_4) == 4L,
#'   paste0("p_prev_da", c("", "_se", "_lo", "_hi")) %in% names(pdt_4),
#'   paste0("p_prev_eff_da", c("", "_se", "_lo", "_hi")) %in% names(pdt_4),
#'   # n_cens has been summed over the adjusting column age_group
#'   all.equal(
#'     pdt_4[["n_cens"]],
#'     dt[j = list(n_cens = sum(n_cens)), keyby = c("sex", "year")][["n_cens"]]
#'   )
#' )
#'
#' # invalid input: neither n_prev nor n_prev_eff
#' stopifnot(inherits(
#'   tryCatch(
#'     popEpi::prev_estimate(
#'       dt = dt[j = .SD, .SDcols = c("sex", "year", "age_group", "n_at_risk")],
#'       stratum_col_nms = c("sex", "year", "age_group")
#'     ),
#'     error = function(e) e
#'   ),
#'   "error"
#' ))
#'
prev_estimate <- function(
  dt,
  stratum_col_nms,
  weight_dt = NULL,
  conf_lvls = 0.95,
  conf_methods = "log"
) {
  # @codedoc_comment_block news("popEpi::prev_estimate", "2026-12-03", "0.6.0")
  # New function `prev_estimate` for estimating prevalence proportions,
  # optionally directly adjusted. A wrapper for `prop_estimate`.
  # The output includes `n_cens` if it was included in input `dt`. It is
  # summed over adjusting columns if direct adjusting was performed.
  # @codedoc_comment_block news("popEpi::prev_estimate", "2026-12-03", "0.6.0")

  #' @param dt `[data.table]` (no default)
  #'
  #' A `data.table` containing column `n_at_risk` and one or both of
  #' columns `n_prev` and `n_prev_eff`, by stratifying columns
  #' `stratum_col_nms`. It may optionally contain column `n_cens`, the number
  #' of censored records, which is then also included in the output. E.g. the output of `[prev_lexis]` when it was
  #' called with `n_at_risk_dt`.
  #' This object must contain every possible stratum combination of your
  #' stratifying columns. For instance every age group must be included in `dt`
  #' even if their count column values are zero. This is necessary for the
  #' correct direct adjusting.
  stopifnot(
    data.table::is.data.table(dt),
    "n_at_risk" %in% names(dt),
    any(c("n_prev", "n_prev_eff") %in% names(dt))
  )
  if ("n_cens" %in% names(dt)) {
    stopifnot(
      !is.na(dt[["n_cens"]]),
      dt[["n_cens"]] >= 0
    )
  }
  # @codedoc_comment_block popEpi::prev_estimate
  # `popEpi::prev_estimate` is a wrapper for `[prop_estimate]`.
  # It performs the following steps:
  #
  # - Require that `dt` contains column `n_at_risk` and one or both of
  #   columns `n_prev` and `n_prev_eff`.
  # - Call `[prop_estimate]` with
  #   `count_col_nms = intersect(c("n_prev", "n_prev_eff"), names(dt))` and
  #   `n_at_risk_col_nms = "n_at_risk"`. Other arguments are passed as-is.
  #   Therefore the output contains proportion columns `p_prev` and/or
  #   `p_prev_eff` (with suffix `_da` if direct adjusting was performed)
  #   and their standard errors and confidence intervals.
  # - If `dt` contains column `n_cens`, the number of censored records
  #   (as in the output of `[prev_lexis]`), it is summed by the output strata
  #   and added into the output. If direct adjusting was performed, this means
  #   that `n_cens` is summed over the adjusting columns, e.g. over age groups,
  #   just like the count columns and `n_at_risk`.
  # @codedoc_comment_block popEpi::prev_estimate
  #' @return
  #' Returns a `data.table` with columns of strata, `n_prev` and/or
  #' `n_prev_eff`, `n_cens` (if it was in `dt`), `n_at_risk`, and prevalence
  #' proportions. See `[prop_estimate]`.
  out <- prop_estimate(
    dt = dt,
    stratum_col_nms = stratum_col_nms,
    count_col_nms = intersect(c("n_prev", "n_prev_eff"), names(dt)),
    n_at_risk_col_nms = "n_at_risk",
    weight_dt = weight_dt,
    conf_lvls = conf_lvls,
    conf_methods = conf_methods
  )
  if ("n_cens" %in% names(dt)) {
    adjust_col_nms <- names(weight_dt)[!grepl("^weight", names(weight_dt))]
    output_stratum_col_nms <- setdiff(stratum_col_nms, adjust_col_nms)
    n_cens_dt <- dt[
      j = list(n_cens = sum(.SD[["n_cens"]])),
      .SDcols = "n_cens",
      keyby = eval(output_stratum_col_nms)
    ]
    dt_join_assign__(
      x = out,
      i = n_cens_dt,
      on = output_stratum_col_nms,
      x_col_nms = "n_cens"
    )
    data.table::setcolorder(
      x = out,
      neworder = c(
        intersect(
          c(output_stratum_col_nms, "n_prev", "n_prev_eff"),
          names(out)
        ),
        "n_cens"
      )
    )
  }
  return(out[])
}
