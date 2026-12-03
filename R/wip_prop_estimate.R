#' @title Proportion Estimates
#' @description
#' Produce estimates of proportions, optionally directly adjusted.
#' @eval codedoc::pkg_doc_fun("popEpi::prop_estimate")
#' @examples
#' # popEpi::prop_estimate
#'
#' # this data.table::setDTthreads call is included here only to
#' # conform to the CRAN submission requirement to only use at most 2
#' # threads. you do not need to set this to use popEpi.
#' # however some long calculations may benefit from using more threads.
#' data.table::setDTthreads(2L)
#'
#' dt <- data.table::CJ(
#'   cancer_type = c("brain", "lung"),
#'   sex = 0:1,
#'   year = 2001:2002,
#'   age_group = 1:18
#' )
#' dt[j = "n_at_risk" := rpois(n = .N, lambda = 1000)]
#' dt[j = "n_alive" := rbinom(n = .N, size = n_at_risk, prob = 0.8)]
#' dt[j = "n_cured" := rbinom(n = .N, size = n_at_risk, prob = 0.5)]
#'
#' pdt_1 <- popEpi::prop_estimate(
#'   dt = dt,
#'   stratum_col_nms = c("cancer_type", "sex", "year", "age_group"),
#'   count_col_nms = c("n_alive", "n_cured"),
#'   n_at_risk_col_nms = "n_at_risk",
#'   weight_dt = NULL
#' )
#' stopifnot(
#'   c("cancer_type", "sex", "year", "age_group") %in% names(pdt_1),
#'   c("n_alive", "n_cured", "n_at_risk") %in% names(pdt_1),
#'   c("p_alive", "p_alive_se", "p_cured", "p_cured_se") %in% names(pdt_1),
#'   all.equal(pdt_1[["p_alive"]], pdt_1[["n_alive"]] / pdt_1[["n_at_risk"]]),
#'   all.equal(
#'     pdt_1[["p_alive_se"]],
#'     sqrt(pdt_1[["p_alive"]] * (1 - pdt_1[["p_alive"]]) / pdt_1[["n_at_risk"]])
#'   )
#' )
#'
#' # one n_at_risk column per count column
#' dt[j = "n_at_risk_2" := n_at_risk * 2L]
#' pdt_2 <- popEpi::prop_estimate(
#'   dt = dt,
#'   stratum_col_nms = c("cancer_type", "sex", "year", "age_group"),
#'   count_col_nms = c("n_alive", "n_cured"),
#'   n_at_risk_col_nms = c("n_at_risk", "n_at_risk_2"),
#'   weight_dt = NULL
#' )
#' stopifnot(
#'   c("n_at_risk", "n_at_risk_2") %in% names(pdt_2),
#'   all.equal(pdt_2[["p_cured"]], pdt_2[["n_cured"]] / pdt_2[["n_at_risk_2"]])
#' )
#'
#' # world standard population, 2000 edition and 1966 edition, in 5-year age groups
#' wdt_world <- data.table::data.table(
#'   age_group = 1:18,
#'   weight_world_1966 = c(
#'     0.12,
#'     0.1,
#'     0.09,
#'     0.09,
#'     0.08,
#'     0.08,
#'     0.06,
#'     0.06,
#'     0.06,
#'     0.06,
#'     0.05,
#'     0.04,
#'     0.04,
#'     0.03,
#'     0.02,
#'     0.01,
#'     0.005,
#'     0.005
#'   ),
#'   weight_world_2000 = c(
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
#'
#' # one weight column only
#' pdt_3 <- popEpi::prop_estimate(
#'   dt = dt,
#'   stratum_col_nms = c("cancer_type", "sex", "year", "age_group"),
#'   count_col_nms = "n_alive",
#'   n_at_risk_col_nms = "n_at_risk",
#'   weight_dt = data.table::data.table(
#'     age_group = wdt_world[["age_group"]],
#'     weight = wdt_world[["weight_world_2000"]]
#'   )
#' )
#' stopifnot(
#'   c("cancer_type", "sex", "year") %in% names(pdt_3),
#'   !"age_group" %in% names(pdt_3),
#'   c("n_alive", "n_at_risk", "p_alive_da", "p_alive_da_se") %in% names(pdt_3),
#'   pdt_3[["p_alive_da"]] >= 0,
#'   pdt_3[["p_alive_da"]] <= 1
#' )
#'
#' # multiple weight columns
#' pdt_4 <- popEpi::prop_estimate(
#'   dt = dt,
#'   stratum_col_nms = c("cancer_type", "sex", "year", "age_group"),
#'   count_col_nms = "n_alive",
#'   n_at_risk_col_nms = "n_at_risk",
#'   weight_dt = wdt_world
#' )
#' stopifnot(
#'   c("cancer_type", "sex", "year") %in% names(pdt_4),
#'   !"age_group" %in% names(pdt_4),
#'   "n_at_risk" %in% names(pdt_4),
#'   c(
#'     "p_alive_world_1966", "p_alive_world_1966_se",
#'     "p_alive_world_2000", "p_alive_world_2000_se"
#'   ) %in% names(pdt_4)
#' )
#'
#' # invalid input: count exceeds n_at_risk
#' bad_dt <- data.table::copy(dt)
#' bad_dt[1L, "n_alive" := n_at_risk + 1L]
#' stopifnot(inherits(
#'   tryCatch(
#'     popEpi::prop_estimate(
#'       dt = bad_dt,
#'       stratum_col_nms = c("cancer_type", "sex", "year", "age_group"),
#'       count_col_nms = "n_alive",
#'       n_at_risk_col_nms = "n_at_risk"
#'     ),
#'     error = function(e) e
#'   ),
#'   "error"
#' ))
#'
prop_estimate <- function(
  dt,
  stratum_col_nms,
  count_col_nms,
  n_at_risk_col_nms,
  weight_dt = NULL,
  conf_lvls = 0.95,
  conf_methods = "identity"
) {
  # @codedoc_comment_block news("popEpi::prop_estimate", "2026-12-03", "0.6.0")
  # New function `prop_estimate` for estimating proportions, optionally
  # directly adjusted.
  # @codedoc_comment_block news("popEpi::prop_estimate", "2026-12-03", "0.6.0")

  #' @param dt `[data.table]` (no default)
  #'
  #' A `data.table` containing columns of counts (`count_col_nms`) and
  #' numbers at risk (`n_at_risk_col_nms`) by stratifying columns
  #' `stratum_col_nms`.
  #' This object must contain every possible stratum combination of your
  #' stratifying columns. For instance every age group must be included in `dt`
  #' even if their count column values are zero. This is necessary for the
  #' correct direct adjusting.
  stopifnot(
    data.table::is.data.table(dt),
    #' @param stratum_col_nms `[character]` (no default)
    #'
    #' Names of stratifying columns in `dt`. E.g.
    #' `c("sex", "age_group", "year")`.
    stratum_col_nms %in% names(dt),
    !duplicated(dt, by = stratum_col_nms),
    #' @param count_col_nms `[character]` (no default)
    #'
    #' Names of count columns in `dt`. E.g.
    #' `c("n_alive", "n_cured")`. These are the numerators of the proportions.
    is.character(count_col_nms),
    length(count_col_nms) >= 1L,
    !duplicated(count_col_nms),
    count_col_nms %in% names(dt),
    #' @param n_at_risk_col_nms `[character]` (no default)
    #'
    #' Names of columns in `dt` containing numbers at risk, i.e. the
    #' denominators of the proportions. Must be either of length one, in which
    #' case the same column is used for every element of `count_col_nms`, or
    #' of length `length(count_col_nms)`, in which case
    #' `n_at_risk_col_nms[i]` is used for `count_col_nms[i]`.
    is.character(n_at_risk_col_nms),
    length(n_at_risk_col_nms) %in% c(1L, length(count_col_nms)),
    n_at_risk_col_nms %in% names(dt),
    !n_at_risk_col_nms %in% count_col_nms,
    !n_at_risk_col_nms %in% stratum_col_nms,
    !count_col_nms %in% stratum_col_nms
  )
  if (length(n_at_risk_col_nms) == 1L) {
    n_at_risk_col_nms <- rep(n_at_risk_col_nms, length(count_col_nms))
  }
  names(n_at_risk_col_nms) <- count_col_nms
  uniq_n_at_risk_col_nms <- unique(n_at_risk_col_nms)
  for (n_at_risk_col_nm in uniq_n_at_risk_col_nms) {
    eval(substitute(
      stopifnot(
        !is.na(dt[[n_at_risk_col_nm]]),
        dt[[n_at_risk_col_nm]] >= 0
      ),
      list(n_at_risk_col_nm = n_at_risk_col_nm)
    ))
  }
  for (count_col_nm in count_col_nms) {
    eval(substitute(
      stopifnot(
        !is.na(dt[[count_col_nm]]),
        dt[[count_col_nm]] >= 0,
        dt[[count_col_nm]] <= dt[[n_at_risk_col_nm]]
      ),
      list(
        count_col_nm = count_col_nm,
        n_at_risk_col_nm = n_at_risk_col_nms[[count_col_nm]]
      )
    ))
  }
  #' @param weight_dt `[NULL, data.table]` (default `NULL`)
  #'
  #' Optional `data.table` of direct adjusting weights passed to
  #' `[directadjusting::directly_adjusted_estimates]`. The stratifying columns
  #' of this table must be found also in `dt` and will be used for adjusting.
  #' E.g. `data.table::data.table(age_group = 1:18, weight = some_values)`.
  assert_is_arg_weight_dt(
    weight_dt,
    dt = dt,
    allowed = c("NULL", "data.table")
  )
  adjust_col_nms <- names(weight_dt)[!grepl("^weight", names(weight_dt))]
  dt <- data.table::setDT(as.list(dt)[c(
    stratum_col_nms,
    count_col_nms,
    uniq_n_at_risk_col_nms
  )])

  # proportions ----------------------------------------------------------------
  # @codedoc_comment_block popEpi::prop_estimate
  # `popEpi::prop_estimate` performs the following steps:
  #
  # - The name of the proportion columns will usually be
  #   `paste0("p_", count_col_nms)`, e.g. `p_my_count_column`. But for those
  #   count columns that start with `n_`, this will be replaced,
  #   e.g. `n_alive` -> `p_alive`. Also, `n` -> `p`.
  #   The standard error column names simply have
  #   the suffix `_se` at the end, e.g. `p_alive_se`.
  # @codedoc_comment_block popEpi::prop_estimate
  prop_col_nms <- data.table::fcase(
    grepl("^n_", count_col_nms) , sub("^n_", "p_", count_col_nms) ,
    count_col_nms == "n"        , "p"                             ,
    default = paste0("p_", count_col_nms)
  )
  var_col_nms <- paste0(prop_col_nms, "_var")
  names(var_col_nms) <- names(prop_col_nms) <- count_col_nms
  lapply(count_col_nms, function(count_col_nm) {
    # @codedoc_comment_block popEpi::prop_estimate
    # - Compute a proportion for each `count_col_nms` element as
    #   `dt[[count_col_nm]] / dt[[n_at_risk_col_nm]]`, where
    #   `n_at_risk_col_nm` is the corresponding element of
    #   `n_at_risk_col_nms`.
    # - Compute the variance of the proportion as
    #   `p * (1 - p) / dt[[n_at_risk_col_nm]]`.
    # @codedoc_comment_block popEpi::prop_estimate
    n_at_risk <- dt[[n_at_risk_col_nms[[count_col_nm]]]]
    p <- dt[[count_col_nm]] / n_at_risk
    data.table::set(
      x = dt,
      j = prop_col_nms[count_col_nm],
      value = p
    )
    data.table::set(
      x = dt,
      j = var_col_nms[count_col_nm],
      value = p * (1 - p) / n_at_risk
    )
  })

  # adjusting ------------------------------------------------------------------
  output_stratum_col_nms <- setdiff(
    stratum_col_nms,
    adjust_col_nms
  )
  out <- dt[
    j = lapply(.SD, sum),
    .SDcols = c(count_col_nms, uniq_n_at_risk_col_nms),
    keyby = eval(output_stratum_col_nms)
  ]
  # @codedoc_comment_block popEpi::prop_estimate
  # - Call `[directadjusting::directly_adjusted_estimates]`. Note that direct
  #   adjusting is not performed if `weight_dt = NULL`.
  # @codedoc_comment_block popEpi::prop_estimate
  adt <- directadjusting::directly_adjusted_estimates(
    stats_dt = dt,
    stat_col_nms = prop_col_nms,
    var_col_nms = var_col_nms,
    stratum_col_nms = output_stratum_col_nms,
    adjust_col_nms = adjust_col_nms,
    weights = weight_dt,
    #' @param conf_lvls
    #' Passed to `[directadjusting::directly_adjusted_estimates]`.
    conf_lvls = conf_lvls,
    #' @param conf_methods
    #' Passed to `[directadjusting::directly_adjusted_estimates]`.
    conf_methods = conf_methods
  )
  add_value_col_nms <- setdiff(names(adt), output_stratum_col_nms)
  dt_join_assign__(
    x = out,
    i = adt,
    on = output_stratum_col_nms,
    x_col_nms = add_value_col_nms
  )
  # @codedoc_comment_block popEpi::prop_estimate
  # - Turn the variance columns produced by
  #   `[directadjusting::directly_adjusted_estimates]` into standard error
  #   columns using `sqrt`.
  # @codedoc_comment_block popEpi::prop_estimate
  meta <- attr(adt, "directly_adjusted_estimates_meta")
  data.table::set(
    x = out,
    j = meta[["meta_dt"]][["var_col_nm_w"]],
    value = lapply(meta[["meta_dt"]][["var_col_nm_w"]], function(vcn) {
      sqrt(out[[vcn]])
    })
  )
  # @codedoc_comment_block popEpi::prop_estimate
  #   The standard error columns are named
  #   `paste0(stat_col_nm_w, "_se")`, where `stat_col_nm_w` is the name of
  #   the (possibly adjusted) estimate column, e.g. `p_alive_se` or
  #   `p_alive_world_2000_se` when `weight_dt` has multiple weight columns.
  # @codedoc_comment_block popEpi::prop_estimate
  meta[["meta_dt"]][["se_col_nm_w"]] <- paste0(
    meta[["meta_dt"]][["stat_col_nm_w"]],
    "_se"
  )
  data.table::setnames(
    x = out,
    old = meta[["meta_dt"]][["var_col_nm_w"]],
    new = meta[["meta_dt"]][["se_col_nm_w"]]
  )
  data.table::setcolorder(
    out,
    c(output_stratum_col_nms, count_col_nms, uniq_n_at_risk_col_nms)
  )
  data.table::setkeyv(out, output_stratum_col_nms)
  # @codedoc_comment_block popEpi::prop_estimate
  # - Add the attribute `directly_adjusted_estimates_meta` from the output of
  #   the `[directadjusting::directly_adjusted_estimates]` into the output of
  #   this function.
  # - Return a `data.table` with columns of strata, counts, numbers at risk,
  #   and proportions.
  # @codedoc_comment_block popEpi::prop_estimate
  #' @return
  #' Returns a `data.table` with columns of strata, counts, numbers at risk
  #' (`n_at_risk_col_nms`), and proportions.
  data.table::setattr(
    out,
    "directly_adjusted_estimates_meta",
    meta
  )
  return(out[])
}
