# E-value for a hazard ratio and its confidence interval.
# VanderWeele TJ, Ding P. Ann Intern Med. 2017;167(4):268-274.
# Also contains selection bias correction for an odds ratio (selection_bias_or).
# Base R only: webR does not need to install any package.

evalue_from_hr <- function(hr, ci_lower, ci_upper) {
  validate_hr_input(hr, ci_lower, ci_upper)

  # 点估计：直接用 HR 代入 E-value 公式
  evalue_point <- evalue_from_rr(hr)

  # 置信区间：若区间跨过 1，则 E-value 为 1；否则取最接近 1 的那一端
  evalue_ci <- if (ci_lower <= 1 && ci_upper >= 1) {
    1
  } else {
    evalue_from_rr(limit_nearest_null(ci_lower, ci_upper))
  }

  list(evalue_point = evalue_point, evalue_ci = evalue_ci)
}

# E = RR + sqrt(RR * (RR - 1))，对 RR < 1 取倒数后计算
evalue_from_rr <- function(rr) {
  if (rr < 1) {
    rr <- 1 / rr
  }
  if (rr == 1) {
    return(1)
  }
  rr + sqrt(rr * (rr - 1))
}

# 在对数尺度上判断哪一端离无效值更近
limit_nearest_null <- function(ci_lower, ci_upper) {
  limits <- c(ci_lower, ci_upper)
  limits[which.min(abs(log(limits)))]
}

# 前端已做基础校验，这里兜底
validate_hr_input <- function(hr, ci_lower, ci_upper) {
  values <- c(hr, ci_lower, ci_upper)
  if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
    stop("hr, ci_lower and ci_upper must be finite numbers")
  }
  if (any(values <= 0)) {
    stop("hr, ci_lower and ci_upper must be positive")
  }
  if (ci_lower >= ci_upper) {
    stop("ci_lower must be smaller than ci_upper")
  }
  if (hr < ci_lower || hr > ci_upper) {
    stop("hr must lie between ci_lower and ci_upper")
  }
  invisible(TRUE)
}

# 选择偏倚校正：OR_adj = OR * (S01 * S10) / (S00 * S11)
# s11/s10 为病例入选/未入选概率，s01/s00 为对照入选/未入选概率
selection_bias_or <- function(orr, s11, s10, s01, s00) {
  values <- c(orr, s11, s10, s01, s00)
  if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
    stop("orr, s11, s10, s01 and s00 must be finite numbers")
  }
  if (orr <= 0) {
    stop("orr must be positive")
  }

  probabilities <- c(s11, s10, s01, s00)
  if (any(probabilities < 0 | probabilities > 1)) {
    stop("selection probabilities must lie between 0 and 1")
  }
  if (s11 <= 0 || s00 <= 0) {
    stop("s11 and s00 must be greater than 0")
  }

  orr * (s01 * s10) / (s00 * s11)
}
