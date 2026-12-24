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

# 暴露误分类校正
# a/b 为病例中暴露/未暴露，c/d 为非病例中暴露/未暴露
# se1/sp1 为病例中暴露分类的灵敏度/特异度，se0/sp0 为非病例中
misclass_exposure <- function(a, b, c, d, se1, se0, sp1, sp0) {
  validate_misclass_input(c(a, b, c, d), c(se1, se0, sp1, sp0))

  A <- (a - (a + b) * (1 - sp1)) / (se1 + sp1 - 1)
  B <- a + b - A
  C <- (c - (c + d) * (1 - sp0)) / (se0 + sp0 - 1)
  D <- c + d - C

  list(a = A, b = B, c = C, d = D, or = (A * D) / (B * C))
}

# 结局误分类校正
# a/c 为暴露组中病例/非病例，b/d 为未暴露组中病例/非病例
# se_z1/sp_z1 为暴露组中结局分类的灵敏度/特异度，se_z0/sp_z0 为未暴露组中
misclass_outcome <- function(a, b, c, d, se_z1, se_z0, sp_z1, sp_z0) {
  validate_misclass_input(c(a, b, c, d), c(se_z1, se_z0, sp_z1, sp_z0))

  A <- (a - (a + c) * (1 - sp_z1)) / (se_z1 + sp_z1 - 1)
  B <- (b - (b + d) * (1 - sp_z0)) / (se_z0 + sp_z0 - 1)
  C <- a + c - A
  D <- b + d - B

  list(a = A, b = B, c = C, d = D, or = (A * D) / (B * C))
}

# 两张误分类表共用的校验：计数非负、灵敏度/特异度在 (0,1) 且每层 Se + Sp > 1
# sesp 的顺序固定为 c(se1, se0, sp1, sp0)
validate_misclass_input <- function(counts, sesp) {
  if (!is.numeric(counts) || anyNA(counts) || any(!is.finite(counts))) {
    stop("cell counts must be finite numbers")
  }
  if (any(counts < 0)) {
    stop("cell counts must not be negative")
  }
  if (!is.numeric(sesp) || anyNA(sesp) || any(!is.finite(sesp))) {
    stop("sensitivity and specificity must be finite numbers")
  }
  if (any(sesp <= 0 | sesp >= 1)) {
    stop("sensitivity and specificity must lie strictly between 0 and 1")
  }

  se <- sesp[1:2]
  sp <- sesp[3:4]
  if (any(se + sp <= 1)) {
    stop("sensitivity plus specificity must be greater than 1 in each stratum")
  }
  invisible(TRUE)
}
