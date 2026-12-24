# E-value for HR / RR / OR and its confidence interval.
# VanderWeele TJ, Ding P. Ann Intern Med. 2017;167(4):268-274.
# Also contains selection bias correction for an odds ratio (selection_bias_or).
# Base R only: webR does not need to install any package.

# 通用入口：把 HR / RR / OR 换算到 RR 尺度后计算 E-value
# rare 影响 OR 与 HR：罕见结局近似 RR ≈ 效应量，常见结局需要换算
# HR 常见结局用 (1 - 0.5^sqrt(x)) / (1 - 0.5^sqrt(1/x)) 近似
evalue_from_effect <- function(effect_type, est, ci_low, ci_up, rare = TRUE) {
  validate_effect_input(effect_type, est, ci_low, ci_up, rare)

  # 点估计：先换算到 RR 尺度，再代入 E-value 公式
  evalue_point <- evalue_from_rr(effect_to_rr(effect_type, est, rare))

  # 置信区间：跨过 1 时 E-value 为 1，否则取最接近 1 的那一端换算
  evalue_ci <- if (ci_low <= 1 && ci_up >= 1) {
    1
  } else {
    evalue_from_rr(effect_to_rr(effect_type, limit_nearest_null(ci_low, ci_up), rare))
  }

  list(evalue_point = evalue_point, evalue_ci = evalue_ci)
}

# 旧接口：等价于罕见结局下的 HR，保留以兼容既有调用
evalue_from_hr <- function(hr, ci_lower, ci_upper) {
  evalue_from_effect("HR", hr, ci_lower, ci_upper, rare = TRUE)
}

# 把效应量换算到 RR 尺度
# RR 与 HR 罕见结局直接取原值；OR 仅常见结局取平方根；HR 常见结局走近似公式
effect_to_rr <- function(effect_type, value, rare) {
  if (effect_type == "OR" && !rare) {
    return(sqrt(value))
  }
  if (effect_type == "HR" && !rare) {
    return(hr_common_to_rr(value))
  }
  value
}

# HR 常见结局近似：RR ≈ (1 - 0.5^sqrt(HR)) / (1 - 0.5^sqrt(1/HR))
# 0.5^sqrt(x) 是 0.5 的 sqrt(x) 次方，指数与分子分母都必须落在有效范围
hr_common_to_rr <- function(value) {
  if (!is.finite(value) || value <= 0) {
    stop("HR 超出常见结局近似公式适用范围")
  }
  num <- 1 - 0.5^sqrt(value)
  den <- 1 - 0.5^sqrt(1 / value)
  if (!is.finite(num) || !is.finite(den) || num <= 0 || den <= 0) {
    stop("HR 超出常见结局近似公式适用范围")
  }
  rr <- num / den
  if (!is.finite(rr) || rr <= 0) {
    stop("HR 超出常见结局近似公式适用范围")
  }
  rr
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

# 通用 E-value 的入参兜底校验
validate_effect_input <- function(effect_type, est, ci_low, ci_up, rare) {
  if (!is.character(effect_type) || length(effect_type) != 1 ||
        !effect_type %in% c("HR", "RR", "OR")) {
    stop("效应指标必须是 HR、RR 或 OR")
  }

  values <- c(est, ci_low, ci_up)
  if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
    stop("效应点估计与置信区间端点必须是有限数值")
  }
  if (any(values <= 0)) {
    stop("效应点估计与置信区间端点必须为正数")
  }
  if (ci_low >= ci_up) {
    stop("CI 下限必须小于 CI 上限")
  }
  if (est < ci_low || est > ci_up) {
    stop("效应点估计必须落在置信区间内")
  }

  if (!is.logical(rare) || length(rare) != 1 || is.na(rare)) {
    stop("rare 必须是单个逻辑值")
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

# 未测量混杂 RR 校正
# RR_adj = RR_obs * (1 + p_u_z0 * (rr_uy - 1)) / (1 + p_u_z1 * (rr_uy - 1))
# p_u_z0/p_u_z1 为未暴露者/暴露者中 U=1 的比例，rr_uy 为 U 与结局的关联
unmeasured_confounding_rr <- function(rr_obs, p_u_z0, p_u_z1, rr_uy) {
  values <- c(rr_obs, p_u_z0, p_u_z1, rr_uy)
  if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
    stop("rr_obs, p_u_z0, p_u_z1 and rr_uy must be finite numbers")
  }
  if (rr_obs <= 0) {
    stop("rr_obs must be positive")
  }
  if (rr_uy <= 0) {
    stop("rr_uy must be positive")
  }

  probabilities <- c(p_u_z0, p_u_z1)
  if (any(probabilities < 0 | probabilities > 1)) {
    stop("p_u_z0 and p_u_z1 must lie between 0 and 1")
  }

  # 上述约束下分母恒为正，此处仅作防御性断言
  denominator <- 1 + p_u_z1 * (rr_uy - 1)
  if (denominator == 0) {
    stop("1 + p_u_z1 * (rr_uy - 1) must not be zero")
  }

  rr_obs * (1 + p_u_z0 * (rr_uy - 1)) / denominator
}

# 未测量混杂 RD 校正
# RD_adj = RD_obs - rd_uy * (p_u_z1 - p_u_z0)
unmeasured_confounding_rd <- function(rd_obs, rd_uy, p_u_z0, p_u_z1) {
  values <- c(rd_obs, rd_uy, p_u_z0, p_u_z1)
  if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
    stop("rd_obs, rd_uy, p_u_z0 and p_u_z1 must be finite numbers")
  }
  if (rd_uy < -1 || rd_uy > 1) {
    stop("rd_uy must lie between -1 and 1")
  }

  probabilities <- c(p_u_z0, p_u_z1)
  if (any(probabilities < 0 | probabilities > 1)) {
    stop("p_u_z0 and p_u_z1 must lie between 0 and 1")
  }

  rd_obs - rd_uy * (p_u_z1 - p_u_z0)
}

# Rule-out approach（TARGET 框架 9.1.1.2）
# 输入：arr（表观 RR）、rr_cd（混杂-结局 RR）、p_c（总体混杂率）、p_e（总体暴露率）
# 返回：list(pc1 = ..., or_ec = ..., feasible = ..., message = ...)
rule_out_or_ec <- function(arr, rr_cd, p_c, p_e) {
  if (!is.finite(arr) || arr <= 0) stop("ARR 必须为正数")
  if (!is.finite(rr_cd) || rr_cd <= 0) stop("RR_CD 必须为正数")
  if (!is.finite(p_c) || p_c <= 0 || p_c >= 1) stop("P_C 必须在 (0,1) 内")
  if (!is.finite(p_e) || p_e <= 0 || p_e >= 1) stop("P_E 必须在 (0,1) 内")

  k <- rr_cd - 1
  if (abs(k) < 1e-12) {
    if (abs(arr - 1) < 1e-12) {
      return(list(pc1 = NA_real_, or_ec = 1, feasible = TRUE,
                  message = "RR_CD=1 且 ARR=1，无混杂效应，OR_EC=1"))
    }
    return(list(pc1 = NA_real_, or_ec = NA_real_, feasible = FALSE,
                message = "RR_CD=1 时 ARR 恒为 1，无法解释 ARR != 1"))
  }

  R <- arr * p_e / (1 - p_e)
  pc1 <- (R * p_c * k + R * (1 - p_e) - p_e) / (k * (1 + R))

  lo <- max(0, p_c + p_e - 1)
  hi <- min(p_c, p_e)
  tol <- 1e-9
  if (!is.finite(pc1) || pc1 <= lo + tol || pc1 >= hi - tol) {
    return(list(pc1 = pc1, or_ec = NA_real_, feasible = FALSE,
                message = "解出的 P_C1 超出合法联合概率范围，给定参数不可行"))
  }

  num <- pc1 * (1 - p_c - p_e + pc1)
  den <- (p_c - pc1) * (p_e - pc1)
  if (abs(den) < 1e-12) {
    return(list(pc1 = pc1, or_ec = NA_real_, feasible = FALSE,
                message = "分母为 0，OR_EC 无法计算"))
  }

  or_ec <- num / den
  list(pc1 = pc1, or_ec = or_ec, feasible = TRUE,
       message = "可行：该 RR_CD 与 OR_EC 组合恰好把观察到的 ARR 解释到 1")
}

# 概率偏倚分析可用的抽样分布（TARGET 框架 1.4.3 / 2.3.3 / 4.5.3 / 9.1.2.3）
# dist 支持 uniform / normal / lognormal / beta / triangular
# 参数 a / b 的含义随分布变化：
#   uniform    下限 / 上限
#   normal     均值 / 标准差
#   lognormal  对数均值 / 对数标准差
#   beta       shape1 / shape2
#   triangular 下限 / 上限（众数取中点，即对称三角分布）
# lower / upper 为参数的自然取值范围，越界抽样值通过拒绝采样剔除
sample_probsens_draws <- function(n, dist, a, b, lower, upper) {
  dist <- normalize_probsens_dist(dist)
  if (!is.finite(a) || !is.finite(b)) {
    stop("distribution parameters must be finite numbers")
  }

  if (dist %in% c("uniform", "triangular")) {
    if (a < lower || b > upper) {
      stop("uniform / triangular bounds fall outside the valid range")
    }
    if (a > b) {
      stop("lower bound must not exceed upper bound")
    }
  }
  if (dist %in% c("normal", "lognormal") && b <= 0) {
    stop("standard deviation must be positive")
  }
  if (dist == "beta" && (a <= 0 || b <= 0)) {
    stop("beta shape parameters must be positive")
  }

  out <- numeric(n)
  filled <- 0
  attempts <- 0

  # 拒绝采样：剔除落在 [lower, upper] 之外的抽样值，固定种子下结果仍可复现
  while (filled < n) {
    attempts <- attempts + 1
    if (attempts > 1000) {
      stop("truncation range is too narrow; sampling failed")
    }
    batch_size <- max(n - filled, 32)
    batch <- switch(
      dist,
      uniform = runif(batch_size, a, b),
      normal = rnorm(batch_size, a, b),
      lognormal = exp(rnorm(batch_size, a, b)),
      beta = rbeta(batch_size, a, b),
      triangular = a + (b - a) * (runif(batch_size) + runif(batch_size)) / 2
    )
    batch <- batch[is.finite(batch) & batch >= lower & batch <= upper]
    if (length(batch) > 0) {
      take <- seq_len(min(length(batch), n - filled))
      out[filled + take] <- batch[take]
      filled <- filled + length(take)
    }
  }

  out
}

normalize_probsens_dist <- function(dist) {
  allowed <- c("uniform", "normal", "lognormal", "beta", "triangular")
  if (!is.character(dist) || length(dist) != 1 || is.na(dist)) {
    stop("dist must be a single string")
  }
  dist <- tolower(dist)
  if (!dist %in% allowed) {
    stop("dist must be one of uniform, normal, lognormal, beta, triangular")
  }
  dist
}

# 未测量混杂 RR 校正的概率偏倚分析（Monte Carlo）
# 三个参数在给定区间内均匀抽样，逐次调用 unmeasured_confounding_rr() 计算
# 返回 c(中位数, 2.5% 分位, 97.5% 分位, 有效模拟次数)
probsens_conf_rr <- function(rr_obs, p0_min, p0_max, p1_min, p1_max,
                             rruy_min, rruy_max, reps = 1000,
                             dist = "uniform") {
  values <- c(rr_obs, p0_min, p0_max, p1_min, p1_max, rruy_min, rruy_max, reps)
  if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
    stop("all inputs must be finite numbers")
  }
  if (rr_obs <= 0) {
    stop("rr_obs must be positive")
  }
  dist <- normalize_probsens_dist(dist)
  # uniform 时两个参数是区间端点，需保持在合法域内；其他分布的参数由抽样函数校验
  if (dist == "uniform") {
    if (p0_min < 0 || p0_max > 1 || p0_min > p0_max) {
      stop("P(U|Z=0) range must satisfy 0 <= min <= max <= 1")
    }
    if (p1_min < 0 || p1_max > 1 || p1_min > p1_max) {
      stop("P(U|Z=1) range must satisfy 0 <= min <= max <= 1")
    }
    if (rruy_min <= 0 || rruy_min > rruy_max) {
      stop("RR_UY range must satisfy 0 < min <= max")
    }
  }
  if (reps < 1 || reps > 10000) {
    stop("reps must be between 1 and 10000")
  }
  reps <- as.integer(reps)

  # 固定种子，保证同一组输入的结果可复现
  set.seed(20240101)
  p0 <- sample_probsens_draws(reps, dist, p0_min, p0_max, 0, 1)
  p1 <- sample_probsens_draws(reps, dist, p1_min, p1_max, 0, 1)
  rruy <- sample_probsens_draws(reps, dist, rruy_min, rruy_max, 0, Inf)

  # 单次抽样失败只产生一个 NA，不中断整批
  draws <- vapply(seq_len(reps), function(i) {
    tryCatch(
      unmeasured_confounding_rr(rr_obs, p0[i], p1[i], rruy[i]),
      error = function(e) NA_real_
    )
  }, numeric(1))

  valid <- draws[is.finite(draws)]
  if (length(valid) == 0) {
    return(c(NA_real_, NA_real_, NA_real_, 0))
  }

  stats <- quantile(valid, probs = c(0.5, 0.025, 0.975), names = FALSE)
  c(stats, length(valid))
}

# 暴露误分类校正的概率偏倚分析（Monte Carlo，TARGET 框架 2.3.2）
# 四个灵敏度/特异度在给定区间内均匀抽样，逐次调用 misclass_exposure() 取校正 OR
# 返回 c(中位数, 2.5% 分位, 97.5% 分位, 有效模拟次数)
probsens_misclass_exposure <- function(a, b, c, d,
                                       se1_min, se1_max, se0_min, se0_max,
                                       sp1_min, sp1_max, sp0_min, sp0_max,
                                       reps = 1000, dist = "uniform") {
  values <- c(a, b, c, d, se1_min, se1_max, se0_min, se0_max,
              sp1_min, sp1_max, sp0_min, sp0_max, reps)
  if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
    stop("all inputs must be finite numbers")
  }
  if (any(c(a, b, c, d) < 0)) {
    stop("cell counts must not be negative")
  }
  dist <- normalize_probsens_dist(dist)
  if (dist == "uniform") {
    if (se1_min <= 0 || se1_min > se1_max || se1_max >= 1) {
      stop("Se_Y1 range must satisfy 0 < min <= max < 1")
    }
    if (se0_min <= 0 || se0_min > se0_max || se0_max >= 1) {
      stop("Se_Y0 range must satisfy 0 < min <= max < 1")
    }
    if (sp1_min <= 0 || sp1_min > sp1_max || sp1_max >= 1) {
      stop("Sp_Y1 range must satisfy 0 < min <= max < 1")
    }
    if (sp0_min <= 0 || sp0_min > sp0_max || sp0_max >= 1) {
      stop("Sp_Y0 range must satisfy 0 < min <= max < 1")
    }
  }
  if (reps < 1 || reps > 10000) {
    stop("reps must be between 1 and 10000")
  }
  reps <- as.integer(reps)

  # 固定种子，保证同一组输入的结果可复现
  set.seed(20240101)
  se1 <- sample_probsens_draws(reps, dist, se1_min, se1_max, 0, 1)
  se0 <- sample_probsens_draws(reps, dist, se0_min, se0_max, 0, 1)
  sp1 <- sample_probsens_draws(reps, dist, sp1_min, sp1_max, 0, 1)
  sp0 <- sample_probsens_draws(reps, dist, sp0_min, sp0_max, 0, 1)

  # 单次抽样失败（如 Se + Sp <= 1）只产生一个 NA，不中断整批
  draws <- vapply(seq_len(reps), function(i) {
    tryCatch(
      misclass_exposure(a, b, c, d, se1[i], se0[i], sp1[i], sp0[i])$or,
      error = function(e) NA_real_
    )
  }, numeric(1))

  # OR 必须为正且有限
  valid <- draws[is.finite(draws) & draws > 0]
  if (length(valid) == 0) {
    return(c(NA_real_, NA_real_, NA_real_, 0))
  }

  stats <- quantile(valid, probs = c(0.5, 0.025, 0.975), names = FALSE)
  c(stats, length(valid))
}

# 选择偏倚 OR 校正的概率偏倚分析（Monte Carlo，TARGET 框架 1.4.2）
# 四个选择概率在给定区间内均匀抽样，逐次调用 selection_bias_or() 计算校正 OR
# 返回 c(中位数, 2.5% 分位, 97.5% 分位, 有效模拟次数)
probsens_selection_or <- function(orr, s11_min, s11_max, s10_min, s10_max,
                                  s01_min, s01_max, s00_min, s00_max, reps = 1000,
                                  dist = "uniform") {
  values <- c(orr, s11_min, s11_max, s10_min, s10_max,
              s01_min, s01_max, s00_min, s00_max, reps)
  if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
    stop("all inputs must be finite numbers")
  }
  if (orr <= 0) {
    stop("orr must be positive")
  }
  dist <- normalize_probsens_dist(dist)
  # selection_bias_or() 要求 S11 与 S00 严格大于 0，S10/S01 允许为 0
  if (dist == "uniform") {
    if (s11_min <= 0 || s11_min > s11_max || s11_max > 1) {
      stop("S11 range must satisfy 0 < min <= max <= 1")
    }
    if (s00_min <= 0 || s00_min > s00_max || s00_max > 1) {
      stop("S00 range must satisfy 0 < min <= max <= 1")
    }
    if (s10_min < 0 || s10_min > s10_max || s10_max > 1) {
      stop("S10 range must satisfy 0 <= min <= max <= 1")
    }
    if (s01_min < 0 || s01_min > s01_max || s01_max > 1) {
      stop("S01 range must satisfy 0 <= min <= max <= 1")
    }
  }
  if (reps < 1 || reps > 10000) {
    stop("reps must be between 1 and 10000")
  }
  reps <- as.integer(reps)

  # 固定种子，保证同一组输入的结果可复现
  set.seed(20240101)
  s11 <- sample_probsens_draws(reps, dist, s11_min, s11_max, 0, 1)
  s10 <- sample_probsens_draws(reps, dist, s10_min, s10_max, 0, 1)
  s01 <- sample_probsens_draws(reps, dist, s01_min, s01_max, 0, 1)
  s00 <- sample_probsens_draws(reps, dist, s00_min, s00_max, 0, 1)

  # 单次抽样失败只产生一个 NA，不中断整批
  draws <- vapply(seq_len(reps), function(i) {
    tryCatch(
      selection_bias_or(orr, s11[i], s10[i], s01[i], s00[i]),
      error = function(e) NA_real_
    )
  }, numeric(1))

  # OR = 0 在数学上合法，只过滤 NA 与非有限值
  valid <- draws[is.finite(draws)]
  if (length(valid) == 0) {
    return(c(NA_real_, NA_real_, NA_real_, 0))
  }

  stats <- quantile(valid, probs = c(0.5, 0.025, 0.975), names = FALSE)
  c(stats, length(valid))
}

# 结局误分类校正的概率偏倚分析（Monte Carlo，TARGET 框架 4.5.2）
# 四个灵敏度/特异度在给定区间内均匀抽样，逐次调用 misclass_outcome() 取校正 OR
# 返回 c(中位数, 2.5% 分位, 97.5% 分位, 有效模拟次数)
probsens_misclass_outcome <- function(a, b, c, d,
                                      se_z1_min, se_z1_max, se_z0_min, se_z0_max,
                                      sp_z1_min, sp_z1_max, sp_z0_min, sp_z0_max,
                                      reps = 1000, dist = "uniform") {
  values <- c(a, b, c, d, se_z1_min, se_z1_max, se_z0_min, se_z0_max,
              sp_z1_min, sp_z1_max, sp_z0_min, sp_z0_max, reps)
  if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
    stop("all inputs must be finite numbers")
  }
  if (any(c(a, b, c, d) < 0)) {
    stop("cell counts must not be negative")
  }
  dist <- normalize_probsens_dist(dist)
  if (dist == "uniform") {
    if (se_z1_min <= 0 || se_z1_min > se_z1_max || se_z1_max >= 1) {
      stop("Se_Z1 range must satisfy 0 < min <= max < 1")
    }
    if (se_z0_min <= 0 || se_z0_min > se_z0_max || se_z0_max >= 1) {
      stop("Se_Z0 range must satisfy 0 < min <= max < 1")
    }
    if (sp_z1_min <= 0 || sp_z1_min > sp_z1_max || sp_z1_max >= 1) {
      stop("Sp_Z1 range must satisfy 0 < min <= max < 1")
    }
    if (sp_z0_min <= 0 || sp_z0_min > sp_z0_max || sp_z0_max >= 1) {
      stop("Sp_Z0 range must satisfy 0 < min <= max < 1")
    }
  }
  if (reps < 1 || reps > 10000) {
    stop("reps must be between 1 and 10000")
  }
  reps <- as.integer(reps)

  # 固定种子，保证同一组输入的结果可复现
  set.seed(20240101)
  se_z1 <- sample_probsens_draws(reps, dist, se_z1_min, se_z1_max, 0, 1)
  se_z0 <- sample_probsens_draws(reps, dist, se_z0_min, se_z0_max, 0, 1)
  sp_z1 <- sample_probsens_draws(reps, dist, sp_z1_min, sp_z1_max, 0, 1)
  sp_z0 <- sample_probsens_draws(reps, dist, sp_z0_min, sp_z0_max, 0, 1)

  # 单次抽样失败（如 Se + Sp <= 1）只产生一个 NA，不中断整批
  draws <- vapply(seq_len(reps), function(i) {
    tryCatch(
      misclass_outcome(a, b, c, d, se_z1[i], se_z0[i], sp_z1[i], sp_z0[i])$or,
      error = function(e) NA_real_
    )
  }, numeric(1))

  # OR 必须为正且有限
  valid <- draws[is.finite(draws) & draws > 0]
  if (length(valid) == 0) {
    return(c(NA_real_, NA_real_, NA_real_, 0))
  }

  stats <- quantile(valid, probs = c(0.5, 0.025, 0.975), names = FALSE)
  c(stats, length(valid))
}

# 多分类未测量混杂 RR 校正（TARGET 框架 9.1.2.1 第 2 部分）
# u' 为参考水平，其余水平 u 的流行率与相对参考水平的 RR 以向量传入
# RR_adj = RR_obs × D(Z=0) / D(Z=1)
# D(Z) = P(U=u'|Z) + Σ_u RR_uu'Y|Z × P(U=u|Z)
unmeasured_confounding_rr_multi <- function(rr_obs, p_ref0, p_ref1, p_u0, p_u1, rr_uu) {
  if (!is.numeric(rr_obs) || length(rr_obs) != 1 || !is.finite(rr_obs) || rr_obs <= 0) {
    stop("rr_obs must be a single positive number")
  }
  if (!is.numeric(p_u0) || !is.numeric(p_u1) || !is.numeric(rr_uu) || length(rr_uu) < 1) {
    stop("p_u0, p_u1 and rr_uu must be non-empty numeric vectors")
  }
  levels <- length(rr_uu)
  if (length(p_u0) != levels || length(p_u1) != levels) {
    stop("p_u0, p_u1 and rr_uu must have the same length")
  }

  values <- c(p_ref0, p_ref1, p_u0, p_u1, rr_uu)
  if (!is.numeric(values) || anyNA(values) || any(!is.finite(values))) {
    stop("prevalences and relative risks must be finite numbers")
  }
  if (any(c(p_ref0, p_ref1, p_u0, p_u1) < 0)) {
    stop("prevalences must not be negative")
  }
  if (any(rr_uu <= 0)) {
    stop("RR_uu'Y|Z must be positive")
  }

  # 每个暴露层内的概率和必须合法
  tol <- 1e-9
  if (p_ref0 + sum(p_u0) > 1 + tol) {
    stop("P(U|Z=0) must sum to at most 1")
  }
  if (p_ref1 + sum(p_u1) > 1 + tol) {
    stop("P(U|Z=1) must sum to at most 1")
  }

  denominator0 <- p_ref0 + sum(rr_uu * p_u0)
  denominator1 <- p_ref1 + sum(rr_uu * p_u1)
  if (!is.finite(denominator0) || !is.finite(denominator1) || denominator1 <= 0) {
    stop("校正后分母必须为正的有限数值")
  }

  rr_obs * denominator0 / denominator1
}
