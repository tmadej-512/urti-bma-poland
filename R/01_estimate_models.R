# ============================================================
# 01_estimate_models.R
# ============================================================
# Fits the primary Bayesian model averaging (BMA) models via the BAS
# package, runs the BMS sensitivity analysis, computes sequential
# Bayesian FDR thresholds, and runs the stability diagnostics
# (probabilistic sign stability, joint inclusion, pairwise screening).
#
# This script performs NO plotting and NO table formatting. It writes
# all modelling outputs to output/bma_results.rds, which is read by
# 02_generate_figures_tables.R.
#
# Run from the repository root:
#   source("R/01_estimate_models.R")
#
# This step is computationally intensive (BAS explores up to 1e6
# models per ICD subgroup; BMS runs 200,000 MCMC iterations per
# subgroup with a 50,000-iteration burn-in).
# ============================================================

library(sf)
library(dplyr)
library(tidyr)
library(BAS)
library(BMS)
library(broom)
library(lmtest)
library(tibble)

# ── Paths ─────────────────────────────────────────────────────────────────────
path_data   <- "data/urti_poland_2015_2019.csv"
path_shp    <- "data/voivodeships_shapefile/wojewodztwa.shp"
path_dict   <- "R/00_variable_dictionary.R"
outdir_bma  <- "output/BMA/"
dir.create(outdir_bma, recursive = TRUE, showWarnings = FALSE)

source(path_dict)


# ── Load data ─────────────────────────────────────────────────────────────────
df_raw <- read.csv(path_data) %>%
  rename(icd10 = POZ_gr_icd10_glowne)

woj_spdf <- st_read(path_shp) %>%
  mutate(JPT_NAZWA_ = toupper(JPT_NAZWA_))

# ── Variable lists ────────────────────────────────────────────────────────────
vars_exclude_bma <- c(
  "Intercept", "(Intercept)", "YEAR", "POP",
  "SMALL_CITY", "BIG_CITY", "CITY_RURAL",
  "PM10_HIGH", "PM25_HIGH", "NO2_HIGH", "SO2_HIGH", "O3_HIGH",
  "CDD", "HDD", "observed", "expected", "CASES", "PROP_OLD", "PROP_SEX"
)
vars <- labels_df_en[!labels_df_en$term %in% vars_exclude_bma, ]

# ── Ordering ──────────────────────────────────────────────────────────────────
icd_order <- c(
  "Otitis media", "Indeterminate URTIs", "Sinusitis",
  "Pharyngitis and tonsillitis", "Laryngitis and tracheitis",
  "Influenza", "Total URTIs"
)

domain_order <- c(
  "Outcome", "Socioeconomics", "Climate", "Air pollution",
  "Demography & urban form", "Healthcare resources",
  "Land use & green", "Education", "Demographics", "Model term"
)


# 2. PREPARE — df_raw (original) + df (log for BMA)
# ============================================================

df_raw <- df_raw %>%
  mutate(
    NURS = NURS * 100,
    DOCS = DOCS * 100,
    CITY = BIG_CITY + SMALL_CITY
  ) %>%
  dplyr::select(-SMALL_CITY, -BIG_CITY, -CITY_RURAL)

# Variables to log-transform — check positivity first
to_log <- c("DINC", "INC", "PKB", "PM10", "PM25", "NO2", "SO2", "O3")

# Positivity check: all log-transform candidates must be > 0
log_check_cols <- intersect(to_log, names(df_raw))
log_check      <- df_raw %>%
  dplyr::select(all_of(log_check_cols)) %>%
  summarise(across(everything(), ~sum(. <= 0, na.rm = TRUE)))
if (any(log_check > 0)) {
  warning("Non-positive values found before log-transform:\n",
          paste(names(log_check)[log_check > 0], collapse = ", "))
} else {
  cat("Positivity check passed: all log-transform variables > 0\n")
}

df <- df_raw %>%
  mutate(is_total = if_else(YEAR == "total", "yes", "no")) %>%
  group_by(is_total) %>%
  mutate(across(all_of(to_log), log)) %>%
  ungroup() %>%
  dplyr::select(-is_total)

siatka <- unique(df$icd10)

# ── Effect scales for back-transformation ────────────────────────────────────
# For linear-scale predictors: RR = exp(beta * scale_factor)
# so that reported RR reflects a meaningful unit increment
effect_scales <- c(DENS = 10, URB = 10, NURS = 1000, DOCS = 1000,
                   ENT_SIZE = 1000, FOREST = 10)

# ============================================================

# 8. BMA PIPELINE
# Layer A — Modelling:   BAS (primary) + BMS (sensitivity)
# Layer B — Stability:   pairwise LM, joint inclusion,
#                        probabilistic sign (no one-drop BAS)
# Layer C — Selection:   sequential Bayesian FDR per ICD
# Layer D — Tables:      Table1, Table2, S3, S4, S5
# ============================================================

# ── Parameters ────────────────────────────────────────────────────────────────
# ── Supplementary / confidence thresholds ────────────────────────────────────
pip_supplementary      <- 0.00    # min PIP for Table S3
pip_high_confidence    <- 0.95    # gold bold highlight in tables

# ── Bayesian FDR ──────────────────────────────────────────────────────────────
# All thresholds appear in Table 1 & 2 with colour gradient
# Tightest = darkest navy; loosest = lightest blue
fdr_thresholds         <- c(0.05, 0.10, 0.20)

# ── Stability diagnostics ─────────────────────────────────────────────────────
threshold_pip_diag     <- 0.50    # min PIP to enter diagnostics
min_abs_coef           <- 0.01    # min |coef| to flag sign flip
cor_threshold          <- 0.70    # Dormann et al. 2013
joint_ratio_threshold  <- 0.50    # P(Xj,Xk) / P(Xj)*P(Xk) threshold
sign_stab_threshold    <- 0.30    # |P(+) - P(-)| below = sign-instability
stability_sign_method  <- "prob"  # "prob" = probabilistic sign (recommended)
sign_mass_threshold    <- 0.95    # use models covering this fraction of posterior mass

# ── Model settings ────────────────────────────────────────────────────────────
use_year               <- TRUE
use_woj                <- FALSE

# ── Display options ───────────────────────────────────────────────────────────
show_ci_main           <- TRUE    # 95% CI in Table 2
show_ci_supp           <- TRUE    # 95% CI in Table S3
topn_models_refit      <- 5       # top models in Table S4
topn_heatmap_models    <- 500     # models in Figure S2 heatmap

# ── BMA helpers ───────────────────────────────────────────────────────────────
make_df_temp <- function(df, icd, vars, use_year = TRUE, use_woj = FALSE) {
  keep <- c("SMR", "observed", "expected", vars$term,
            if (use_year) "YEAR", if (use_woj) "WOJ")
  df %>%
    filter(icd10 == icd, YEAR != "total") %>%
    dplyr::select(any_of(keep)) %>%
    tidyr::drop_na() %>%
    { if (use_year && "YEAR" %in% names(.))
        mutate(., YEAR = as.numeric(as.character(YEAR))) else . }
}

fit_bas_primary <- function(df_temp, use_year = TRUE, use_woj = FALSE) {
  rhs <- setdiff(colnames(df_temp), c("SMR", "observed", "expected"))
  f   <- as.formula(paste("log(SMR) ~", paste(rhs, collapse = " + ")))
  bas.lm(
    formula        = f,
    data           = df_temp,
    weights        = expected,
    prior          = "hyper-g-n",
    alpha          = 3,
    modelprior     = beta.binomial(alpha = 1, beta = 7),
    include.always = if (use_year && "YEAR" %in% names(df_temp)) ~YEAR else ~1,
    method         = "BAS",
    n.models       = 1e6,
    force.heredity = FALSE,
    pivot          = TRUE
  )
}

fit_bms_sensitivity <- function(df_temp, use_year = TRUE, use_woj = FALSE) {
  rhs <- setdiff(colnames(df_temp), c("SMR", "observed", "expected"))
  f   <- as.formula(paste("log(SMR) ~", paste(rhs, collapse = " + ")))
  X   <- model.matrix(f, df_temp)
  X   <- X[, colnames(X) != "(Intercept)", drop = FALSE]

  # Apply analytic weights via WLS transformation:
  # multiply y and X by sqrt(w) so OLS on transformed data = WLS on original
  w  <- df_temp$expected / mean(df_temp$expected)  # normalised weights
  sw <- sqrt(w)
  y_w <- log(df_temp$SMR) * sw
  X_w <- X * sw

  suppressWarnings(
    BMS::bms(
      X.data = cbind(y_w, X_w),
      mprior = "random",
      g      = "hyper",
      burn   = 50000,
      iter   = 200000,
      nmodel = 2000,
      mcmc   = "bd"
    )
  )
}

extract_bas_summary <- function(bas_obj, icd) {
  cf   <- coef(bas_obj)
  ci95 <- confint(cf, level = 0.95)
  ci90 <- confint(cf, level = 0.90)
  ci99 <- confint(cf, level = 0.99)
  data.frame(
    icd10    = icd,
    vars     = cf$namesx,
    postmean = cf$postmean,
    postsd   = cf$postsd,
    probne0  = cf$probne0,
    lci95    = ci95[, 1], uci95 = ci95[, 2],
    lci90    = ci90[, 1], uci90 = ci90[, 2],
    lci99    = ci99[, 1], uci99 = ci99[, 2],
    stringsAsFactors = FALSE
  )
}

extract_bms_summary <- function(bms_obj, icd) {
  if (is.null(bms_obj)) return(NULL)
  tryCatch({
    cf <- coef(bms_obj, order = FALSE)
    data.frame(
      icd10        = icd,
      vars         = rownames(cf),
      PIP_BMS      = round(cf[, 1], 4),
      postmean_BMS = round(cf[, 2], 5),
      stringsAsFactors = FALSE
    )
  }, error = function(e) NULL)
}

# ── Layer B: Stability diagnostics ───────────────────────────────────────────
# No one-drop BAS — replaced by pairwise LM + joint inclusion + probabilistic sign

# B1. Pairwise LM: does adding Xk reverse sign of Xj?
run_pairwise_lm <- function(df_temp, bas_obj,
                             threshold_pip_diag = 0.5,
                             min_abs_coef = 0.01,
                             use_year = TRUE) {
  full_sum  <- extract_bas_summary(bas_obj, icd = NA_character_)
  vars_diag <- full_sum %>%
    filter(probne0 >= threshold_pip_diag,
           !grepl("^Intercept$|^YEAR$|^WOJ$", vars)) %>%
    pull(vars)

  vars_all <- setdiff(colnames(df_temp),
                      c("SMR", "observed", "expected", if (use_year) "YEAR"))
  out <- list()

  for (tgt in vars_diag) {
    rhs1 <- c(tgt, if (use_year) "YEAR")
    m1   <- tryCatch(
      lm(as.formula(paste("log(SMR) ~", paste(rhs1, collapse = "+"))),
         data = df_temp, weights = expected),
      error = function(e) NULL)
    if (is.null(m1) || !(tgt %in% names(coef(m1)))) next
    b1 <- coef(m1)[tgt]

    for (dv in setdiff(vars_all, tgt)) {
      rhs2 <- c(tgt, dv, if (use_year) "YEAR")
      m2   <- tryCatch(
        lm(as.formula(paste("log(SMR) ~", paste(rhs2, collapse = "+"))),
           data = df_temp, weights = expected),
        error = function(e) NULL)
      if (is.null(m2) || !(tgt %in% names(coef(m2)))) next
      b2 <- coef(m2)[tgt]

      pw_flip <- !is.na(b1) && !is.na(b2) &&
        abs(b1) >= min_abs_coef && abs(b2) >= min_abs_coef &&
        sign(b1) != sign(b2)

      out[[length(out) + 1]] <- data.frame(
        vars        = tgt,
        pair_var    = dv,
        beta_single = b1,
        beta_pair   = b2,
        pw_flip     = pw_flip,
        stringsAsFactors = FALSE
      )
    }
  }
  bind_rows(out)
}

# B2. Joint inclusion: P(Xj,Xk|y) vs P(Xj)*P(Xk)
compute_joint_inclusion <- function(bas_obj, exclude = c("YEAR", "WOJ")) {
  post    <- bas_obj$postprobs / sum(bas_obj$postprobs)
  inc_mat <- which.matrix(bas_obj$which, bas_obj$n.vars)
  nx <- length(bas_obj$namesx); p <- ncol(inc_mat)
  if (p == nx) colnames(inc_mat) <- bas_obj$namesx else
    colnames(inc_mat) <- c("(Intercept)", bas_obj$namesx)[seq_len(p)]
  inc_mat <- inc_mat[, !colnames(inc_mat) %in% c("(Intercept)", exclude), drop = FALSE]
  vnames  <- colnames(inc_mat)
  if (length(vnames) < 2) return(NULL)

  pip <- colSums(inc_mat * post)
  out <- list(); idx <- 1L

  for (i in seq_along(vnames)) {
    for (j in seq_along(vnames)) {
      if (i >= j) next
      vi <- vnames[i]; vj <- vnames[j]
      p_joint <- sum(post * inc_mat[, i] * inc_mat[, j])
      p_prod  <- pip[vi] * pip[vj]
      out[[idx]] <- data.frame(
        vars        = vi, other_var   = vj,
        p_i         = pip[vi], p_j = pip[vj],
        p_joint     = p_joint,  p_product = p_prod,
        joint_ratio = ifelse(p_prod > 1e-6, p_joint / p_prod, NA_real_),
        stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
  }
  bind_rows(out)
}

# B3. Probabilistic sign: posterior-weighted sign stability across top models
compute_sign_prob <- function(bas_obj, df_temp,
                               include_always = c("YEAR"),
                               mass_threshold = 0.90) {
  if (is.null(bas_obj)) return(NULL)
  post <- bas_obj$postprobs
  if (length(post) == 0 || all(is.na(post))) return(NULL)
  post    <- post / sum(post)
  # use models covering mass_threshold fraction of posterior mass
  ord     <- order(post, decreasing = TRUE)
  cum_mass <- cumsum(post[ord])
  n_models <- which(cum_mass >= mass_threshold)[1]
  if (is.na(n_models)) n_models <- length(post)
  top_idx <- ord[seq_len(n_models)]

  inc_mat <- which.matrix(bas_obj$which, bas_obj$n.vars)
  nx <- length(bas_obj$namesx); p <- ncol(inc_mat)
  if (p == nx) colnames(inc_mat) <- bas_obj$namesx else
    colnames(inc_mat) <- c("(Intercept)", bas_obj$namesx)[seq_len(p)]
  inc_mat <- inc_mat[top_idx, , drop = FALSE]
  post    <- post[top_idx] / sum(post[top_idx])

  vars_eval <- setdiff(
    intersect(colnames(inc_mat), colnames(df_temp)),
    c("(Intercept)", include_always, "SMR", "observed", "expected", "WOJ")
  )
  if (length(vars_eval) == 0) return(NULL)

  fit_one_model <- function(vs) {
    rhs <- unique(c(vs, include_always))
    rhs <- rhs[rhs %in% colnames(df_temp)]
    if (length(rhs) == 0) return(NULL)
    tryCatch(lm(as.formula(paste("log(SMR) ~", paste(rhs, collapse = "+"))),
                data = df_temp, weights = expected),
             error = function(e) NULL)
  }

  out <- lapply(vars_eval, function(v) {
    idx_models <- which(inc_mat[, v] == 1)
    if (length(idx_models) == 0)
      return(data.frame(vars = v, p_incl = 0, p_pos_cond = NA_real_,
                        p_neg_cond = NA_real_, sign_stab = NA_real_,
                        sign_dir = NA_character_, n_models_incl = 0))

    w_incl <- post[idx_models] / sum(post[idx_models])
    signs  <- rep(NA_real_, length(idx_models))

    for (ii in seq_along(idx_models)) {
      m      <- idx_models[ii]
      vars_m <- setdiff(colnames(inc_mat)[inc_mat[m, ] == 1], "(Intercept)")
      fit    <- fit_one_model(vars_m)
      if (!is.null(fit) && v %in% names(coef(fit)))
        signs[ii] <- sign(coef(fit)[v])
    }

    p_pos <- sum(w_incl[signs >  0], na.rm = TRUE)
    p_neg <- sum(w_incl[signs <  0], na.rm = TRUE)
    ssi   <- abs(p_pos - p_neg)

    data.frame(
      vars          = v,
      p_incl        = round(sum(post[idx_models]), 4),
      p_pos_cond    = round(p_pos, 4),
      p_neg_cond    = round(p_neg, 4),
      sign_stab     = round(ssi, 4),
      sign_dir      = case_when(
        is.na(ssi)    ~ NA_character_,
        p_pos >= 0.95 ~ "stable positive",
        p_neg >= 0.95 ~ "stable negative",
        ssi < 0.30    ~ "direction uncertain",
        TRUE          ~ "moderately stable"),
      n_models_incl = length(idx_models)
    )
  })
  bind_rows(out)
}

# B4. Classify stability — one label per variable
classify_stability <- function(var_name, pairwise_df, joint_df, cor_mat,
                                signprob_df = NULL,
                                sign_method = c("prob", "pairwise"),
                                cor_threshold = 0.7,
                                joint_ratio_threshold = 0.5,
                                sign_stab_threshold = 0.30) {
  sign_method <- match.arg(sign_method)

  pw          <- if (!is.null(pairwise_df)) dplyr::filter(pairwise_df, vars == var_name) else NULL
  has_pw_flip <- !is.null(pw) && nrow(pw) > 0 && any(pw$pw_flip, na.rm = TRUE)

  prob_instab <- FALSE
  if (!is.null(signprob_df) && nrow(signprob_df) > 0) {
    sp <- dplyr::filter(signprob_df, vars == var_name)
    if (nrow(sp) > 0 && !is.na(sp$sign_stab[1]))
      prob_instab <- sp$sign_stab[1] < sign_stab_threshold
  }

  trigger_vars <- if (!is.null(pw)) dplyr::filter(pw, pw_flip) %>% dplyr::pull(pair_var) %>% unique() else character(0)

  high_cor <- FALSE
  if (length(trigger_vars) > 0) {
    cors <- sapply(trigger_vars, function(v) {
      if (!all(c(var_name, v) %in% colnames(cor_mat))) return(NA_real_)
      cor_mat[var_name, v]
    })
    high_cor <- any(abs(cors) > cor_threshold, na.rm = TRUE)
  }

  low_joint <- FALSE
  if (!is.null(joint_df) && nrow(joint_df) > 0 && length(trigger_vars) > 0) {
    j1   <- dplyr::filter(joint_df, vars == var_name, other_var %in% trigger_vars)
    j2   <- dplyr::filter(joint_df, other_var == var_name, vars %in% trigger_vars) %>%
      dplyr::transmute(vars = other_var, other_var = vars, joint_ratio)
    jall <- bind_rows(dplyr::select(j1, vars, other_var, joint_ratio), j2)
    low_joint <- nrow(jall) > 0 && any(jall$joint_ratio < joint_ratio_threshold, na.rm = TRUE)
  }

  sign_problem <- if (sign_method == "prob") prob_instab else has_pw_flip

  if (high_cor && low_joint) return("collinearity-like")
  if (sign_problem)           return("sign-instability")
  if (high_cor || low_joint)  return("specification-sensitive")
  return("-")
}

# ── Layer C: Sequential Bayesian FDR per ICD (Newton et al. 2004) ────────────
compute_fdr_sequential <- function(dat, thresholds) {
  thresholds_sorted <- sort(thresholds)

  icd_selected <- dat %>%
    group_by(icd10_orig) %>%
    summarise(
      .selected = list({
        ord      <- order(probne0, decreasing = TRUE)
        pips_ord <- probne0[ord]
        vars_ord <- vars_orig[ord]
        result   <- setNames(vector("list", length(thresholds_sorted)),
                             as.character(thresholds_sorted))
        for (tau in thresholds_sorted) {
          selected <- character(0)
          for (k in seq_along(pips_ord)) {
            if (mean(1 - pips_ord[seq_len(k)]) > tau) break
            selected <- c(selected, vars_ord[k])
          }
          result[[as.character(tau)]] <- selected
        }
        result
      }),
      .groups = "drop"
    )

  dat %>%
    left_join(icd_selected, by = "icd10_orig") %>%
    mutate(
      fdr_label = mapply(function(v, sel_list) {
        label <- NA_character_
        for (tau in rev(thresholds_sorted))
          if (v %in% sel_list[[as.character(tau)]])
            label <- sprintf("\u2264%.0f%%", tau * 100)
        label
      }, vars_orig, .selected, SIMPLIFY = TRUE)
    ) %>%
    dplyr::select(-.selected)
}

# ── Formatting helpers ────────────────────────────────────────────────────────
clean_stab <- function(x) {
  case_when(
    is.na(x) | x == ""              ~ "-",
    x == "-"                        ~ "-",
    x == "collinearity-like"        ~ "Collin.-like",
    x == "sign-instability"         ~ "Sign-instab.",
    x == "specification-sensitive"  ~ "Spec.-sensitive",
    TRUE                            ~ as.character(x)
  )
}

stab_type <- function(x) {
  case_when(
    is.na(x) | x %in% c("", "-")   ~ "stable",
    x == "collinearity-like"        ~ "collinearity-like",
    x == "sign-instability"         ~ "sign-instability",
    x == "specification-sensitive"  ~ "specification-sensitive",
    TRUE                            ~ "other"
  )
}

# Stability symbols: † = sign-instability, ‡ = collinearity-like
rr_marker <- function(stability_raw) {
  case_when(
    is.na(stability_raw) | stability_raw == "-" ~ "",
    stability_raw == "sign-instability"          ~ "\u2020",   # †
    stability_raw == "collinearity-like"         ~ "\u2021",   # ‡
    TRUE                                         ~ ""
  )
}

agg_rr_marker <- function(stab_vec) {
  stab_vec <- unique(na.omit(stab_vec[stab_vec != "-"]))
  if ("sign-instability"  %in% stab_vec) return("\u2020")
  if ("collinearity-like" %in% stab_vec) return("\u2021")
  ""
}

# Format RR cell with optional CI and stability marker
fmt_rr_ci <- function(rr, lci, uci, marker = "", sig = "",
                       show_ci = TRUE, show_stars = FALSE) {
  # fully vectorised — works inside mutate()
  star    <- if (show_stars) sig else rep("", length(rr))
  rr_str  <- formatC(rr,  digits = 3, format = "f")
  lci_str <- formatC(lci, digits = 3, format = "f")
  uci_str <- formatC(uci, digits = 3, format = "f")
  result  <- if (show_ci)
    paste0(rr_str, marker, star, "\n(", lci_str, "\u2013", uci_str, ")")
  else
    paste0(rr_str, marker, star)
  ifelse(is.na(rr), "", result)
}

# ── Marginal RR: univariate log(SMR) ~ Xj + YEAR per variable ───────────────
# Used to distinguish suppression (conditional sign flips, marginal is stable)
# from genuine sign uncertainty
compute_marginal_rr <- function(bas_obj, df_temp,
                                 use_year = TRUE,
                                 to_log    = to_log,
                                 effect_scales = effect_scales) {
  vnames <- bas_obj$namesx
  vnames <- vnames[!grepl("^Intercept$|^\\(Intercept\\)$|^YEAR$|^WOJ$", vnames)]
  vnames <- intersect(vnames, colnames(df_temp))
  vnames <- vnames[sapply(vnames, function(v) is.numeric(df_temp[[v]]))]

  out <- lapply(vnames, function(v) {
    rhs <- c(v, if (use_year && "YEAR" %in% colnames(df_temp)) "YEAR")
    m   <- tryCatch(
      lm(as.formula(paste("log(SMR) ~", paste(rhs, collapse = "+"))),
         data = df_temp, weights = expected),
      error = function(e) NULL)
    if (is.null(m) || !(v %in% names(coef(m))))
      return(data.frame(vars = v, marg_rr = NA_real_,
                        marg_lci = NA_real_, marg_uci = NA_real_,
                        marg_sign = NA_character_, stringsAsFactors = FALSE))

    b   <- coef(m)[v]
    ci  <- tryCatch(confint(m, level = 0.95)[v, ], error = function(e) c(NA, NA))
    is_log <- v %in% to_log
    scale  <- if (v %in% names(effect_scales)) effect_scales[v] else 1
    rr  <- if (is_log) 1.10^b    else exp(b * scale)
    lci <- if (is_log) 1.10^ci[1] else exp(ci[1] * scale)
    uci <- if (is_log) 1.10^ci[2] else exp(ci[2] * scale)

    marg_sign <- case_when(
      is.na(rr) ~ NA_character_,
      rr > 1    ~ "+",
      rr < 1    ~ "−",
      TRUE      ~ "0"
    )
    data.frame(vars = v, marg_rr = round(rr, 3),
               marg_lci = round(lci, 3), marg_uci = round(uci, 3),
               marg_sign = marg_sign, stringsAsFactors = FALSE)
  })
  bind_rows(out)
}

norm_intercept <- function(x) {
  if (is.null(x)) return(x)
  x <- trimws(gsub("`", "", x))
  x[tolower(x) %in% c("intercept", "(intercept)")] <- "(Intercept)"
  x
}

stars_p <- function(p) {
  if (is.na(p)) "" else if (p < 0.001) "***" else if (p < 0.01) "**" else if (p < 0.05) "*" else ""
}

coef_to_rr <- function(est, se, varname) {
  if (is.na(est)) return(list(rr = NA, rr_se = NA))
  is_log <- varname %in% to_log
  scale  <- if (varname %in% names(effect_scales)) effect_scales[varname] else 1
  if (is_log) { rr <- 1.10^est;       rr_se <- rr * log(1.10) * se }
  else        { rr <- exp(est*scale);  rr_se <- rr * scale * se }
  list(rr = rr, rr_se = rr_se)
}

# ── Layer A: Main loop ────────────────────────────────────────────────────────
results_list  <- list()
bas_mod_list  <- list()
pairwise_list <- list()
joint_list    <- list()
signprob_list <- list()
marginal_list <- list()

for (icd in siatka) {
  cat(sprintf("\n%s\n ICD: %s\n%s\n", strrep("=", 50), icd, strrep("=", 50)))

  df_temp <- make_df_temp(df, icd, vars, use_year = use_year, use_woj = use_woj)
  cat(sprintf("  Complete cases: %d\n", nrow(df_temp)))
  if (nrow(df_temp) < 10) next

  # ── BAS primary model ───────────────────────────────────────────────────────
  bas_mod <- tryCatch(
    fit_bas_primary(df_temp, use_year = use_year, use_woj = use_woj),
    error = function(e) { cat("  BAS error:", e$message, "\n"); NULL })
  if (is.null(bas_mod)) next

  # ── BMS sensitivity check ──────────────────────────────────────────────────
  bms_mod <- tryCatch(
    fit_bms_sensitivity(df_temp, use_year = use_year, use_woj = use_woj),
    error = function(e) { cat("  BMS error:", e$message, "\n"); NULL })

  bas_df <- extract_bas_summary(bas_mod, icd)

  bms_df <- if (!is.null(bms_mod)) {
    extract_bms_summary(bms_mod, icd)
  } else {
    data.frame(icd10 = icd, vars = bas_df$vars,
               PIP_BMS = NA_real_, postmean_BMS = NA_real_,
               stringsAsFactors = FALSE)
  }

  # ── Back-transform to RR ───────────────────────────────────────────────────
  combined <- bas_df %>%
    left_join(bms_df, by = c("icd10", "vars")) %>%
    mutate(delta_pip = round(probne0 - PIP_BMS, 4)) %>%
    mutate(to_log = vars %in% to_log) %>%
    left_join(labels_df_en, by = c("vars" = "term")) %>%
    left_join(icd_df,       by = c("icd10" = "icd_dict")) %>%
    mutate(
      scale_factor    = case_when(vars %in% names(effect_scales) ~ effect_scales[vars], TRUE ~ 1),
      postmean_rr     = if_else(to_log, 1.10^postmean,    exp(postmean    * scale_factor)),
      postmean_bms_rr = if_else(is.na(postmean_BMS), NA_real_,
                                if_else(to_log, 1.10^postmean_BMS,
                                        exp(postmean_BMS * scale_factor))),
      lci95_rr = if_else(to_log, 1.10^lci95, exp(lci95 * scale_factor)),
      uci95_rr = if_else(to_log, 1.10^uci95, exp(uci95 * scale_factor)),
      sig = case_when(
        lci99 > 0 | uci99 < 0 ~ "***",
        lci95 > 0 | uci95 < 0 ~ "**",
        lci90 > 0 | uci90 < 0 ~ "*",
        TRUE ~ ""),
      vars_lab = if_else(to_log,
                         paste0(full_lab, " (10% \u2191)"),
                         paste0(full_lab, " (+", scale_factor, " \u2191)"))
    ) %>%
    dplyr::select(-to_log, -scale_factor, -lci95, -uci95, -lci90, -uci90, -lci99, -uci99) %>%
    rename(vars_orig = vars, icd10_orig = icd10) %>%
    mutate(
      vars   = full_lab,
      icd10  = icd_lab,
      domain = if_else(is.na(domain), "Other", domain)
    ) %>%
    dplyr::select(-full_lab, -icd_lab)

  # ── Layer B: Stability ─────────────────────────────────────────────────────
  cor_mat <- df_temp %>%
    dplyr::select(any_of(intersect(vars$term, colnames(df_temp)))) %>%
    dplyr::select(where(is.numeric)) %>%
    cor(use = "pairwise.complete.obs")

  pairwise_df <- tryCatch(
    run_pairwise_lm(df_temp, bas_mod,
                    threshold_pip_diag = threshold_pip_diag,
                    min_abs_coef = min_abs_coef,
                    use_year = use_year),
    error = function(e) { cat("  Pairwise error:", e$message, "\n"); NULL })

  joint_df <- tryCatch(
    compute_joint_inclusion(bas_mod,
      exclude = c(if (use_year) "YEAR", if (use_woj) "WOJ")),
    error = function(e) { cat("  Joint error:", e$message, "\n"); NULL })

  signprob_df <- tryCatch(
    compute_sign_prob(bas_mod, df_temp,
                      include_always = if (use_year) "YEAR" else character(0),
                      mass_threshold = sign_mass_threshold),
    error = function(e) { cat("  SignProb error:", e$message, "\n"); NULL })
  if (is.null(signprob_df)) signprob_df <- data.frame(vars = character(0))

  marginal_df <- tryCatch(
    compute_marginal_rr(bas_mod, df_temp,
                        use_year = use_year,
                        to_log = to_log,
                        effect_scales = effect_scales),
    error = function(e) { cat("  Marginal error:", e$message, "\n"); NULL })

  combined <- combined %>%
    rowwise() %>%
    mutate(
      stability = classify_stability(
        var_name              = vars_orig,
        pairwise_df           = pairwise_df,
        joint_df              = joint_df,
        cor_mat               = cor_mat,
        signprob_df           = signprob_df,
        sign_method           = stability_sign_method,
        cor_threshold         = cor_threshold,
        joint_ratio_threshold = joint_ratio_threshold,
        sign_stab_threshold   = sign_stab_threshold
      )
    ) %>%
    ungroup() %>%
    left_join(signprob_df %>% dplyr::select(vars, sign_stab, sign_dir, p_pos_cond, p_neg_cond),
              by = c("vars_orig" = "vars"))

  # join marginal RR
  if (!is.null(marginal_df)) {
    combined <- combined %>%
      left_join(marginal_df, by = c("vars_orig" = "vars"))
  } else {
    combined <- combined %>%
      mutate(marg_rr = NA_real_, marg_lci = NA_real_,
             marg_uci = NA_real_, marg_sign = NA_character_)
  }

  results_list[[icd]]  <- combined
  bas_mod_list[[icd]]  <- bas_mod
  pairwise_list[[icd]] <- pairwise_df
  joint_list[[icd]]    <- joint_df
  signprob_list[[icd]] <- signprob_df
  marginal_list[[icd]] <- marginal_df

  cat(sprintf("  Stability: stable=%d collin=%d sign_instab=%d spec_sens=%d\n",
    sum(combined$stability == "-",                      na.rm = TRUE),
    sum(combined$stability == "collinearity-like",      na.rm = TRUE),
    sum(combined$stability == "sign-instability",       na.rm = TRUE),
    sum(combined$stability == "specification-sensitive",na.rm = TRUE)))
}

# ── Compile ───────────────────────────────────────────────────────────────────
bas_res_raw <- bind_rows(results_list) %>%
  filter(!grepl("^Intercept$|^\\(Intercept\\)$|^YEAR$|^WOJ$", vars_orig))

# ── Layer C: FDR ─────────────────────────────────────────────────────────────
bas_res <- compute_fdr_sequential(bas_res_raw, fdr_thresholds) %>%
  mutate(
    high_confidence = probne0 >= pip_high_confidence,
    # is_main = meets FDR <= 0.10 (main results threshold)
    # Table 1 and Table 2 show these; Table S3 shows all thresholds
    is_main         = !is.na(fdr_label) &
                      fdr_label %in% sprintf("\u2264%.0f%%",
                        fdr_thresholds[fdr_thresholds <= 0.10] * 100),
    stab_clean      = sapply(stability, clean_stab),
    stab_type_val   = sapply(stability, stab_type),
    rr_flag         = sapply(stability, rr_marker),
    fdr_label       = if_else(is.na(fdr_label), "-", fdr_label),
    finding         = case_when(
      is_main                      ~ "primary",
      probne0 >= pip_supplementary ~ "supplementary",
      TRUE                         ~ "below threshold"
    ),
    icd10  = factor(as.character(icd10),  levels = icd_order),
    domain = factor(as.character(domain), levels = domain_order)
  )

# BMS + stability summary — computed after FDR so fdr_label is available
stability_summary <- bas_res %>%
  group_by(vars_orig) %>%
  summarise(
    vars_lab      = first(vars_lab),
    domain        = first(as.character(domain)),
    n_icd         = n(),
    n_main        = sum(is_main, na.rm = TRUE),
    mean_pip_bas  = round(mean(probne0,          na.rm = TRUE), 4),
    mean_pip_bms  = round(mean(PIP_BMS,          na.rm = TRUE), 4),
    mean_abs_dpip = round(mean(abs(delta_pip),   na.rm = TRUE), 4),
    mean_rr_bas   = round(mean(postmean_rr,      na.rm = TRUE), 3),
    mean_rr_bms   = round(mean(postmean_bms_rr,  na.rm = TRUE), 3),
    n_sign_instab = sum(stability == "sign-instability", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_pip_bas))

cat("\n── FDR summary per ICD ──\n")
for (tau in sort(fdr_thresholds)) {
  lab   <- sprintf("\u2264%.0f%%", tau * 100)
  n_met <- sum(bas_res$fdr_label == lab, na.rm = TRUE)
  cat(sprintf("  FDR %s: %d predictor-ICD pairs\n", lab, n_met))
}
cat(sprintf("  Supplementary (PIP >= %.2f): %d\n",
            pip_supplementary,
            sum(bas_res$finding == "supplementary", na.rm = TRUE)))

bas_main <- bas_res %>% filter(is_main)
bas_s3   <- bas_res %>% filter(probne0 >= pip_supplementary)

# ============================================================

# ============================================================
# SAVE MODELLING OUTPUTS
# ============================================================
# Bundle everything 02_generate_figures_tables.R needs: the prepared
# data, variable/ICD dictionaries, and all BMA modelling results.

saveRDS(
  list(
    df_raw            = df_raw,
    df                = df,
    woj_spdf          = woj_spdf,
    siatka            = siatka,
    vars              = vars,
    labels_df_en      = labels_df_en,
    icd_df            = icd_df,
    icd_order         = icd_order,
    domain_order      = domain_order,
    to_log            = to_log,
    effect_scales     = effect_scales,
    fdr_thresholds    = fdr_thresholds,
    pip_supplementary = pip_supplementary,
    bas_res_raw       = bas_res_raw,
    bas_res           = bas_res,
    bas_main          = bas_main,
    bas_s3            = bas_s3,
    bas_mod_list      = bas_mod_list,
    results_list      = results_list,
    stability_summary = stability_summary
  ),
  file = paste0(outdir_bma, "bma_results.rds")
)

cat("\nSaved: output/BMA/bma_results.rds\n")
cat("Run 02_generate_figures_tables.R next to produce all manuscript figures and tables.\n")
