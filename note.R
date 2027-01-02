required <- c(
  "readxl",
  "magrittr",
  "lubridate",
  "janitor",
  "dplyr",
  "stringr",
  "tidyr",
  "sf",
  "ggplot2",
  "purrr",
  "psych",
  "paletteer",
  "haven",
  "gtsummary",
  "lme4",
  "broom.mixed"
)
to_install <- required[!required %in% installed.packages()[, "Package"]]
if (length(to_install))
  install.packages(to_install)
invisible(sapply(required, library, character.only = TRUE))

## subgroup

ec_m2_sdi <- update(ec_m1, . ~ sdi_q5 + . )
saveRDS(ec_m2_sdi, paste0(model_dir,"ec_m2_sdi.rds"))
ec_m2_sdi <- readRDS(paste0(model_dir,"ec_m2_sdi.rds"))

ec_m2_sdi_tbl <- tbl_regression(ec_m2_sdi, exponentiate = TRUE,
                                 label = list(sdi_q5 ~ "Social deprivation index"),
                                 include = c(sdi_q5)) |>
  bold_labels() |>
  bold_p(t = 0.05)

ec_m2_edi <- update(ec_m1, . ~ edi_q5 + . )
saveRDS(ec_m2_edi, paste0(model_dir,"ec_m2_edi.rds"))
ec_m2_edi <- readRDS(paste0(model_dir,"ec_m2_edi.rds"))

ec_m2_edi_tbl <- tbl_regression(ec_m2_edi, exponentiate = TRUE,
                                 label = list(edi_q5 ~ "Economic deprivation index"),
                                 include = c(edi_q5)) |>
  bold_labels() |>
  bold_p(t = 0.05)


tbl_stack(
  list(ec_m2_sdi_tbl, ec_m2_edi_tbl)
)

###

cig_smk
e_cig_smk
htp_smk

d <- htp_smk

cdi_var <- "cdi_q5"

strata_vars <- c(
  age_group        = "Age (years)",
  sex              = "Sex",
  marital_status   = "Marital status",
  occupational_cat = "Occupational categories",
  edu_lvl          = "Educational level",
  hh_income_q5     = "Household income"
)
covars <- names(strata_vars)

# make sure every variable is a factor (keeps existing level order)
d <- d |>
  mutate(across(all_of(c(covars, cdi_var)),
                ~ if (is.factor(.x)) .x else factor(.x)))

cdi_lv  <- levels(d[[cdi_var]])
results <- list()

for (v in covars) {
  for (lv in levels(d[[v]])) {

    dat  <- d |> filter(.data[[v]] == lv) |> droplevels()

    # adjust for the other covariates; the stratifying variable is constant here
    covs <- setdiff(covars, v)
    covs <- covs[sapply(covs, function(x) nlevels(dat[[x]]) > 1)]   # skip covariates with one level

    f <- reformulate(c(cdi_var, covs, "(1 | signgu_code)"), response = "plan_quit")

    m <- tryCatch(
      glmer(f, data = dat, family = binomial("logit"),
            control = glmerControl(optimizer = "bobyqa")),
      error = function(e) NULL
    )

    # one cell per CDI level: the first is the reference
    cells <- setNames(rep(NA_character_, length(cdi_lv)), cdi_lv)
    cells[cdi_lv[1]] <- "1.00"

    if (!is.null(m)) {
      res <- tidy(m, effects = "fixed", conf.int = TRUE, exponentiate = TRUE) |>
        filter(startsWith(term, cdi_var)) |>
        mutate(cdi = sub(paste0("^", cdi_var), "", term),
               txt = sprintf("%.2f (%.2f to %.2f)", estimate, conf.low, conf.high))
      cells[res$cdi] <- res$txt
    } else {
      message("Model failed for ", v, " = ", lv)
    }

    results[[length(results) + 1]] <- bind_cols(
      tibble(variable = v, level = lv, n = nrow(dat)),
      as_tibble_row(cells)
    )
  }
}


tab <- bind_rows(results) |>
  mutate(variable = factor(variable, levels = covars, labels = strata_vars[covars]))


# column labels with (lowest) and (highest)
lab <- as.list(setNames(cdi_lv, cdi_lv))
lab[[1]]                  <- paste0(cdi_lv[1], " (lowest)")
lab[[length(cdi_lv)]]     <- paste0(cdi_lv[length(cdi_lv)], " (highest)")

fn_tab <- tab |>
  select(-n) |>
  gt(groupname_col = "variable", rowname_col = "level") |>
  tab_spanner(label = "Community Deprivation Index", columns = all_of(cdi_lv)) |>
  sub_missing(missing_text = "-") |>
  cols_align("center", columns = c(all_of(cdi_lv))) |>
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_row_groups()
  ) |>
  tab_footnote("OR from multilevel logistic models fitted within each subgroup, adjusted for the other covariates; first CDI level is the reference.")

ci_excludes_1 <- function(x) {
  m  <- str_match(x, "\\(([0-9.]+) to ([0-9.]+)\\)")
  lo <- as.numeric(m[, 2])
  hi <- as.numeric(m[, 3])
  !is.na(lo) & !is.na(hi) & (lo > 1 | hi < 1)
}

for (col in cdi_lv) {
  sig_rows <- which(ci_excludes_1(tab[[col]]))
  if (length(sig_rows) > 0) {
    fn_tab <- fn_tab |>
      tab_style(
        style     = cell_text(weight = "bold"),
        locations = cells_body(columns = all_of(col), rows = sig_rows)
      )
  }
}

fn_tab

saveRDS(fn_tab, paste0(model_dir,"sub_gr_htp.rds"))

# fn_tab <- readRDS(paste0(model_dir,"sub_gr_htp.rds"))
# fn_tab
