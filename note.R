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

## multi level

library(lme4)
library(lme4)
library(broom.mixed)


smokers_cleaned <- smokers_cleaned |>
  filter(plan_quit != "NA") |>
  mutate(
    plan_quit = factor(
      plan_quit,
      levels = c(0, 1),
      labels = c("No (No intention)", "Yes (Have intention)")
    ),
    marital_status = factor(
      marital_status,
      levels = c(0, 1),
      labels = c("Living with spouse", "Living without spouse")
    ),
    occupational_cat = factor(
      occupational_cat,
      levels = c("White", "Pink", "Blue", "Inoccupation")
    ),
    edu_lvl = factor(
      edu_lvl,
      levels = c("Middle school or less", "High school", "College or over")
    ),
    hh_income_q5 = factor(hh_income_q5, labels = paste0("Q", 1:5)),
    signgu_code = factor(signgu_code)
  ) |>
  left_join(cdi[, c("code_5", "cdi_q5")], by = join_by(signgu_code == code_5))

cig_smk <- smokers_cleaned |>
  filter(cigarettes_smoker == 1) |>
  select(-c(htp_smoker, e_cig_smoker)) |>
  drop_na()


null_model <- glmer(plan_quit ~ 1 + (1 | signgu_code), family = binomial("logit"), data = cig_smk)

## likelihood ratio test for null model

fita <- glm(plan_quit ~ 1, data = cig_smk, family = binomial("logit"))

lrt <- -2*(logLik(fita)-logLik(null_model)) |> as.numeric()

p_naive   <- pchisq(lrt, df = 1, lower.tail = FALSE)
p_correct <- 0.5 * p_naive

c(LRT = lrt, p_naive = p_naive, p_correct = p_correct)

### reject the null

###

m1 <- update(null_model, . ~ . + age_group + sex + marital_status + occupational_cat + edu_lvl + hh_income_q5)

summary(m1)

print(m1, correlation=TRUE)

m2 <- update(m1, . ~ cdi_q5 + . )

summary(m2)

##
lab <- list(
  age_group        ~ "Age group (years)",
  sex              ~ "Sex",
  marital_status   ~ "Marital status",
  occupational_cat ~ "Occupation",
  edu_lvl          ~ "Education level",
  hh_income_q5     ~ "Household income quintile",
  cdi_q5            ~ "Community deprivation index"
)

t_m0 <- tbl_regression(null_model, exponentiate = TRUE, intercept = TRUE) |>
  bold_labels() |>
  bold_p(t = 0.05)

t_m1 <- tbl_regression(m1, exponentiate = TRUE, label = lab[-7], intercept = TRUE) |>
  bold_labels() |>
  bold_p(t = 0.05)

t_m2 <- tbl_regression(m2, exponentiate = TRUE, label = lab, intercept = TRUE) |>
  bold_labels() |>
  bold_p(t = 0.05)

tbl_all <- tbl_merge(
  list(t_m0, t_m1, t_m2),
  tab_spanner = c("**Model 1 (Null)**",
                  "**Model 2 (Individual)**",
                  "**Model 3 (Community)**")
) |>
  modify_header(label ~ "**Characteristic**") |>
  modify_caption("**Table 4: ORs for community deprivation and intention to quit smoking using multilevel**")

tbl_all

VarCorr(m1)[["signgu_code"]]

re_stats <- function(m, grp = "signgu_code") {
  v <- as.numeric(VarCorr(m)[[grp]])
  tibble::tibble(
    var_district = v,                                  # district variance (log-odds scale)
    icc          = v / (v + pi^2 / 3)
  )
}

re_tbl <- bind_rows(
  "Model 1 (Null)"       = re_stats(null_model),
  "Model 2 (Individual)" = re_stats(m1),
  "Model 3 (Community)"  = re_stats(m2),
  .id = "model"
)

glance_re <- function(x, ...) re_stats(x)

add_re <- function(tbl) {
  tbl |>
    add_glance_table(
      include = c(var_district),
      label = list(
        var_district ~ "District variance"
        # icc          ~ "ICC (%)"
      ),
      glance_fun = glance_re,
      fmt_fun = list(
        var_district ~ function(x) sprintf("%.3f", x)
        # icc          ~ function(x) sprintf("%.1f", 100 * x)
      )
    )
}


t_m0 <- tbl_regression(null_model, exponentiate = TRUE, intercept = TRUE) |>
  bold_labels() |>
  bold_p(t = 0.05) |>
  add_re()

t_m1 <- tbl_regression(m1, exponentiate = TRUE, label = lab[-7], intercept = TRUE) |>
  bold_labels() |>
  bold_p(t = 0.05) |>
  add_re()

t_m2 <- tbl_regression(m2, exponentiate = TRUE, label = lab, intercept = TRUE) |>
  bold_labels() |>
  bold_p(t = 0.05) |>
  add_re()

note <- sprintf(
  "Intraclass correlation coefficient (ICC): null model %.1f%%; Model 1 %.1f%%; Model 2 %.1f%%.",
  100 * s0[["icc"]],
  100 * s1[["icc"]],
  100 * s2[["icc"]]
)

tbl_merge(
  list(t_m0, t_m1, t_m2),
  tab_spanner = c(
    "**Model 1 (Null)**",
    "**Model 2 (Individual)**",
    "**Model 3 (Community)**"
  )
) |>
  modify_header(label ~ "**Characteristic**") |>
  modify_caption(
    "**Table 4: ORs for community deprivation and intention to quit smoking using multilevel models**"
  ) |>
  modify_table_body(
    ~ .x |>
      dplyr::arrange(
        dplyr::case_when(
          variable == "(Intercept)" ~ 1L,
          variable == "cdi_q5"      ~ 2L,
          variable == "var_district" ~ 4L,
          variable == "icc"          ~ 5L,
          TRUE                       ~ 3L
        )
      )
  )|>
  add_variable_group_header(
    header = "Community-level",
    variables = c(cdi_q5)
  ) |>
  add_variable_group_header(
    header = "Individual-level",
    variables = c(sex,age_group,marital_status,occupational_cat, edu_lvl, hh_income_q5)
  ) |>
  add_variable_group_header(
    header = "Error variance",
    variables = c(var_district)
  ) |>
  add_variable_group_header(
    header = "Fixed effects",
    variables = "(Intercept)"
  )|>
  as_gt() |>
  gt::tab_source_note(note)

