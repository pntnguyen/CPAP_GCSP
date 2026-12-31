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
  "gtsummary"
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

summary(null_model)$coefficients[1] |> exp()

summary(null_model) |> str()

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

re_stats <- function(m) {
  v   <- as.numeric(VarCorr(m)$signgu_code)
  c(var = v,
    icc = v / (v + pi^2 / 3),
    mor = exp(sqrt(2 * v) * qnorm(0.75)))
}

s0 <- re_stats(null_model); s1 <- re_stats(m1); s2 <- re_stats(m2)

note <- sprintf(
  "District-level variance (ICC, MOR): null model %.3f (%.1f%%, %.2f); Model 1 %.3f (%.1f%%, %.2f); Model 2 %.3f (%.1f%%, %.2f). Number of districts: %d; participants: %d.",
  s0["var"], 100 * s0["icc"], s0["mor"],
  s1["var"], 100 * s1["icc"], s1["mor"],
  s2["var"], 100 * s2["icc"], s2["mor"],
  dplyr::n_distinct(model.frame(m2)$signgu_code), nobs(m2)
)

tbl_all |>
  as_gt() |>
  gt::tab_source_note(note)

