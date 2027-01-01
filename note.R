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

## urbanity

# null_model <- glmer(plan_quit ~ 1 + (1 | signgu_code), family = binomial("logit"), data = cig_smk)
# summary(null_model)


htp_null_model <- glmer(plan_quit ~ 1 + (1 | signgu_code), family = binomial("logit"), data = htp_smk)
htp_m1 <- update(htp_null_model, . ~ . + age_group + sex + marital_status + occupational_cat + edu_lvl + hh_income_q5)
htp_m2 <- update(htp_m1, . ~ cdi_q5 + . )

saveRDS(htp_null_model, paste0(model_dir,"htp_null_model.rds"))
saveRDS(htp_m1, paste0(model_dir,"htp_m1.rds"))
saveRDS(htp_m2, paste0(model_dir,"htp_m2.rds"))

htp_null_model <- readRDS(paste0(model_dir,"htp_null_model.rds"))
htp_m1 <- readRDS(paste0(model_dir,"htp_m1.rds"))
htp_m2 <- readRDS(paste0(model_dir,"htp_m2.rds"))

tbl_4(htp_null_model,htp_m1, htp_m2)

tbl_4 <- function(model0,model1,model2){
  lab <- list(
    age_group        ~ "Age group (years)",
    sex              ~ "Sex",
    marital_status   ~ "Marital status",
    occupational_cat ~ "Occupation",
    edu_lvl          ~ "Education level",
    hh_income_q5     ~ "Household income quintile",
    cdi_q5            ~ "Community deprivation index"
  )

  re_tbl <- bind_rows(
    "Model 1 (Null)"       = re_stats(model0),
    "Model 2 (Individual)" = re_stats(model1),
    "Model 3 (Community)"  = re_stats(model2),
    .id = "model"
  )

  t_model0 <- tbl_regression(model0, exponentiate = TRUE, intercept = TRUE) |>
    bold_labels() |>
    bold_p(t = 0.05) |>
    add_re()

  t_model1 <- tbl_regression(model1, exponentiate = TRUE, label = lab[-7], intercept = TRUE) |>
    bold_labels() |>
    bold_p(t = 0.05) |>
    add_re()

  t_model2 <- tbl_regression(model2, exponentiate = TRUE, label = lab, intercept = TRUE) |>
    bold_labels() |>
    bold_p(t = 0.05) |>
    add_re()

  s0_model <- re_stats(model0); s1_model <- re_stats(model1); s2_model <- re_stats(model2)

  note <- sprintf(
    "Intraclass correlation coefficient (ICC): null model: %.1f%%; Model 1: %.1f%%; Model: 2 %.1f%%.",
    100 * s0_model[["icc"]],
    100 * s1_model[["icc"]],
    100 * s2_model[["icc"]]
  )

  tbl_all_model <- tbl_merge(
    list(t_model0, t_model1, t_model2),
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
    modify_table_body(~ .x |>
                        dplyr::arrange(
                          dplyr::case_when(
                            variable == "(Intercept)" ~ 1L,
                            variable == "cdi_q5"      ~ 2L,
                            variable == "var_district" ~ 4L,
                            variable == "icc"          ~ 5L,
                            TRUE                       ~ 3L
                          )
                        )) |>
    add_variable_group_header(header = "Community-level", variables = c(cdi_q5)) |>
    add_variable_group_header(
      header = "Individual-level",
      variables = c(
        sex,
        age_group,
        marital_status,
        occupational_cat,
        edu_lvl,
        hh_income_q5
      )
    ) |>
    add_variable_group_header(header = "Error variance", variables = c(var_district)) |>
    add_variable_group_header(header = "Fixed effects", variables = "(Intercept)") |>
    as_gt() |>
    gt::tab_source_note(note)

  tbl_all_model
}


