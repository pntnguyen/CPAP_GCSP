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

## cdi

cdi <- cdi |>
  select(address, cdi_q5) |>
  left_join(ggs_code, by = join_by("address" == "full_name"))

## current cigarretes smoker

tbl_1 <- function(data){
  data |>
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
      hh_income_q5 = factor(
        hh_income_q5,
        labels = paste0("Q",1:5)
      )
    ) |>
    left_join(cdi[, c("code_5", "cdi_q5")], by = join_by(signgu_code == code_5)) |>
    tbl_summary(by = plan_quit,
                label = c(sex ~ "Sex",
                          age_group ~ "Age (Years)",
                          marital_status ~ "Marital Status",
                          occupational_cat ~ "Occupational categories",
                          edu_lvl ~ "Education level",
                          hh_income_q5 ~ "Income quintiles",
                          cdi_q5 ~ "Community Deprivation Index"),
                digits = all_categorical() ~ c(0, 1),
                include = c(cdi_q5, plan_quit,sex,age_group,marital_status,occupational_cat, edu_lvl,hh_income_q5)) |>
    add_overall(
      last = FALSE, # Set to TRUE to place the Overall column on the right
      col_label = "**Total**  \nN = {style_number(N)}" # Customize header text
    ) |>
    modify_table_body(~ .x |> relocate(stat_2, .before = stat_1)) |>
    bold_labels() |>
    add_variable_group_header(
      header = "Community-level",
      variables = c(cdi_q5)
    ) |>
    add_variable_group_header(
      header = "Individual-level",
      variables = c(sex,age_group,marital_status,occupational_cat, edu_lvl, hh_income_q5)
    ) |>
    add_p()
}

smokers_cleaned %<>%
  select(
    age_group,
    sex,
    signgu_code,
    cigarettes_smoker,
    htp_smoker,
    e_cig_smoker,
    plan_quit,
    marital_status,
    occupational_cat,
    edu_lvl,
    hh_income_q5
  )

smokers_cleaned |>
  filter(cigarettes_smoker == 1 & plan_quit != "NA") |>
  select(-c(htp_smoker, e_cig_smoker)) |>
  drop_na() |>
  tbl_1() |>
  modify_caption("**Table 1: General characteristics of cigarettes smokers**")

smokers_cleaned |>
  filter(htp_smoker == 1 & plan_quit != "NA") |>
  select(-c(cigarettes_smoker, e_cig_smoker)) |>
  drop_na() |>
  tbl_1() |>
  modify_caption("**Table 2: General characteristics of heated tobacco products smokers**")

smokers_cleaned |>
  filter(e_cig_smoker == 1 & plan_quit != "NA") |>
  select(-c(cigarettes_smoker, htp_smoker)) |>
  drop_na() |>
  tbl_1() |>
  modify_caption("**Table 3: General characteristics of e-cigarettes smokers**")

ggs_code |>
  filter(code_5 == "36110")

cdi |>
  select(address, cdi_q5) |> View()
  left_join(ggs_code, by = join_by("address" == "full_name"))

cdi



