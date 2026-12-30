## current cigarretes smoker

current_cig_smker <- chs |>
  filter(cigarettes_smoker != "NA" & plan_quit != "NA") |>
  select(
    age_group,
    sex,
    signgu_code,
    cigarettes_smoker,
    plan_quit,
    marital_status,
    occupational_cat,
    edu_lvl,
    hh_income_q5
  )

current_cig_smker <- current_cig_smker[complete.cases(current_cig_smker), ]

current_cig_smker |>
  filter(cigarettes_smoker)
  tbl_summary(by )
