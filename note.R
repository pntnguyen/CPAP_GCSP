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


cig_smk

# m2_sdi <- update(m1, . ~ sdi_q5 + . )
# saveRDS(m2_sdi, paste0(model_dir,"m2_sdi.rds"))
m2_sdi <- readRDS(paste0(model_dir,"m2_sdi.rds"))

m2_sdi_tbl <- tbl_regression(m2_sdi, exponentiate = TRUE,
               label = list(sdi_q5 ~ "Social deprivation index"),
               include = c(sdi_q5)) |>
  bold_labels() |>
  bold_p(t = 0.05)

# m2_edi <- update(m1, . ~ edi_q5 + . )
# saveRDS(m2_edi, paste0(model_dir,"m2_edi.rds"))
m2_edi <- readRDS(paste0(model_dir,"m2_edi.rds"))

m2_edi_tbl <- tbl_regression(m2_edi, exponentiate = TRUE,
                             label = list(edi_q5 ~ "Economic deprivation index"),
                             include = c(edi_q5)) |>
  bold_labels() |>
  bold_p(t = 0.05)


tbl_stack(
  list(m2_sdi_tbl, m2_edi_tbl)
)
