# Analysis

## Library


::: {.cell}

```{.r .cell-code}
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
  "broom.mixed",
  "gt",
  "tibble"
)
```
:::


Installing those that are not installed yet:


::: {.cell}

```{.r .cell-code}
to_install <- required[!required %in% installed.packages()[, "Package"]]
if (length(to_install))
  install.packages(to_install)
```
:::


Loading the packages for interactive use:


::: {.cell}

```{.r .cell-code}
invisible(sapply(required, library, character.only = TRUE))
```
:::


## Constant


::: {.cell}

```{.r .cell-code}
cleaned_dir <- "../data/cleaned/"
```
:::


Model path


::: {.cell}

```{.r .cell-code}
model_dir <- "../data/model/"
```
:::


## Import data

Gugunsi code


::: {.cell}

```{.r .cell-code}
ggs_code <- readRDS(paste0(cleaned_dir,"ggs_code.rds"))
```
:::


Korea map


::: {.cell}

```{.r .cell-code}
kor_map <- readRDS(paste0(cleaned_dir,"kor_map_ggs.rds"))
```
:::


CDI data


::: {.cell}

```{.r .cell-code}
cdi <- readRDS(paste0(cleaned_dir,"cdi.rds"))
```
:::



CHS data


::: {.cell}

```{.r .cell-code}
smokers_cleaned <- readRDS(paste0(cleaned_dir,"smokers_cleaned.rds"))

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
```
:::


## Function

To generate table 1


::: {.cell}

```{.r .cell-code}
tbl_1 <- function(data){
  data |>
    tbl_summary(by = plan_quit,
                label = c(sex ~ "Sex",
                          age_group ~ "Age (Years)",
                          marital_status ~ "Marital Status",
                          occupational_cat ~ "Occupational categories",
                          edu_lvl ~ "Education level",
                          hh_income_q5 ~ "Income quintiles",
                          cdi_q5 ~ "Community Deprivation Index"),
                digits = all_categorical() ~ c(0, 1),
                statistic = all_categorical() ~ "{n} ({p}%)",
                include = c(cdi_q5, plan_quit,sex,age_group,marital_status,
                            occupational_cat, edu_lvl,hh_income_q5)) |>
    modify_header(
      all_stat_cols(stat_0 = FALSE) ~
        "**{level}**  \nN = {style_number(n)} ({style_percent(p, digits = 2)}%)"
    ) |> 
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
```
:::


To generate table for multilevel analysis 


::: {.cell}

```{.r .cell-code}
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

re_stats <- function(m, grp = "signgu_code") {
  v <- as.numeric(VarCorr(m)[[grp]])
  tibble::tibble(
    var_district = v,                                  # district variance (log-odds scale)
    icc          = v / (v + pi^2 / 3)
  )
}
```
:::



::: {.cell}

```{.r .cell-code}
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
```
:::



## Descriptive analysis

Join cdi and ggs code


::: {.cell}

```{.r .cell-code}
cdi <- cdi |>
  select(address, cdi_q5) |>
  left_join(ggs_code, by = join_by("address" == "full_name"))
```
:::


### Population characteristic

::: {.panel-tabset .nav-pills}

#### Cigarettes smokers


::: {.cell}

```{.r .cell-code}
cig_smk <- smokers_cleaned |>
  filter(cigarettes_smoker == 1) |>
  select(-c(htp_smoker, e_cig_smoker)) |> 
  drop_na() 

cig_smk |>
  tbl_1() |> 
  modify_caption("**Table 1: General characteristics of cigarettes smokers**")
```

::: {.cell-output-display}

```{=html}
<div id="gfqqnbugyb" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#gfqqnbugyb table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}

#gfqqnbugyb thead, #gfqqnbugyb tbody, #gfqqnbugyb tfoot, #gfqqnbugyb tr, #gfqqnbugyb td, #gfqqnbugyb th {
  border-style: none;
}

#gfqqnbugyb p {
  margin: 0;
  padding: 0;
}

#gfqqnbugyb .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}

#gfqqnbugyb .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}

#gfqqnbugyb .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}

#gfqqnbugyb .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}

#gfqqnbugyb .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#gfqqnbugyb .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#gfqqnbugyb .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#gfqqnbugyb .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}

#gfqqnbugyb .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}

#gfqqnbugyb .gt_column_spanner_outer:first-child {
  padding-left: 0;
}

#gfqqnbugyb .gt_column_spanner_outer:last-child {
  padding-right: 0;
}

#gfqqnbugyb .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}

#gfqqnbugyb .gt_spanner_row {
  border-bottom-style: hidden;
}

#gfqqnbugyb .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}

#gfqqnbugyb .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}

#gfqqnbugyb .gt_from_md > :first-child {
  margin-top: 0;
}

#gfqqnbugyb .gt_from_md > :last-child {
  margin-bottom: 0;
}

#gfqqnbugyb .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}

#gfqqnbugyb .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}

#gfqqnbugyb .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}

#gfqqnbugyb .gt_row_group_first td {
  border-top-width: 2px;
}

#gfqqnbugyb .gt_row_group_first th {
  border-top-width: 2px;
}

#gfqqnbugyb .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#gfqqnbugyb .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}

#gfqqnbugyb .gt_first_summary_row.thick {
  border-top-width: 2px;
}

#gfqqnbugyb .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#gfqqnbugyb .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#gfqqnbugyb .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}

#gfqqnbugyb .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}

#gfqqnbugyb .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}

#gfqqnbugyb .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#gfqqnbugyb .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#gfqqnbugyb .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#gfqqnbugyb .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#gfqqnbugyb .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#gfqqnbugyb .gt_left {
  text-align: left;
}

#gfqqnbugyb .gt_center {
  text-align: center;
}

#gfqqnbugyb .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}

#gfqqnbugyb .gt_font_normal {
  font-weight: normal;
}

#gfqqnbugyb .gt_font_bold {
  font-weight: bold;
}

#gfqqnbugyb .gt_font_italic {
  font-style: italic;
}

#gfqqnbugyb .gt_super {
  font-size: 65%;
}

#gfqqnbugyb .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}

#gfqqnbugyb .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}

#gfqqnbugyb .gt_indent_1 {
  text-indent: 5px;
}

#gfqqnbugyb .gt_indent_2 {
  text-indent: 10px;
}

#gfqqnbugyb .gt_indent_3 {
  text-indent: 15px;
}

#gfqqnbugyb .gt_indent_4 {
  text-indent: 20px;
}

#gfqqnbugyb .gt_indent_5 {
  text-indent: 25px;
}

#gfqqnbugyb .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}

#gfqqnbugyb div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <caption><span data-qmd-base64="KipUYWJsZSAxOiBHZW5lcmFsIGNoYXJhY3RlcmlzdGljcyBvZiBjaWdhcmV0dGVzIHNtb2tlcnMqKg=="><span class='gt_from_md'><strong>Table 1: General characteristics of cigarettes smokers</strong></span></span></caption>
  <thead>
    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="label"><span data-qmd-base64="KipDaGFyYWN0ZXJpc3RpYyoq"><span class='gt_from_md'><strong>Characteristic</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="stat_0"><span data-qmd-base64="KipUb3RhbCoqICAKTiA9IDMzLDk2MQ=="><span class='gt_from_md'><strong>Total</strong><br />
N = 33,961</span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="stat_2"><span data-qmd-base64="KipZZXMgKEhhdmUgaW50ZW50aW9uKSoqICAKTiA9IDExLDg4MCAoMzQuOTglKQ=="><span class='gt_from_md'><strong>Yes (Have intention)</strong><br />
N = 11,880 (34.98%)</span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="stat_1"><span data-qmd-base64="KipObyAoTm8gaW50ZW50aW9uKSoqICAKTiA9IDIyLDA4MSAoNjUuMDIlKQ=="><span class='gt_from_md'><strong>No (No intention)</strong><br />
N = 22,081 (65.02%)</span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>2</sup></span></th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="label" class="gt_row gt_left">Community-level</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Community Deprivation Index</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1 (Least deprived)</td>
<td headers="stat_0" class="gt_row gt_center">7,273 (21.4%)</td>
<td headers="stat_2" class="gt_row gt_center">2,789 (23.5%)</td>
<td headers="stat_1" class="gt_row gt_center">4,484 (20.3%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="stat_0" class="gt_row gt_center">7,000 (20.6%)</td>
<td headers="stat_2" class="gt_row gt_center">2,492 (21.0%)</td>
<td headers="stat_1" class="gt_row gt_center">4,508 (20.4%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="stat_0" class="gt_row gt_center">6,995 (20.6%)</td>
<td headers="stat_2" class="gt_row gt_center">2,463 (20.7%)</td>
<td headers="stat_1" class="gt_row gt_center">4,532 (20.5%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="stat_0" class="gt_row gt_center">6,497 (19.1%)</td>
<td headers="stat_2" class="gt_row gt_center">2,178 (18.3%)</td>
<td headers="stat_1" class="gt_row gt_center">4,319 (19.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5 (Most deprived)</td>
<td headers="stat_0" class="gt_row gt_center">6,196 (18.2%)</td>
<td headers="stat_2" class="gt_row gt_center">1,958 (16.5%)</td>
<td headers="stat_1" class="gt_row gt_center">4,238 (19.2%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">Individual-level</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Sex</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Male</td>
<td headers="stat_0" class="gt_row gt_center">30,120 (88.7%)</td>
<td headers="stat_2" class="gt_row gt_center">10,447 (87.9%)</td>
<td headers="stat_1" class="gt_row gt_center">19,673 (89.1%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Female</td>
<td headers="stat_0" class="gt_row gt_center">3,841 (11.3%)</td>
<td headers="stat_2" class="gt_row gt_center">1,433 (12.1%)</td>
<td headers="stat_1" class="gt_row gt_center">2,408 (10.9%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Age (Years)</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.002</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    19-29</td>
<td headers="stat_0" class="gt_row gt_center">3,106 (9.1%)</td>
<td headers="stat_2" class="gt_row gt_center">1,062 (8.9%)</td>
<td headers="stat_1" class="gt_row gt_center">2,044 (9.3%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    30-39</td>
<td headers="stat_0" class="gt_row gt_center">3,789 (11.2%)</td>
<td headers="stat_2" class="gt_row gt_center">1,316 (11.1%)</td>
<td headers="stat_1" class="gt_row gt_center">2,473 (11.2%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    40-49</td>
<td headers="stat_0" class="gt_row gt_center">6,213 (18.3%)</td>
<td headers="stat_2" class="gt_row gt_center">2,208 (18.6%)</td>
<td headers="stat_1" class="gt_row gt_center">4,005 (18.1%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    50-59</td>
<td headers="stat_0" class="gt_row gt_center">8,560 (25.2%)</td>
<td headers="stat_2" class="gt_row gt_center">3,128 (26.3%)</td>
<td headers="stat_1" class="gt_row gt_center">5,432 (24.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    >=60</td>
<td headers="stat_0" class="gt_row gt_center">12,293 (36.2%)</td>
<td headers="stat_2" class="gt_row gt_center">4,166 (35.1%)</td>
<td headers="stat_1" class="gt_row gt_center">8,127 (36.8%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Marital Status</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living with spouse</td>
<td headers="stat_0" class="gt_row gt_center">19,057 (56.1%)</td>
<td headers="stat_2" class="gt_row gt_center">7,025 (59.1%)</td>
<td headers="stat_1" class="gt_row gt_center">12,032 (54.5%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living without spouse</td>
<td headers="stat_0" class="gt_row gt_center">14,904 (43.9%)</td>
<td headers="stat_2" class="gt_row gt_center">4,855 (40.9%)</td>
<td headers="stat_1" class="gt_row gt_center">10,049 (45.5%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Occupational categories</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    White</td>
<td headers="stat_0" class="gt_row gt_center">6,419 (18.9%)</td>
<td headers="stat_2" class="gt_row gt_center">2,533 (21.3%)</td>
<td headers="stat_1" class="gt_row gt_center">3,886 (17.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Pink</td>
<td headers="stat_0" class="gt_row gt_center">4,441 (13.1%)</td>
<td headers="stat_2" class="gt_row gt_center">1,628 (13.7%)</td>
<td headers="stat_1" class="gt_row gt_center">2,813 (12.7%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Blue</td>
<td headers="stat_0" class="gt_row gt_center">15,211 (44.8%)</td>
<td headers="stat_2" class="gt_row gt_center">5,032 (42.4%)</td>
<td headers="stat_1" class="gt_row gt_center">10,179 (46.1%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Inoccupation</td>
<td headers="stat_0" class="gt_row gt_center">7,890 (23.2%)</td>
<td headers="stat_2" class="gt_row gt_center">2,687 (22.6%)</td>
<td headers="stat_1" class="gt_row gt_center">5,203 (23.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Education level</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Middle school or less</td>
<td headers="stat_0" class="gt_row gt_center">6,461 (19.0%)</td>
<td headers="stat_2" class="gt_row gt_center">1,883 (15.9%)</td>
<td headers="stat_1" class="gt_row gt_center">4,578 (20.7%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    High school</td>
<td headers="stat_0" class="gt_row gt_center">13,877 (40.9%)</td>
<td headers="stat_2" class="gt_row gt_center">4,619 (38.9%)</td>
<td headers="stat_1" class="gt_row gt_center">9,258 (41.9%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    College or over</td>
<td headers="stat_0" class="gt_row gt_center">13,623 (40.1%)</td>
<td headers="stat_2" class="gt_row gt_center">5,378 (45.3%)</td>
<td headers="stat_1" class="gt_row gt_center">8,245 (37.3%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Income quintiles</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1</td>
<td headers="stat_0" class="gt_row gt_center">6,076 (17.9%)</td>
<td headers="stat_2" class="gt_row gt_center">1,957 (16.5%)</td>
<td headers="stat_1" class="gt_row gt_center">4,119 (18.7%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="stat_0" class="gt_row gt_center">6,525 (19.2%)</td>
<td headers="stat_2" class="gt_row gt_center">2,187 (18.4%)</td>
<td headers="stat_1" class="gt_row gt_center">4,338 (19.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="stat_0" class="gt_row gt_center">6,924 (20.4%)</td>
<td headers="stat_2" class="gt_row gt_center">2,417 (20.3%)</td>
<td headers="stat_1" class="gt_row gt_center">4,507 (20.4%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="stat_0" class="gt_row gt_center">7,303 (21.5%)</td>
<td headers="stat_2" class="gt_row gt_center">2,615 (22.0%)</td>
<td headers="stat_1" class="gt_row gt_center">4,688 (21.2%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5</td>
<td headers="stat_0" class="gt_row gt_center">7,133 (21.0%)</td>
<td headers="stat_2" class="gt_row gt_center">2,704 (22.8%)</td>
<td headers="stat_1" class="gt_row gt_center">4,429 (20.1%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_footnotes">
      <td class="gt_footnote" colspan="5"><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span> <span data-qmd-base64="biAoJSk="><span class='gt_from_md'>n (%)</span></span></td>
    </tr>
    <tr class="gt_footnotes">
      <td class="gt_footnote" colspan="5"><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>2</sup></span> <span data-qmd-base64="UGVhcnNvbidzIENoaS1zcXVhcmVkIHRlc3Q="><span class='gt_from_md'>Pearson’s Chi-squared test</span></span></td>
    </tr>
  </tfoot>
</table>
</div>
```

:::
:::



#### Heated tobacco products smokers


::: {.cell}

```{.r .cell-code}
htp_smk <- smokers_cleaned |>
  filter(htp_smoker == 1) |>
  select(-c(cigarettes_smoker, e_cig_smoker)) |> 
  drop_na()

htp_smk |>
  tbl_1() |> 
  modify_caption("**Table 2: General characteristics of heated tobacco products smokers**")
```

::: {.cell-output-display}

```{=html}
<div id="iavgaxibvv" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#iavgaxibvv table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}

#iavgaxibvv thead, #iavgaxibvv tbody, #iavgaxibvv tfoot, #iavgaxibvv tr, #iavgaxibvv td, #iavgaxibvv th {
  border-style: none;
}

#iavgaxibvv p {
  margin: 0;
  padding: 0;
}

#iavgaxibvv .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}

#iavgaxibvv .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}

#iavgaxibvv .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}

#iavgaxibvv .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}

#iavgaxibvv .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#iavgaxibvv .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#iavgaxibvv .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#iavgaxibvv .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}

#iavgaxibvv .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}

#iavgaxibvv .gt_column_spanner_outer:first-child {
  padding-left: 0;
}

#iavgaxibvv .gt_column_spanner_outer:last-child {
  padding-right: 0;
}

#iavgaxibvv .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}

#iavgaxibvv .gt_spanner_row {
  border-bottom-style: hidden;
}

#iavgaxibvv .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}

#iavgaxibvv .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}

#iavgaxibvv .gt_from_md > :first-child {
  margin-top: 0;
}

#iavgaxibvv .gt_from_md > :last-child {
  margin-bottom: 0;
}

#iavgaxibvv .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}

#iavgaxibvv .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}

#iavgaxibvv .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}

#iavgaxibvv .gt_row_group_first td {
  border-top-width: 2px;
}

#iavgaxibvv .gt_row_group_first th {
  border-top-width: 2px;
}

#iavgaxibvv .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#iavgaxibvv .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}

#iavgaxibvv .gt_first_summary_row.thick {
  border-top-width: 2px;
}

#iavgaxibvv .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#iavgaxibvv .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#iavgaxibvv .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}

#iavgaxibvv .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}

#iavgaxibvv .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}

#iavgaxibvv .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#iavgaxibvv .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#iavgaxibvv .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#iavgaxibvv .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#iavgaxibvv .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#iavgaxibvv .gt_left {
  text-align: left;
}

#iavgaxibvv .gt_center {
  text-align: center;
}

#iavgaxibvv .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}

#iavgaxibvv .gt_font_normal {
  font-weight: normal;
}

#iavgaxibvv .gt_font_bold {
  font-weight: bold;
}

#iavgaxibvv .gt_font_italic {
  font-style: italic;
}

#iavgaxibvv .gt_super {
  font-size: 65%;
}

#iavgaxibvv .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}

#iavgaxibvv .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}

#iavgaxibvv .gt_indent_1 {
  text-indent: 5px;
}

#iavgaxibvv .gt_indent_2 {
  text-indent: 10px;
}

#iavgaxibvv .gt_indent_3 {
  text-indent: 15px;
}

#iavgaxibvv .gt_indent_4 {
  text-indent: 20px;
}

#iavgaxibvv .gt_indent_5 {
  text-indent: 25px;
}

#iavgaxibvv .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}

#iavgaxibvv div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <caption><span data-qmd-base64="KipUYWJsZSAyOiBHZW5lcmFsIGNoYXJhY3RlcmlzdGljcyBvZiBoZWF0ZWQgdG9iYWNjbyBwcm9kdWN0cyBzbW9rZXJzKio="><span class='gt_from_md'><strong>Table 2: General characteristics of heated tobacco products smokers</strong></span></span></caption>
  <thead>
    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="label"><span data-qmd-base64="KipDaGFyYWN0ZXJpc3RpYyoq"><span class='gt_from_md'><strong>Characteristic</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="stat_0"><span data-qmd-base64="KipUb3RhbCoqICAKTiA9IDcsNzg4"><span class='gt_from_md'><strong>Total</strong><br />
N = 7,788</span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="stat_2"><span data-qmd-base64="KipZZXMgKEhhdmUgaW50ZW50aW9uKSoqICAKTiA9IDIsODMzICgzNi4zOCUp"><span class='gt_from_md'><strong>Yes (Have intention)</strong><br />
N = 2,833 (36.38%)</span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="stat_1"><span data-qmd-base64="KipObyAoTm8gaW50ZW50aW9uKSoqICAKTiA9IDQsOTU1ICg2My42MiUp"><span class='gt_from_md'><strong>No (No intention)</strong><br />
N = 4,955 (63.62%)</span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>2</sup></span></th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="label" class="gt_row gt_left">Community-level</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Community Deprivation Index</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.7</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1 (Least deprived)</td>
<td headers="stat_0" class="gt_row gt_center">2,468 (31.7%)</td>
<td headers="stat_2" class="gt_row gt_center">909 (32.1%)</td>
<td headers="stat_1" class="gt_row gt_center">1,559 (31.5%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="stat_0" class="gt_row gt_center">1,856 (23.8%)</td>
<td headers="stat_2" class="gt_row gt_center">671 (23.7%)</td>
<td headers="stat_1" class="gt_row gt_center">1,185 (23.9%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="stat_0" class="gt_row gt_center">1,585 (20.4%)</td>
<td headers="stat_2" class="gt_row gt_center">591 (20.9%)</td>
<td headers="stat_1" class="gt_row gt_center">994 (20.1%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="stat_0" class="gt_row gt_center">1,109 (14.2%)</td>
<td headers="stat_2" class="gt_row gt_center">386 (13.6%)</td>
<td headers="stat_1" class="gt_row gt_center">723 (14.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5 (Most deprived)</td>
<td headers="stat_0" class="gt_row gt_center">770 (9.9%)</td>
<td headers="stat_2" class="gt_row gt_center">276 (9.7%)</td>
<td headers="stat_1" class="gt_row gt_center">494 (10.0%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">Individual-level</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Sex</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.007</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Male</td>
<td headers="stat_0" class="gt_row gt_center">6,669 (85.6%)</td>
<td headers="stat_2" class="gt_row gt_center">2,386 (84.2%)</td>
<td headers="stat_1" class="gt_row gt_center">4,283 (86.4%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Female</td>
<td headers="stat_0" class="gt_row gt_center">1,119 (14.4%)</td>
<td headers="stat_2" class="gt_row gt_center">447 (15.8%)</td>
<td headers="stat_1" class="gt_row gt_center">672 (13.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Age (Years)</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.007</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    19-29</td>
<td headers="stat_0" class="gt_row gt_center">1,580 (20.3%)</td>
<td headers="stat_2" class="gt_row gt_center">527 (18.6%)</td>
<td headers="stat_1" class="gt_row gt_center">1,053 (21.3%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    30-39</td>
<td headers="stat_0" class="gt_row gt_center">1,958 (25.1%)</td>
<td headers="stat_2" class="gt_row gt_center">704 (24.8%)</td>
<td headers="stat_1" class="gt_row gt_center">1,254 (25.3%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    40-49</td>
<td headers="stat_0" class="gt_row gt_center">2,270 (29.1%)</td>
<td headers="stat_2" class="gt_row gt_center">823 (29.1%)</td>
<td headers="stat_1" class="gt_row gt_center">1,447 (29.2%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    50-59</td>
<td headers="stat_0" class="gt_row gt_center">1,464 (18.8%)</td>
<td headers="stat_2" class="gt_row gt_center">577 (20.4%)</td>
<td headers="stat_1" class="gt_row gt_center">887 (17.9%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    >=60</td>
<td headers="stat_0" class="gt_row gt_center">516 (6.6%)</td>
<td headers="stat_2" class="gt_row gt_center">202 (7.1%)</td>
<td headers="stat_1" class="gt_row gt_center">314 (6.3%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Marital Status</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living with spouse</td>
<td headers="stat_0" class="gt_row gt_center">4,130 (53.0%)</td>
<td headers="stat_2" class="gt_row gt_center">1,623 (57.3%)</td>
<td headers="stat_1" class="gt_row gt_center">2,507 (50.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living without spouse</td>
<td headers="stat_0" class="gt_row gt_center">3,658 (47.0%)</td>
<td headers="stat_2" class="gt_row gt_center">1,210 (42.7%)</td>
<td headers="stat_1" class="gt_row gt_center">2,448 (49.4%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Occupational categories</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.12</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    White</td>
<td headers="stat_0" class="gt_row gt_center">3,033 (38.9%)</td>
<td headers="stat_2" class="gt_row gt_center">1,117 (39.4%)</td>
<td headers="stat_1" class="gt_row gt_center">1,916 (38.7%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Pink</td>
<td headers="stat_0" class="gt_row gt_center">1,453 (18.7%)</td>
<td headers="stat_2" class="gt_row gt_center">531 (18.7%)</td>
<td headers="stat_1" class="gt_row gt_center">922 (18.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Blue</td>
<td headers="stat_0" class="gt_row gt_center">2,286 (29.4%)</td>
<td headers="stat_2" class="gt_row gt_center">791 (27.9%)</td>
<td headers="stat_1" class="gt_row gt_center">1,495 (30.2%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Inoccupation</td>
<td headers="stat_0" class="gt_row gt_center">1,016 (13.0%)</td>
<td headers="stat_2" class="gt_row gt_center">394 (13.9%)</td>
<td headers="stat_1" class="gt_row gt_center">622 (12.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Education level</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.003</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Middle school or less</td>
<td headers="stat_0" class="gt_row gt_center">216 (2.8%)</td>
<td headers="stat_2" class="gt_row gt_center">73 (2.6%)</td>
<td headers="stat_1" class="gt_row gt_center">143 (2.9%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    High school</td>
<td headers="stat_0" class="gt_row gt_center">2,323 (29.8%)</td>
<td headers="stat_2" class="gt_row gt_center">782 (27.6%)</td>
<td headers="stat_1" class="gt_row gt_center">1,541 (31.1%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    College or over</td>
<td headers="stat_0" class="gt_row gt_center">5,249 (67.4%)</td>
<td headers="stat_2" class="gt_row gt_center">1,978 (69.8%)</td>
<td headers="stat_1" class="gt_row gt_center">3,271 (66.0%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Income quintiles</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.040</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1</td>
<td headers="stat_0" class="gt_row gt_center">487 (6.3%)</td>
<td headers="stat_2" class="gt_row gt_center">183 (6.5%)</td>
<td headers="stat_1" class="gt_row gt_center">304 (6.1%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="stat_0" class="gt_row gt_center">1,021 (13.1%)</td>
<td headers="stat_2" class="gt_row gt_center">332 (11.7%)</td>
<td headers="stat_1" class="gt_row gt_center">689 (13.9%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="stat_0" class="gt_row gt_center">1,515 (19.5%)</td>
<td headers="stat_2" class="gt_row gt_center">579 (20.4%)</td>
<td headers="stat_1" class="gt_row gt_center">936 (18.9%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="stat_0" class="gt_row gt_center">2,091 (26.8%)</td>
<td headers="stat_2" class="gt_row gt_center">779 (27.5%)</td>
<td headers="stat_1" class="gt_row gt_center">1,312 (26.5%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5</td>
<td headers="stat_0" class="gt_row gt_center">2,674 (34.3%)</td>
<td headers="stat_2" class="gt_row gt_center">960 (33.9%)</td>
<td headers="stat_1" class="gt_row gt_center">1,714 (34.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_footnotes">
      <td class="gt_footnote" colspan="5"><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span> <span data-qmd-base64="biAoJSk="><span class='gt_from_md'>n (%)</span></span></td>
    </tr>
    <tr class="gt_footnotes">
      <td class="gt_footnote" colspan="5"><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>2</sup></span> <span data-qmd-base64="UGVhcnNvbidzIENoaS1zcXVhcmVkIHRlc3Q="><span class='gt_from_md'>Pearson’s Chi-squared test</span></span></td>
    </tr>
  </tfoot>
</table>
</div>
```

:::
:::


#### E-cigarettes smokers


::: {.cell}

```{.r .cell-code}
e_cig_smk <- smokers_cleaned |>
  filter(e_cig_smoker == 1) |>
  select(-c(cigarettes_smoker, htp_smoker)) |> 
  drop_na()

e_cig_smk |>
  tbl_1() |> 
  modify_caption("**Table 3: General characteristics of e-cigarettes smokers**")
```

::: {.cell-output-display}

```{=html}
<div id="runevvsgvl" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#runevvsgvl table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}

#runevvsgvl thead, #runevvsgvl tbody, #runevvsgvl tfoot, #runevvsgvl tr, #runevvsgvl td, #runevvsgvl th {
  border-style: none;
}

#runevvsgvl p {
  margin: 0;
  padding: 0;
}

#runevvsgvl .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}

#runevvsgvl .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}

#runevvsgvl .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}

#runevvsgvl .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}

#runevvsgvl .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#runevvsgvl .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#runevvsgvl .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#runevvsgvl .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}

#runevvsgvl .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}

#runevvsgvl .gt_column_spanner_outer:first-child {
  padding-left: 0;
}

#runevvsgvl .gt_column_spanner_outer:last-child {
  padding-right: 0;
}

#runevvsgvl .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}

#runevvsgvl .gt_spanner_row {
  border-bottom-style: hidden;
}

#runevvsgvl .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}

#runevvsgvl .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}

#runevvsgvl .gt_from_md > :first-child {
  margin-top: 0;
}

#runevvsgvl .gt_from_md > :last-child {
  margin-bottom: 0;
}

#runevvsgvl .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}

#runevvsgvl .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}

#runevvsgvl .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}

#runevvsgvl .gt_row_group_first td {
  border-top-width: 2px;
}

#runevvsgvl .gt_row_group_first th {
  border-top-width: 2px;
}

#runevvsgvl .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#runevvsgvl .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}

#runevvsgvl .gt_first_summary_row.thick {
  border-top-width: 2px;
}

#runevvsgvl .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#runevvsgvl .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#runevvsgvl .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}

#runevvsgvl .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}

#runevvsgvl .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}

#runevvsgvl .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#runevvsgvl .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#runevvsgvl .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#runevvsgvl .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#runevvsgvl .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#runevvsgvl .gt_left {
  text-align: left;
}

#runevvsgvl .gt_center {
  text-align: center;
}

#runevvsgvl .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}

#runevvsgvl .gt_font_normal {
  font-weight: normal;
}

#runevvsgvl .gt_font_bold {
  font-weight: bold;
}

#runevvsgvl .gt_font_italic {
  font-style: italic;
}

#runevvsgvl .gt_super {
  font-size: 65%;
}

#runevvsgvl .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}

#runevvsgvl .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}

#runevvsgvl .gt_indent_1 {
  text-indent: 5px;
}

#runevvsgvl .gt_indent_2 {
  text-indent: 10px;
}

#runevvsgvl .gt_indent_3 {
  text-indent: 15px;
}

#runevvsgvl .gt_indent_4 {
  text-indent: 20px;
}

#runevvsgvl .gt_indent_5 {
  text-indent: 25px;
}

#runevvsgvl .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}

#runevvsgvl div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <caption><span data-qmd-base64="KipUYWJsZSAzOiBHZW5lcmFsIGNoYXJhY3RlcmlzdGljcyBvZiBlLWNpZ2FyZXR0ZXMgc21va2Vycyoq"><span class='gt_from_md'><strong>Table 3: General characteristics of e-cigarettes smokers</strong></span></span></caption>
  <thead>
    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="1" colspan="1" scope="col" id="label"><span data-qmd-base64="KipDaGFyYWN0ZXJpc3RpYyoq"><span class='gt_from_md'><strong>Characteristic</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="stat_0"><span data-qmd-base64="KipUb3RhbCoqICAKTiA9IDgsODUx"><span class='gt_from_md'><strong>Total</strong><br />
N = 8,851</span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="stat_2"><span data-qmd-base64="KipZZXMgKEhhdmUgaW50ZW50aW9uKSoqICAKTiA9IDMsMjU0ICgzNi43NiUp"><span class='gt_from_md'><strong>Yes (Have intention)</strong><br />
N = 3,254 (36.76%)</span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="stat_1"><span data-qmd-base64="KipObyAoTm8gaW50ZW50aW9uKSoqICAKTiA9IDUsNTk3ICg2My4yNCUp"><span class='gt_from_md'><strong>No (No intention)</strong><br />
N = 5,597 (63.24%)</span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>2</sup></span></th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="label" class="gt_row gt_left">Community-level</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Community Deprivation Index</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.10</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1 (Least deprived)</td>
<td headers="stat_0" class="gt_row gt_center">2,739 (30.9%)</td>
<td headers="stat_2" class="gt_row gt_center">1,014 (31.2%)</td>
<td headers="stat_1" class="gt_row gt_center">1,725 (30.8%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="stat_0" class="gt_row gt_center">2,134 (24.1%)</td>
<td headers="stat_2" class="gt_row gt_center">828 (25.4%)</td>
<td headers="stat_1" class="gt_row gt_center">1,306 (23.3%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="stat_0" class="gt_row gt_center">1,811 (20.5%)</td>
<td headers="stat_2" class="gt_row gt_center">659 (20.3%)</td>
<td headers="stat_1" class="gt_row gt_center">1,152 (20.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="stat_0" class="gt_row gt_center">1,225 (13.8%)</td>
<td headers="stat_2" class="gt_row gt_center">427 (13.1%)</td>
<td headers="stat_1" class="gt_row gt_center">798 (14.3%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5 (Most deprived)</td>
<td headers="stat_0" class="gt_row gt_center">942 (10.6%)</td>
<td headers="stat_2" class="gt_row gt_center">326 (10.0%)</td>
<td headers="stat_1" class="gt_row gt_center">616 (11.0%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">Individual-level</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Sex</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.002</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Male</td>
<td headers="stat_0" class="gt_row gt_center">7,521 (85.0%)</td>
<td headers="stat_2" class="gt_row gt_center">2,714 (83.4%)</td>
<td headers="stat_1" class="gt_row gt_center">4,807 (85.9%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Female</td>
<td headers="stat_0" class="gt_row gt_center">1,330 (15.0%)</td>
<td headers="stat_2" class="gt_row gt_center">540 (16.6%)</td>
<td headers="stat_1" class="gt_row gt_center">790 (14.1%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Age (Years)</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    19-29</td>
<td headers="stat_0" class="gt_row gt_center">2,243 (25.3%)</td>
<td headers="stat_2" class="gt_row gt_center">790 (24.3%)</td>
<td headers="stat_1" class="gt_row gt_center">1,453 (26.0%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    30-39</td>
<td headers="stat_0" class="gt_row gt_center">2,460 (27.8%)</td>
<td headers="stat_2" class="gt_row gt_center">843 (25.9%)</td>
<td headers="stat_1" class="gt_row gt_center">1,617 (28.9%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    40-49</td>
<td headers="stat_0" class="gt_row gt_center">2,213 (25.0%)</td>
<td headers="stat_2" class="gt_row gt_center">829 (25.5%)</td>
<td headers="stat_1" class="gt_row gt_center">1,384 (24.7%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    50-59</td>
<td headers="stat_0" class="gt_row gt_center">1,269 (14.3%)</td>
<td headers="stat_2" class="gt_row gt_center">493 (15.2%)</td>
<td headers="stat_1" class="gt_row gt_center">776 (13.9%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    >=60</td>
<td headers="stat_0" class="gt_row gt_center">666 (7.5%)</td>
<td headers="stat_2" class="gt_row gt_center">299 (9.2%)</td>
<td headers="stat_1" class="gt_row gt_center">367 (6.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Marital Status</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living with spouse</td>
<td headers="stat_0" class="gt_row gt_center">4,090 (46.2%)</td>
<td headers="stat_2" class="gt_row gt_center">1,605 (49.3%)</td>
<td headers="stat_1" class="gt_row gt_center">2,485 (44.4%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living without spouse</td>
<td headers="stat_0" class="gt_row gt_center">4,761 (53.8%)</td>
<td headers="stat_2" class="gt_row gt_center">1,649 (50.7%)</td>
<td headers="stat_1" class="gt_row gt_center">3,112 (55.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Occupational categories</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.071</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    White</td>
<td headers="stat_0" class="gt_row gt_center">2,762 (31.2%)</td>
<td headers="stat_2" class="gt_row gt_center">1,059 (32.5%)</td>
<td headers="stat_1" class="gt_row gt_center">1,703 (30.4%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Pink</td>
<td headers="stat_0" class="gt_row gt_center">1,658 (18.7%)</td>
<td headers="stat_2" class="gt_row gt_center">619 (19.0%)</td>
<td headers="stat_1" class="gt_row gt_center">1,039 (18.6%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Blue</td>
<td headers="stat_0" class="gt_row gt_center">3,047 (34.4%)</td>
<td headers="stat_2" class="gt_row gt_center">1,068 (32.8%)</td>
<td headers="stat_1" class="gt_row gt_center">1,979 (35.4%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Inoccupation</td>
<td headers="stat_0" class="gt_row gt_center">1,384 (15.6%)</td>
<td headers="stat_2" class="gt_row gt_center">508 (15.6%)</td>
<td headers="stat_1" class="gt_row gt_center">876 (15.7%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Education level</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Middle school or less</td>
<td headers="stat_0" class="gt_row gt_center">367 (4.1%)</td>
<td headers="stat_2" class="gt_row gt_center">155 (4.8%)</td>
<td headers="stat_1" class="gt_row gt_center">212 (3.8%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    High school</td>
<td headers="stat_0" class="gt_row gt_center">2,853 (32.2%)</td>
<td headers="stat_2" class="gt_row gt_center">952 (29.3%)</td>
<td headers="stat_1" class="gt_row gt_center">1,901 (34.0%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    College or over</td>
<td headers="stat_0" class="gt_row gt_center">5,631 (63.6%)</td>
<td headers="stat_2" class="gt_row gt_center">2,147 (66.0%)</td>
<td headers="stat_1" class="gt_row gt_center">3,484 (62.2%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Income quintiles</td>
<td headers="stat_0" class="gt_row gt_center"><br /></td>
<td headers="stat_2" class="gt_row gt_center"><br /></td>
<td headers="stat_1" class="gt_row gt_center"><br /></td>
<td headers="p.value" class="gt_row gt_center">0.042</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1</td>
<td headers="stat_0" class="gt_row gt_center">681 (7.7%)</td>
<td headers="stat_2" class="gt_row gt_center">271 (8.3%)</td>
<td headers="stat_1" class="gt_row gt_center">410 (7.3%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="stat_0" class="gt_row gt_center">1,308 (14.8%)</td>
<td headers="stat_2" class="gt_row gt_center">453 (13.9%)</td>
<td headers="stat_1" class="gt_row gt_center">855 (15.3%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="stat_0" class="gt_row gt_center">1,765 (19.9%)</td>
<td headers="stat_2" class="gt_row gt_center">619 (19.0%)</td>
<td headers="stat_1" class="gt_row gt_center">1,146 (20.5%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="stat_0" class="gt_row gt_center">2,472 (27.9%)</td>
<td headers="stat_2" class="gt_row gt_center">907 (27.9%)</td>
<td headers="stat_1" class="gt_row gt_center">1,565 (28.0%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5</td>
<td headers="stat_0" class="gt_row gt_center">2,625 (29.7%)</td>
<td headers="stat_2" class="gt_row gt_center">1,004 (30.9%)</td>
<td headers="stat_1" class="gt_row gt_center">1,621 (29.0%)</td>
<td headers="p.value" class="gt_row gt_center"><br /></td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_footnotes">
      <td class="gt_footnote" colspan="5"><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>1</sup></span> <span data-qmd-base64="biAoJSk="><span class='gt_from_md'>n (%)</span></span></td>
    </tr>
    <tr class="gt_footnotes">
      <td class="gt_footnote" colspan="5"><span class="gt_footnote_marks" style="white-space:nowrap;font-style:italic;font-weight:normal;line-height:0;"><sup>2</sup></span> <span data-qmd-base64="UGVhcnNvbidzIENoaS1zcXVhcmVkIHRlc3Q="><span class='gt_from_md'>Pearson’s Chi-squared test</span></span></td>
    </tr>
  </tfoot>
</table>
</div>
```

:::
:::


:::

::: {.callout-note title = "Interpretation"}

- Among the 33,961 cigarette smokers included in the study, 11,880 (34.98%) reported an intention to quit smoking.

- District-level deprivation: A total of 252 districts were included in the analysis. The proportion of smokers intending to quit was **higher** among those residing in districts with **lower deprivation levels (Q1–Q3)** than among those in districts with higher deprivation levels (Q4–Q5).

- Sex: Female smokers had a higher proportion reporting an intention to quit smoking than male smokers.

- Age group: Smokers aged 40–59 years had a higher proportion reporting an intention to quit smoking than younger smokers (10–39 years) and older smokers (≥60 years).

- Occupational status: The proportion of smokers intending to quit was higher among white-collar and pink-collar workers than among blue-collar workers and non-employed individuals.

- Educational level: Across all educational levels, the proportion of smokers intending to quit was lower than the proportion of those without an intention to quit.

- Income level: Smokers in the lower income quintiles (Q1–Q3) had a lower proportion reporting an intention to quit than those in the higher income quintiles (Q4–Q5).

:::


### Area Deprivation Index by district


::: {.cell}

```{.r .cell-code}
# cols <- as.character(paletteer::paletteer_c("ggthemes::Classic Red", 5))
# 
# adi_2025 <- cdi |>
#   select(1,cdi_q5) |>
#   right_join(kor_map, by = join_by("address" == "full_name")) |>
#   ggplot(aes(fill = cdi_q5, geometry = geometry)) +
#   geom_sf(color = "white") +
#   scale_fill_manual(
#     values   = cols,
#     name     = "Area Deprivation Index (ADI)"
#   ) +
#   theme_void()
# 
# ggsave(
#   filename = "./fig/adi_2025.svg",
#   plot = adi_2025,
#   width = 8,
#   height = 5,
#   dpi = 300
# )
```
:::


![](./fig/adi_2025.svg){#fig-label width="80%" fig-align="center"}

## Multilevel analysis

### Model 1: null model

$$
\begin{aligned}
log(\frac{\pi_{ij}}{1 - \pi_{ij}}) &= \beta_0 + u_{0j} \\
u_{0j} &\sim N(0, \sigma^2_{u})
\end{aligned}
$${#eq-model1}

The intercept $\beta_0$ is shared by all communities while the random effect $u_{0j}$ is specific to community j. The random effect is assumed to follow a normal distribution with variance $\sigma^2_{u0}$

Fitting null model


::: {.cell}

```{.r .cell-code}
# null_model <- glmer(plan_quit ~ 1 + (1 | signgu_code), family = binomial("logit"), data = cig_smk)
# summary(null_model)
# 
# saveRDS(null_model, paste0(model_dir,"null_model.rds"))

null_model <- readRDS(paste0(model_dir,"null_model.rds"))
```
:::


::: {.callout-note title = "Interpretation"}

We observed fixed intercept $\beta_0$ is -0.6293573. We can say that the log-odds of having intention to quit in an ‘average’ district (one with $u_{0j} = 0$) is estimated as $\widehat{\beta}_0 = exp(-0.62936)$ = 0.5329342

The intercept for district j is $-0.62936 + u_{0j}$, where the variance of $u_{0j}$ is estimated as $\sigma^2_{u0} = 0.0644$

:::

Next I will extract the community effects or residuals $u_{0j}$ obtained from the null model and produce caterpillar plot.


::: {.cell}

```{.r .cell-code}
re <- tidy(null_model, effects = "ran_vals", conf.int = TRUE) |>
  filter(group == "signgu_code") |>
  arrange(estimate) |>
  mutate(
    rank = row_number(),
    group_type = case_when(
      conf.low  > 0 ~ "Above average",
      conf.high < 0 ~ "Below average",
      .default      = "Not different from average"
    )
  ) |> 
  left_join(cdi[, c("code_5", "cdi_q5")], by = join_by(level == code_5))


fig_1 <- ggplot(re, aes(x = rank, y = estimate, ymin = conf.low, ymax = conf.high,
               color = group_type)) +
  geom_pointrange(size = 0.25, linewidth = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey30") +
  scale_color_manual(values = c("Below average" = "#0072B2",
                                "Not different from average" = "grey65",
                                "Above average" = "#D55E00")) +
  labs(x = "District rank", y = "District random intercept (log-odds)", color = NULL) +
  theme_bw() +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank())+
  facet_wrap(~cdi_q5)+
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank())

ggsave(
  filename = "./fig/fig_1.svg",
  plot = fig_1,
  width = 10,
  height = 7,
  dpi = 300
)
```
:::



![](./fig/fig_1.svg){#fig-label width="80%" fig-align="center"}

::: {.callout-note title = "Interpretation"}

The caterpillar plot includes a horizontal dashed line representing the reference value of the district-level random effect $u_{0j} = 0$. Each point represents the estimated district-level random effect $u_{0j}$ for district $j$, along with its 95% confidence interval (CI). Districts with $u_{0j} > 0$ and a 95% CI that does not include zero are classified as "above average", whereas those with $u_{0j} < 0$ and a 95% CI that does not include zero are classified as "below average".

I plotted the district-level effects by the Community Deprivation Index (CDI) quintiles to explore their relationship. The least deprived districts (Q1) appear to have more "above average" districts than the most deprived districts (Q5). This may suggest a potential trend between the intention to quit smoking and the CDI. However, the null model does not include any covariates, so these findings should be interpreted as exploratory.

Importantly, "above average" and "below average" refer to random intercepts that are higher or lower than the reference value on the log-odds scale. They do not necessarily indicate a higher or lower percentage of individuals intending to quit smoking.

:::

Likelihood ratio test to test the null hypothesis $H_0: u_{0j} = 0$.


::: {.cell}

```{.r .cell-code}
fita <- glm(plan_quit ~ 1, data = cig_smk, family = binomial("logit"))

lrt <- -2*(logLik(fita)-logLik(null_model)) |> as.numeric()

p_naive   <- pchisq(lrt, df = 1, lower.tail = FALSE)
p_correct <- 0.5 * p_naive

c(LRT = lrt, p_naive = p_naive, p_correct = p_correct)
```

::: {.cell-output .cell-output-stdout}

```
         LRT      p_naive    p_correct 
1.897930e+02 3.527848e-43 1.763924e-43 
```


:::
:::


so there is strong evidence that the between-district variance is non-zero

### Model 2: Included model 1 and the variables at the individual level

$$
\begin{aligned}
log(\frac{\pi_{ij}}{1 - \pi_{ij}}) ={}& \beta_0 + \beta_1\,\text{Age group}_{ij} + \beta_2\,\text{Sex}_{ij} + \beta_3\,\text{Marital status}_{ij} \\
& + \beta_4\,\text{Occupation}_{ij} + \beta_5\,\text{Education}_{ij} + \beta_6\,\text{Income quintile}_{ij} + u_{0j} \\
u_{0j} \sim{}& N(0, \sigma^2_{u})
\end{aligned}
$$ {#eq-model2}


::: {.cell}

```{.r .cell-code}
# m1 <- update(null_model, . ~ . + age_group + sex + marital_status + occupational_cat + edu_lvl + hh_income_q5)
# saveRDS(m1, paste0(model_dir,"m1.rds"))

m1 <- readRDS(paste0(model_dir,"m1.rds"))
```
:::


### Model 3: Included model 2 and variables at the community level

$$
\begin{aligned}
log(\frac{\pi_{ij}}{1 - \pi_{ij}}) ={}& \beta_0 + \beta_1\,\text{Age group}_{ij} + \beta_2\,\text{Sex}_{ij} + \beta_3\,\text{Marital status}_{ij} \\
& + \beta_4\,\text{Occupation}_{ij} + \beta_5\,\text{Education}_{ij} + \beta_6\,\text{Income quintile}_{ij} \\
& + \beta_7\,\text{CDI}_{j} + u_{0j} \\
u_{0j} \sim{}& N(0, \sigma^2_{u})
\end{aligned}
$$ {#eq-model3}


::: {.cell}

```{.r .cell-code}
# m2 <- update(m1, . ~ cdi_q5 + . )
# saveRDS(m2, paste0(model_dir,"m2.rds"))

m2 <- readRDS(paste0(model_dir,"m2.rds"))
```
:::


::: {.panel-tabset .nav-pills}

#### Cigarettes smokers


::: {.cell}

```{.r .cell-code}
tbl_4(null_model, m1, m2)
```

::: {.cell-output-display}

```{=html}
<div id="npdpulviim" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#npdpulviim table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}

#npdpulviim thead, #npdpulviim tbody, #npdpulviim tfoot, #npdpulviim tr, #npdpulviim td, #npdpulviim th {
  border-style: none;
}

#npdpulviim p {
  margin: 0;
  padding: 0;
}

#npdpulviim .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}

#npdpulviim .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}

#npdpulviim .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}

#npdpulviim .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}

#npdpulviim .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#npdpulviim .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#npdpulviim .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#npdpulviim .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}

#npdpulviim .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}

#npdpulviim .gt_column_spanner_outer:first-child {
  padding-left: 0;
}

#npdpulviim .gt_column_spanner_outer:last-child {
  padding-right: 0;
}

#npdpulviim .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}

#npdpulviim .gt_spanner_row {
  border-bottom-style: hidden;
}

#npdpulviim .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}

#npdpulviim .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}

#npdpulviim .gt_from_md > :first-child {
  margin-top: 0;
}

#npdpulviim .gt_from_md > :last-child {
  margin-bottom: 0;
}

#npdpulviim .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}

#npdpulviim .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}

#npdpulviim .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}

#npdpulviim .gt_row_group_first td {
  border-top-width: 2px;
}

#npdpulviim .gt_row_group_first th {
  border-top-width: 2px;
}

#npdpulviim .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#npdpulviim .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}

#npdpulviim .gt_first_summary_row.thick {
  border-top-width: 2px;
}

#npdpulviim .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#npdpulviim .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#npdpulviim .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}

#npdpulviim .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}

#npdpulviim .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}

#npdpulviim .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#npdpulviim .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#npdpulviim .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#npdpulviim .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#npdpulviim .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#npdpulviim .gt_left {
  text-align: left;
}

#npdpulviim .gt_center {
  text-align: center;
}

#npdpulviim .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}

#npdpulviim .gt_font_normal {
  font-weight: normal;
}

#npdpulviim .gt_font_bold {
  font-weight: bold;
}

#npdpulviim .gt_font_italic {
  font-style: italic;
}

#npdpulviim .gt_super {
  font-size: 65%;
}

#npdpulviim .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}

#npdpulviim .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}

#npdpulviim .gt_indent_1 {
  text-indent: 5px;
}

#npdpulviim .gt_indent_2 {
  text-indent: 10px;
}

#npdpulviim .gt_indent_3 {
  text-indent: 15px;
}

#npdpulviim .gt_indent_4 {
  text-indent: 20px;
}

#npdpulviim .gt_indent_5 {
  text-indent: 25px;
}

#npdpulviim .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}

#npdpulviim div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <caption><span data-qmd-base64="KipUYWJsZSA0OiBPUnMgZm9yIGNvbW11bml0eSBkZXByaXZhdGlvbiBhbmQgaW50ZW50aW9uIHRvIHF1aXQgc21va2luZyB1c2luZyBtdWx0aWxldmVsIG1vZGVscyoq"><span class='gt_from_md'><strong>Table 4: ORs for community deprivation and intention to quit smoking using multilevel models</strong></span></span></caption>
  <thead>
    <tr class="gt_col_headings gt_spanner_row">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="2" colspan="1" scope="col" id="label"><span data-qmd-base64="KipDaGFyYWN0ZXJpc3RpYyoq"><span class='gt_from_md'><strong>Characteristic</strong></span></span></th>
      <th class="gt_center gt_columns_top_border gt_column_spanner_outer" rowspan="1" colspan="3" scope="colgroup" id="level-1;-estimate_1">
        <div class="gt_column_spanner"><span data-qmd-base64="KipNb2RlbCAxIChOdWxsKSoq"><span class='gt_from_md'><strong>Model 1 (Null)</strong></span></span></div>
      </th>
      <th class="gt_center gt_columns_top_border gt_column_spanner_outer" rowspan="1" colspan="3" scope="colgroup" id="level-1;-estimate_2">
        <div class="gt_column_spanner"><span data-qmd-base64="KipNb2RlbCAyIChJbmRpdmlkdWFsKSoq"><span class='gt_from_md'><strong>Model 2 (Individual)</strong></span></span></div>
      </th>
      <th class="gt_center gt_columns_top_border gt_column_spanner_outer" rowspan="1" colspan="3" scope="colgroup" id="level-1;-estimate_3">
        <div class="gt_column_spanner"><span data-qmd-base64="KipNb2RlbCAzIChDb21tdW5pdHkpKio="><span class='gt_from_md'><strong>Model 3 (Community)</strong></span></span></div>
      </th>
    </tr>
    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="estimate_1"><span data-qmd-base64="KipPUioq"><span class='gt_from_md'><strong>OR</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="conf.low_1"><span data-qmd-base64="Kio5NSUgQ0kqKg=="><span class='gt_from_md'><strong>95% CI</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value_1"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="estimate_2"><span data-qmd-base64="KipPUioq"><span class='gt_from_md'><strong>OR</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="conf.low_2"><span data-qmd-base64="Kio5NSUgQ0kqKg=="><span class='gt_from_md'><strong>95% CI</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value_2"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="estimate_3"><span data-qmd-base64="KipPUioq"><span class='gt_from_md'><strong>OR</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="conf.low_3"><span data-qmd-base64="Kio5NSUgQ0kqKg=="><span class='gt_from_md'><strong>95% CI</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value_3"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span></th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="label" class="gt_row gt_left">Fixed effects</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    (Intercept)</td>
<td headers="estimate_1" class="gt_row gt_center">0.53</td>
<td headers="conf.low_1" class="gt_row gt_center">0.51, 0.55</td>
<td headers="p.value_1" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_2" class="gt_row gt_center">0.39</td>
<td headers="conf.low_2" class="gt_row gt_center">0.33, 0.44</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">0.44</td>
<td headers="conf.low_3" class="gt_row gt_center">0.37, 0.51</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">Community-level</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Community deprivation index</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1 (Least deprived)</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">0.90</td>
<td headers="conf.low_3" class="gt_row gt_center">0.80, 1.01</td>
<td headers="p.value_3" class="gt_row gt_center">0.063</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">0.90</td>
<td headers="conf.low_3" class="gt_row gt_center">0.80, 1.01</td>
<td headers="p.value_3" class="gt_row gt_center">0.073</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">0.85</td>
<td headers="conf.low_3" class="gt_row gt_center">0.75, 0.95</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;">0.005</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5 (Most deprived)</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">0.80</td>
<td headers="conf.low_3" class="gt_row gt_center">0.71, 0.90</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">Individual-level</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Age group (years)</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    19-29</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    30-39</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.96</td>
<td headers="conf.low_2" class="gt_row gt_center">0.86, 1.06</td>
<td headers="p.value_2" class="gt_row gt_center">0.4</td>
<td headers="estimate_3" class="gt_row gt_center">0.95</td>
<td headers="conf.low_3" class="gt_row gt_center">0.86, 1.06</td>
<td headers="p.value_3" class="gt_row gt_center">0.4</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    40-49</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.99</td>
<td headers="conf.low_2" class="gt_row gt_center">0.90, 1.09</td>
<td headers="p.value_2" class="gt_row gt_center">0.9</td>
<td headers="estimate_3" class="gt_row gt_center">1.0</td>
<td headers="conf.low_3" class="gt_row gt_center">0.90, 1.10</td>
<td headers="p.value_3" class="gt_row gt_center">>0.9</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    50-59</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.15</td>
<td headers="conf.low_2" class="gt_row gt_center">1.05, 1.27</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;">0.003</td>
<td headers="estimate_3" class="gt_row gt_center">1.16</td>
<td headers="conf.low_3" class="gt_row gt_center">1.06, 1.27</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;">0.002</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    >=60</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.19</td>
<td headers="conf.low_2" class="gt_row gt_center">1.08, 1.32</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">1.20</td>
<td headers="conf.low_3" class="gt_row gt_center">1.09, 1.33</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Sex</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Male</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Female</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.23</td>
<td headers="conf.low_2" class="gt_row gt_center">1.14, 1.33</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">1.23</td>
<td headers="conf.low_3" class="gt_row gt_center">1.14, 1.32</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Marital status</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living with spouse</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living without spouse</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.83</td>
<td headers="conf.low_2" class="gt_row gt_center">0.79, 0.87</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">0.83</td>
<td headers="conf.low_3" class="gt_row gt_center">0.79, 0.87</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Occupation</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    White</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Pink</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.97</td>
<td headers="conf.low_2" class="gt_row gt_center">0.89, 1.05</td>
<td headers="p.value_2" class="gt_row gt_center">0.4</td>
<td headers="estimate_3" class="gt_row gt_center">0.97</td>
<td headers="conf.low_3" class="gt_row gt_center">0.89, 1.05</td>
<td headers="p.value_3" class="gt_row gt_center">0.4</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Blue</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.90</td>
<td headers="conf.low_2" class="gt_row gt_center">0.84, 0.96</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;">0.002</td>
<td headers="estimate_3" class="gt_row gt_center">0.90</td>
<td headers="conf.low_3" class="gt_row gt_center">0.84, 0.97</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;">0.003</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Inoccupation</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.97</td>
<td headers="conf.low_2" class="gt_row gt_center">0.89, 1.05</td>
<td headers="p.value_2" class="gt_row gt_center">0.5</td>
<td headers="estimate_3" class="gt_row gt_center">0.97</td>
<td headers="conf.low_3" class="gt_row gt_center">0.89, 1.05</td>
<td headers="p.value_3" class="gt_row gt_center">0.4</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Education level</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Middle school or less</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    High school</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.28</td>
<td headers="conf.low_2" class="gt_row gt_center">1.19, 1.38</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">1.28</td>
<td headers="conf.low_3" class="gt_row gt_center">1.19, 1.37</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    College or over</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.70</td>
<td headers="conf.low_2" class="gt_row gt_center">1.57, 1.85</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">1.69</td>
<td headers="conf.low_3" class="gt_row gt_center">1.56, 1.84</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Household income quintile</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.00</td>
<td headers="conf.low_2" class="gt_row gt_center">0.92, 1.08</td>
<td headers="p.value_2" class="gt_row gt_center">>0.9</td>
<td headers="estimate_3" class="gt_row gt_center">0.99</td>
<td headers="conf.low_3" class="gt_row gt_center">0.92, 1.07</td>
<td headers="p.value_3" class="gt_row gt_center">0.8</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.01</td>
<td headers="conf.low_2" class="gt_row gt_center">0.93, 1.10</td>
<td headers="p.value_2" class="gt_row gt_center">0.8</td>
<td headers="estimate_3" class="gt_row gt_center">1.00</td>
<td headers="conf.low_3" class="gt_row gt_center">0.93, 1.09</td>
<td headers="p.value_3" class="gt_row gt_center">>0.9</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.02</td>
<td headers="conf.low_2" class="gt_row gt_center">0.94, 1.11</td>
<td headers="p.value_2" class="gt_row gt_center">0.6</td>
<td headers="estimate_3" class="gt_row gt_center">1.01</td>
<td headers="conf.low_3" class="gt_row gt_center">0.93, 1.10</td>
<td headers="p.value_3" class="gt_row gt_center">0.8</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.11</td>
<td headers="conf.low_2" class="gt_row gt_center">1.02, 1.21</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;">0.019</td>
<td headers="estimate_3" class="gt_row gt_center">1.09</td>
<td headers="conf.low_3" class="gt_row gt_center">1.00, 1.19</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;">0.040</td></tr>
    <tr><td headers="label" class="gt_row gt_left">Error variance</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">    District variance</td>
<td headers="estimate_1" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">0.064</td>
<td headers="conf.low_1" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="p.value_1" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="estimate_2" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">0.058</td>
<td headers="conf.low_2" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="p.value_2" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="estimate_3" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">0.052</td>
<td headers="conf.low_3" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="p.value_3" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="10"><span data-qmd-base64="QWJicmV2aWF0aW9uczogQ0kgPSBDb25maWRlbmNlIEludGVydmFsLCBPUiA9IE9kZHMgUmF0aW8="><span class='gt_from_md'>Abbreviations: CI = Confidence Interval, OR = Odds Ratio</span></span></td>
    </tr>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="10">Intraclass correlation coefficient (ICC): null model: 1.9%; Model 1: 1.7%; Model: 2 1.6%.</td>
    </tr>
  </tfoot>
</table>
</div>
```

:::
:::



#### Heated tobacco products smokers


::: {.cell}

```{.r .cell-code}
# htp_null_model <- glmer(plan_quit ~ 1 + (1 | signgu_code), family = binomial("logit"), data = htp_smk)
# htp_m1 <- update(htp_null_model, . ~ . + age_group + sex + marital_status + occupational_cat + edu_lvl + hh_income_q5)
# htp_m2 <- update(htp_m1, . ~ cdi_q5 + . )
#
# saveRDS(htp_null_model, paste0(model_dir,"htp_null_model.rds"))
# saveRDS(htp_m1, paste0(model_dir,"htp_m1.rds"))
# saveRDS(htp_m2, paste0(model_dir,"htp_m2.rds"))

htp_null_model <- readRDS(paste0(model_dir,"htp_null_model.rds"))
htp_m1 <- readRDS(paste0(model_dir,"htp_m1.rds"))
htp_m2 <- readRDS(paste0(model_dir,"htp_m2.rds"))

tbl_4(htp_null_model,htp_m1, htp_m2)
```

::: {.cell-output-display}

```{=html}
<div id="tdrrtcyotp" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#tdrrtcyotp table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}

#tdrrtcyotp thead, #tdrrtcyotp tbody, #tdrrtcyotp tfoot, #tdrrtcyotp tr, #tdrrtcyotp td, #tdrrtcyotp th {
  border-style: none;
}

#tdrrtcyotp p {
  margin: 0;
  padding: 0;
}

#tdrrtcyotp .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}

#tdrrtcyotp .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}

#tdrrtcyotp .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}

#tdrrtcyotp .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}

#tdrrtcyotp .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#tdrrtcyotp .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#tdrrtcyotp .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#tdrrtcyotp .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}

#tdrrtcyotp .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}

#tdrrtcyotp .gt_column_spanner_outer:first-child {
  padding-left: 0;
}

#tdrrtcyotp .gt_column_spanner_outer:last-child {
  padding-right: 0;
}

#tdrrtcyotp .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}

#tdrrtcyotp .gt_spanner_row {
  border-bottom-style: hidden;
}

#tdrrtcyotp .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}

#tdrrtcyotp .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}

#tdrrtcyotp .gt_from_md > :first-child {
  margin-top: 0;
}

#tdrrtcyotp .gt_from_md > :last-child {
  margin-bottom: 0;
}

#tdrrtcyotp .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}

#tdrrtcyotp .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}

#tdrrtcyotp .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}

#tdrrtcyotp .gt_row_group_first td {
  border-top-width: 2px;
}

#tdrrtcyotp .gt_row_group_first th {
  border-top-width: 2px;
}

#tdrrtcyotp .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#tdrrtcyotp .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}

#tdrrtcyotp .gt_first_summary_row.thick {
  border-top-width: 2px;
}

#tdrrtcyotp .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#tdrrtcyotp .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#tdrrtcyotp .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}

#tdrrtcyotp .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}

#tdrrtcyotp .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}

#tdrrtcyotp .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#tdrrtcyotp .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#tdrrtcyotp .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#tdrrtcyotp .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#tdrrtcyotp .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#tdrrtcyotp .gt_left {
  text-align: left;
}

#tdrrtcyotp .gt_center {
  text-align: center;
}

#tdrrtcyotp .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}

#tdrrtcyotp .gt_font_normal {
  font-weight: normal;
}

#tdrrtcyotp .gt_font_bold {
  font-weight: bold;
}

#tdrrtcyotp .gt_font_italic {
  font-style: italic;
}

#tdrrtcyotp .gt_super {
  font-size: 65%;
}

#tdrrtcyotp .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}

#tdrrtcyotp .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}

#tdrrtcyotp .gt_indent_1 {
  text-indent: 5px;
}

#tdrrtcyotp .gt_indent_2 {
  text-indent: 10px;
}

#tdrrtcyotp .gt_indent_3 {
  text-indent: 15px;
}

#tdrrtcyotp .gt_indent_4 {
  text-indent: 20px;
}

#tdrrtcyotp .gt_indent_5 {
  text-indent: 25px;
}

#tdrrtcyotp .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}

#tdrrtcyotp div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <caption><span data-qmd-base64="KipUYWJsZSA0OiBPUnMgZm9yIGNvbW11bml0eSBkZXByaXZhdGlvbiBhbmQgaW50ZW50aW9uIHRvIHF1aXQgc21va2luZyB1c2luZyBtdWx0aWxldmVsIG1vZGVscyoq"><span class='gt_from_md'><strong>Table 4: ORs for community deprivation and intention to quit smoking using multilevel models</strong></span></span></caption>
  <thead>
    <tr class="gt_col_headings gt_spanner_row">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="2" colspan="1" scope="col" id="label"><span data-qmd-base64="KipDaGFyYWN0ZXJpc3RpYyoq"><span class='gt_from_md'><strong>Characteristic</strong></span></span></th>
      <th class="gt_center gt_columns_top_border gt_column_spanner_outer" rowspan="1" colspan="3" scope="colgroup" id="level-1;-estimate_1">
        <div class="gt_column_spanner"><span data-qmd-base64="KipNb2RlbCAxIChOdWxsKSoq"><span class='gt_from_md'><strong>Model 1 (Null)</strong></span></span></div>
      </th>
      <th class="gt_center gt_columns_top_border gt_column_spanner_outer" rowspan="1" colspan="3" scope="colgroup" id="level-1;-estimate_2">
        <div class="gt_column_spanner"><span data-qmd-base64="KipNb2RlbCAyIChJbmRpdmlkdWFsKSoq"><span class='gt_from_md'><strong>Model 2 (Individual)</strong></span></span></div>
      </th>
      <th class="gt_center gt_columns_top_border gt_column_spanner_outer" rowspan="1" colspan="3" scope="colgroup" id="level-1;-estimate_3">
        <div class="gt_column_spanner"><span data-qmd-base64="KipNb2RlbCAzIChDb21tdW5pdHkpKio="><span class='gt_from_md'><strong>Model 3 (Community)</strong></span></span></div>
      </th>
    </tr>
    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="estimate_1"><span data-qmd-base64="KipPUioq"><span class='gt_from_md'><strong>OR</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="conf.low_1"><span data-qmd-base64="Kio5NSUgQ0kqKg=="><span class='gt_from_md'><strong>95% CI</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value_1"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="estimate_2"><span data-qmd-base64="KipPUioq"><span class='gt_from_md'><strong>OR</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="conf.low_2"><span data-qmd-base64="Kio5NSUgQ0kqKg=="><span class='gt_from_md'><strong>95% CI</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value_2"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="estimate_3"><span data-qmd-base64="KipPUioq"><span class='gt_from_md'><strong>OR</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="conf.low_3"><span data-qmd-base64="Kio5NSUgQ0kqKg=="><span class='gt_from_md'><strong>95% CI</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value_3"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span></th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="label" class="gt_row gt_left">Fixed effects</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    (Intercept)</td>
<td headers="estimate_1" class="gt_row gt_center">0.57</td>
<td headers="conf.low_1" class="gt_row gt_center">0.54, 0.60</td>
<td headers="p.value_1" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_2" class="gt_row gt_center">0.47</td>
<td headers="conf.low_2" class="gt_row gt_center">0.32, 0.69</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">0.47</td>
<td headers="conf.low_3" class="gt_row gt_center">0.32, 0.70</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left">Community-level</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Community deprivation index</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1 (Least deprived)</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">0.98</td>
<td headers="conf.low_3" class="gt_row gt_center">0.84, 1.14</td>
<td headers="p.value_3" class="gt_row gt_center">0.8</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">1.03</td>
<td headers="conf.low_3" class="gt_row gt_center">0.88, 1.20</td>
<td headers="p.value_3" class="gt_row gt_center">0.7</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">0.94</td>
<td headers="conf.low_3" class="gt_row gt_center">0.79, 1.12</td>
<td headers="p.value_3" class="gt_row gt_center">0.5</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5 (Most deprived)</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">0.98</td>
<td headers="conf.low_3" class="gt_row gt_center">0.81, 1.19</td>
<td headers="p.value_3" class="gt_row gt_center">0.8</td></tr>
    <tr><td headers="label" class="gt_row gt_left">Individual-level</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Age group (years)</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    19-29</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    30-39</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.06</td>
<td headers="conf.low_2" class="gt_row gt_center">0.91, 1.23</td>
<td headers="p.value_2" class="gt_row gt_center">0.4</td>
<td headers="estimate_3" class="gt_row gt_center">1.06</td>
<td headers="conf.low_3" class="gt_row gt_center">0.91, 1.23</td>
<td headers="p.value_3" class="gt_row gt_center">0.4</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    40-49</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.04</td>
<td headers="conf.low_2" class="gt_row gt_center">0.89, 1.22</td>
<td headers="p.value_2" class="gt_row gt_center">0.6</td>
<td headers="estimate_3" class="gt_row gt_center">1.05</td>
<td headers="conf.low_3" class="gt_row gt_center">0.90, 1.22</td>
<td headers="p.value_3" class="gt_row gt_center">0.6</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    50-59</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.24</td>
<td headers="conf.low_2" class="gt_row gt_center">1.05, 1.47</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;">0.011</td>
<td headers="estimate_3" class="gt_row gt_center">1.25</td>
<td headers="conf.low_3" class="gt_row gt_center">1.06, 1.47</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;">0.009</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    >=60</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.22</td>
<td headers="conf.low_2" class="gt_row gt_center">0.97, 1.53</td>
<td headers="p.value_2" class="gt_row gt_center">0.082</td>
<td headers="estimate_3" class="gt_row gt_center">1.23</td>
<td headers="conf.low_3" class="gt_row gt_center">0.98, 1.54</td>
<td headers="p.value_3" class="gt_row gt_center">0.074</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Sex</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Male</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Female</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.30</td>
<td headers="conf.low_2" class="gt_row gt_center">1.13, 1.49</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">1.30</td>
<td headers="conf.low_3" class="gt_row gt_center">1.13, 1.49</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Marital status</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living with spouse</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living without spouse</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.78</td>
<td headers="conf.low_2" class="gt_row gt_center">0.70, 0.87</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">0.78</td>
<td headers="conf.low_3" class="gt_row gt_center">0.70, 0.87</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Occupation</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    White</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Pink</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.04</td>
<td headers="conf.low_2" class="gt_row gt_center">0.90, 1.19</td>
<td headers="p.value_2" class="gt_row gt_center">0.6</td>
<td headers="estimate_3" class="gt_row gt_center">1.04</td>
<td headers="conf.low_3" class="gt_row gt_center">0.91, 1.19</td>
<td headers="p.value_3" class="gt_row gt_center">0.6</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Blue</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.01</td>
<td headers="conf.low_2" class="gt_row gt_center">0.89, 1.15</td>
<td headers="p.value_2" class="gt_row gt_center">0.9</td>
<td headers="estimate_3" class="gt_row gt_center">1.01</td>
<td headers="conf.low_3" class="gt_row gt_center">0.90, 1.15</td>
<td headers="p.value_3" class="gt_row gt_center">0.8</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Inoccupation</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.18</td>
<td headers="conf.low_2" class="gt_row gt_center">1.00, 1.39</td>
<td headers="p.value_2" class="gt_row gt_center">0.056</td>
<td headers="estimate_3" class="gt_row gt_center">1.18</td>
<td headers="conf.low_3" class="gt_row gt_center">1.00, 1.39</td>
<td headers="p.value_3" class="gt_row gt_center">0.056</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Education level</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Middle school or less</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    High school</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.10</td>
<td headers="conf.low_2" class="gt_row gt_center">0.81, 1.50</td>
<td headers="p.value_2" class="gt_row gt_center">0.5</td>
<td headers="estimate_3" class="gt_row gt_center">1.10</td>
<td headers="conf.low_3" class="gt_row gt_center">0.81, 1.49</td>
<td headers="p.value_3" class="gt_row gt_center">0.6</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    College or over</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.37</td>
<td headers="conf.low_2" class="gt_row gt_center">1.01, 1.86</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;">0.046</td>
<td headers="estimate_3" class="gt_row gt_center">1.36</td>
<td headers="conf.low_3" class="gt_row gt_center">1.00, 1.85</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;">0.049</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Household income quintile</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.79</td>
<td headers="conf.low_2" class="gt_row gt_center">0.63, 0.99</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;">0.044</td>
<td headers="estimate_3" class="gt_row gt_center">0.79</td>
<td headers="conf.low_3" class="gt_row gt_center">0.62, 0.99</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;">0.042</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.99</td>
<td headers="conf.low_2" class="gt_row gt_center">0.79, 1.23</td>
<td headers="p.value_2" class="gt_row gt_center">>0.9</td>
<td headers="estimate_3" class="gt_row gt_center">0.99</td>
<td headers="conf.low_3" class="gt_row gt_center">0.79, 1.23</td>
<td headers="p.value_3" class="gt_row gt_center">>0.9</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.96</td>
<td headers="conf.low_2" class="gt_row gt_center">0.77, 1.19</td>
<td headers="p.value_2" class="gt_row gt_center">0.7</td>
<td headers="estimate_3" class="gt_row gt_center">0.96</td>
<td headers="conf.low_3" class="gt_row gt_center">0.77, 1.19</td>
<td headers="p.value_3" class="gt_row gt_center">0.7</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.90</td>
<td headers="conf.low_2" class="gt_row gt_center">0.72, 1.12</td>
<td headers="p.value_2" class="gt_row gt_center">0.3</td>
<td headers="estimate_3" class="gt_row gt_center">0.90</td>
<td headers="conf.low_3" class="gt_row gt_center">0.72, 1.11</td>
<td headers="p.value_3" class="gt_row gt_center">0.3</td></tr>
    <tr><td headers="label" class="gt_row gt_left">Error variance</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">    District variance</td>
<td headers="estimate_1" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">0.047</td>
<td headers="conf.low_1" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="p.value_1" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="estimate_2" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">0.043</td>
<td headers="conf.low_2" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="p.value_2" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="estimate_3" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">0.042</td>
<td headers="conf.low_3" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="p.value_3" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="10"><span data-qmd-base64="QWJicmV2aWF0aW9uczogQ0kgPSBDb25maWRlbmNlIEludGVydmFsLCBPUiA9IE9kZHMgUmF0aW8="><span class='gt_from_md'>Abbreviations: CI = Confidence Interval, OR = Odds Ratio</span></span></td>
    </tr>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="10">Intraclass correlation coefficient (ICC): null model: 1.4%; Model 1: 1.3%; Model: 2 1.3%.</td>
    </tr>
  </tfoot>
</table>
</div>
```

:::
:::


#### E-cigarretes smokers


::: {.cell}

```{.r .cell-code}
# ec_null_model <- glmer(plan_quit ~ 1 + (1 | signgu_code), family = binomial("logit"), data = e_cig_smk)
# ec_m1 <- update(ec_null_model, . ~ . + age_group + sex + marital_status + occupational_cat + edu_lvl + hh_income_q5)
# ec_m2 <- update(ec_m1, . ~ cdi_q5 + . )
# 
# saveRDS(ec_null_model, paste0(model_dir,"ec_null_model.rds"))
# saveRDS(ec_m1, paste0(model_dir,"ec_m1.rds"))
# saveRDS(ec_m2, paste0(model_dir,"ec_m2.rds"))

ec_null_model <- readRDS(paste0(model_dir,"ec_null_model.rds"))
ec_m1 <- readRDS(paste0(model_dir,"ec_m1.rds"))
ec_m2 <- readRDS(paste0(model_dir,"ec_m2.rds"))

tbl_4(ec_null_model,ec_m1, ec_m2)
```

::: {.cell-output-display}

```{=html}
<div id="evndxpyuya" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#evndxpyuya table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}

#evndxpyuya thead, #evndxpyuya tbody, #evndxpyuya tfoot, #evndxpyuya tr, #evndxpyuya td, #evndxpyuya th {
  border-style: none;
}

#evndxpyuya p {
  margin: 0;
  padding: 0;
}

#evndxpyuya .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}

#evndxpyuya .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}

#evndxpyuya .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}

#evndxpyuya .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}

#evndxpyuya .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#evndxpyuya .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#evndxpyuya .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#evndxpyuya .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}

#evndxpyuya .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}

#evndxpyuya .gt_column_spanner_outer:first-child {
  padding-left: 0;
}

#evndxpyuya .gt_column_spanner_outer:last-child {
  padding-right: 0;
}

#evndxpyuya .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}

#evndxpyuya .gt_spanner_row {
  border-bottom-style: hidden;
}

#evndxpyuya .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}

#evndxpyuya .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}

#evndxpyuya .gt_from_md > :first-child {
  margin-top: 0;
}

#evndxpyuya .gt_from_md > :last-child {
  margin-bottom: 0;
}

#evndxpyuya .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}

#evndxpyuya .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}

#evndxpyuya .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}

#evndxpyuya .gt_row_group_first td {
  border-top-width: 2px;
}

#evndxpyuya .gt_row_group_first th {
  border-top-width: 2px;
}

#evndxpyuya .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#evndxpyuya .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}

#evndxpyuya .gt_first_summary_row.thick {
  border-top-width: 2px;
}

#evndxpyuya .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#evndxpyuya .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#evndxpyuya .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}

#evndxpyuya .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}

#evndxpyuya .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}

#evndxpyuya .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#evndxpyuya .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#evndxpyuya .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#evndxpyuya .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#evndxpyuya .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#evndxpyuya .gt_left {
  text-align: left;
}

#evndxpyuya .gt_center {
  text-align: center;
}

#evndxpyuya .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}

#evndxpyuya .gt_font_normal {
  font-weight: normal;
}

#evndxpyuya .gt_font_bold {
  font-weight: bold;
}

#evndxpyuya .gt_font_italic {
  font-style: italic;
}

#evndxpyuya .gt_super {
  font-size: 65%;
}

#evndxpyuya .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}

#evndxpyuya .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}

#evndxpyuya .gt_indent_1 {
  text-indent: 5px;
}

#evndxpyuya .gt_indent_2 {
  text-indent: 10px;
}

#evndxpyuya .gt_indent_3 {
  text-indent: 15px;
}

#evndxpyuya .gt_indent_4 {
  text-indent: 20px;
}

#evndxpyuya .gt_indent_5 {
  text-indent: 25px;
}

#evndxpyuya .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}

#evndxpyuya div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <caption><span data-qmd-base64="KipUYWJsZSA0OiBPUnMgZm9yIGNvbW11bml0eSBkZXByaXZhdGlvbiBhbmQgaW50ZW50aW9uIHRvIHF1aXQgc21va2luZyB1c2luZyBtdWx0aWxldmVsIG1vZGVscyoq"><span class='gt_from_md'><strong>Table 4: ORs for community deprivation and intention to quit smoking using multilevel models</strong></span></span></caption>
  <thead>
    <tr class="gt_col_headings gt_spanner_row">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="2" colspan="1" scope="col" id="label"><span data-qmd-base64="KipDaGFyYWN0ZXJpc3RpYyoq"><span class='gt_from_md'><strong>Characteristic</strong></span></span></th>
      <th class="gt_center gt_columns_top_border gt_column_spanner_outer" rowspan="1" colspan="3" scope="colgroup" id="level-1;-estimate_1">
        <div class="gt_column_spanner"><span data-qmd-base64="KipNb2RlbCAxIChOdWxsKSoq"><span class='gt_from_md'><strong>Model 1 (Null)</strong></span></span></div>
      </th>
      <th class="gt_center gt_columns_top_border gt_column_spanner_outer" rowspan="1" colspan="3" scope="colgroup" id="level-1;-estimate_2">
        <div class="gt_column_spanner"><span data-qmd-base64="KipNb2RlbCAyIChJbmRpdmlkdWFsKSoq"><span class='gt_from_md'><strong>Model 2 (Individual)</strong></span></span></div>
      </th>
      <th class="gt_center gt_columns_top_border gt_column_spanner_outer" rowspan="1" colspan="3" scope="colgroup" id="level-1;-estimate_3">
        <div class="gt_column_spanner"><span data-qmd-base64="KipNb2RlbCAzIChDb21tdW5pdHkpKio="><span class='gt_from_md'><strong>Model 3 (Community)</strong></span></span></div>
      </th>
    </tr>
    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="estimate_1"><span data-qmd-base64="KipPUioq"><span class='gt_from_md'><strong>OR</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="conf.low_1"><span data-qmd-base64="Kio5NSUgQ0kqKg=="><span class='gt_from_md'><strong>95% CI</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value_1"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="estimate_2"><span data-qmd-base64="KipPUioq"><span class='gt_from_md'><strong>OR</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="conf.low_2"><span data-qmd-base64="Kio5NSUgQ0kqKg=="><span class='gt_from_md'><strong>95% CI</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value_2"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="estimate_3"><span data-qmd-base64="KipPUioq"><span class='gt_from_md'><strong>OR</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="conf.low_3"><span data-qmd-base64="Kio5NSUgQ0kqKg=="><span class='gt_from_md'><strong>95% CI</strong></span></span></th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="p.value_3"><span data-qmd-base64="KipwLXZhbHVlKio="><span class='gt_from_md'><strong>p-value</strong></span></span></th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr><td headers="label" class="gt_row gt_left">Fixed effects</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    (Intercept)</td>
<td headers="estimate_1" class="gt_row gt_center">0.58</td>
<td headers="conf.low_1" class="gt_row gt_center">0.55, 0.61</td>
<td headers="p.value_1" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_2" class="gt_row gt_center">0.71</td>
<td headers="conf.low_2" class="gt_row gt_center">0.52, 0.98</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;">0.037</td>
<td headers="estimate_3" class="gt_row gt_center">0.73</td>
<td headers="conf.low_3" class="gt_row gt_center">0.53, 1.01</td>
<td headers="p.value_3" class="gt_row gt_center">0.056</td></tr>
    <tr><td headers="label" class="gt_row gt_left">Community-level</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Community deprivation index</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1 (Least deprived)</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">1.10</td>
<td headers="conf.low_3" class="gt_row gt_center">0.97, 1.24</td>
<td headers="p.value_3" class="gt_row gt_center">0.15</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">0.98</td>
<td headers="conf.low_3" class="gt_row gt_center">0.86, 1.12</td>
<td headers="p.value_3" class="gt_row gt_center">0.8</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">0.92</td>
<td headers="conf.low_3" class="gt_row gt_center">0.79, 1.07</td>
<td headers="p.value_3" class="gt_row gt_center">0.3</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5 (Most deprived)</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">0.90</td>
<td headers="conf.low_3" class="gt_row gt_center">0.76, 1.06</td>
<td headers="p.value_3" class="gt_row gt_center">0.2</td></tr>
    <tr><td headers="label" class="gt_row gt_left">Individual-level</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Age group (years)</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    19-29</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    30-39</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.90</td>
<td headers="conf.low_2" class="gt_row gt_center">0.79, 1.03</td>
<td headers="p.value_2" class="gt_row gt_center">0.13</td>
<td headers="estimate_3" class="gt_row gt_center">0.90</td>
<td headers="conf.low_3" class="gt_row gt_center">0.79, 1.03</td>
<td headers="p.value_3" class="gt_row gt_center">0.13</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    40-49</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.04</td>
<td headers="conf.low_2" class="gt_row gt_center">0.90, 1.19</td>
<td headers="p.value_2" class="gt_row gt_center">0.6</td>
<td headers="estimate_3" class="gt_row gt_center">1.04</td>
<td headers="conf.low_3" class="gt_row gt_center">0.91, 1.19</td>
<td headers="p.value_3" class="gt_row gt_center">0.6</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    50-59</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.15</td>
<td headers="conf.low_2" class="gt_row gt_center">0.98, 1.35</td>
<td headers="p.value_2" class="gt_row gt_center">0.079</td>
<td headers="estimate_3" class="gt_row gt_center">1.16</td>
<td headers="conf.low_3" class="gt_row gt_center">0.99, 1.36</td>
<td headers="p.value_3" class="gt_row gt_center">0.065</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    >=60</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.51</td>
<td headers="conf.low_2" class="gt_row gt_center">1.24, 1.84</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">1.53</td>
<td headers="conf.low_3" class="gt_row gt_center">1.26, 1.87</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Sex</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Male</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Female</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.30</td>
<td headers="conf.low_2" class="gt_row gt_center">1.14, 1.48</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">1.30</td>
<td headers="conf.low_3" class="gt_row gt_center">1.14, 1.47</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;"><0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Marital status</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living with spouse</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Living without spouse</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.84</td>
<td headers="conf.low_2" class="gt_row gt_center">0.76, 0.93</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;"><0.001</td>
<td headers="estimate_3" class="gt_row gt_center">0.85</td>
<td headers="conf.low_3" class="gt_row gt_center">0.77, 0.93</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;">0.001</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Occupation</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    White</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Pink</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.00</td>
<td headers="conf.low_2" class="gt_row gt_center">0.88, 1.14</td>
<td headers="p.value_2" class="gt_row gt_center">>0.9</td>
<td headers="estimate_3" class="gt_row gt_center">1.00</td>
<td headers="conf.low_3" class="gt_row gt_center">0.88, 1.14</td>
<td headers="p.value_3" class="gt_row gt_center">>0.9</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Blue</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.93</td>
<td headers="conf.low_2" class="gt_row gt_center">0.82, 1.04</td>
<td headers="p.value_2" class="gt_row gt_center">0.2</td>
<td headers="estimate_3" class="gt_row gt_center">0.93</td>
<td headers="conf.low_3" class="gt_row gt_center">0.83, 1.04</td>
<td headers="p.value_3" class="gt_row gt_center">0.2</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Inoccupation</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.94</td>
<td headers="conf.low_2" class="gt_row gt_center">0.81, 1.09</td>
<td headers="p.value_2" class="gt_row gt_center">0.4</td>
<td headers="estimate_3" class="gt_row gt_center">0.94</td>
<td headers="conf.low_3" class="gt_row gt_center">0.80, 1.09</td>
<td headers="p.value_3" class="gt_row gt_center">0.4</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Education level</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Middle school or less</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    High school</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.83</td>
<td headers="conf.low_2" class="gt_row gt_center">0.66, 1.05</td>
<td headers="p.value_2" class="gt_row gt_center">0.12</td>
<td headers="estimate_3" class="gt_row gt_center">0.83</td>
<td headers="conf.low_3" class="gt_row gt_center">0.65, 1.04</td>
<td headers="p.value_3" class="gt_row gt_center">0.11</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    College or over</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">1.06</td>
<td headers="conf.low_2" class="gt_row gt_center">0.83, 1.34</td>
<td headers="p.value_2" class="gt_row gt_center">0.7</td>
<td headers="estimate_3" class="gt_row gt_center">1.05</td>
<td headers="conf.low_3" class="gt_row gt_center">0.83, 1.33</td>
<td headers="p.value_3" class="gt_row gt_center">0.7</td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="font-weight: bold;">    Household income quintile</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q1</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">—</td>
<td headers="conf.low_2" class="gt_row gt_center">—</td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center">—</td>
<td headers="conf.low_3" class="gt_row gt_center">—</td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q2</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.81</td>
<td headers="conf.low_2" class="gt_row gt_center">0.66, 0.98</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;">0.031</td>
<td headers="estimate_3" class="gt_row gt_center">0.80</td>
<td headers="conf.low_3" class="gt_row gt_center">0.66, 0.97</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;">0.025</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q3</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.81</td>
<td headers="conf.low_2" class="gt_row gt_center">0.67, 0.98</td>
<td headers="p.value_2" class="gt_row gt_center" style="font-weight: bold;">0.030</td>
<td headers="estimate_3" class="gt_row gt_center">0.80</td>
<td headers="conf.low_3" class="gt_row gt_center">0.66, 0.97</td>
<td headers="p.value_3" class="gt_row gt_center" style="font-weight: bold;">0.022</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q4</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.87</td>
<td headers="conf.low_2" class="gt_row gt_center">0.72, 1.04</td>
<td headers="p.value_2" class="gt_row gt_center">0.13</td>
<td headers="estimate_3" class="gt_row gt_center">0.85</td>
<td headers="conf.low_3" class="gt_row gt_center">0.71, 1.03</td>
<td headers="p.value_3" class="gt_row gt_center">0.10</td></tr>
    <tr><td headers="label" class="gt_row gt_left">    Q5</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center">0.93</td>
<td headers="conf.low_2" class="gt_row gt_center">0.77, 1.13</td>
<td headers="p.value_2" class="gt_row gt_center">0.5</td>
<td headers="estimate_3" class="gt_row gt_center">0.91</td>
<td headers="conf.low_3" class="gt_row gt_center">0.76, 1.10</td>
<td headers="p.value_3" class="gt_row gt_center">0.3</td></tr>
    <tr><td headers="label" class="gt_row gt_left">Error variance</td>
<td headers="estimate_1" class="gt_row gt_center"><br /></td>
<td headers="conf.low_1" class="gt_row gt_center"><br /></td>
<td headers="p.value_1" class="gt_row gt_center"><br /></td>
<td headers="estimate_2" class="gt_row gt_center"><br /></td>
<td headers="conf.low_2" class="gt_row gt_center"><br /></td>
<td headers="p.value_2" class="gt_row gt_center"><br /></td>
<td headers="estimate_3" class="gt_row gt_center"><br /></td>
<td headers="conf.low_3" class="gt_row gt_center"><br /></td>
<td headers="p.value_3" class="gt_row gt_center"><br /></td></tr>
    <tr><td headers="label" class="gt_row gt_left" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">    District variance</td>
<td headers="estimate_1" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">0.016</td>
<td headers="conf.low_1" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="p.value_1" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="estimate_2" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">0.016</td>
<td headers="conf.low_2" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="p.value_2" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="estimate_3" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;">0.011</td>
<td headers="conf.low_3" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td>
<td headers="p.value_3" class="gt_row gt_center" style="border-top-width: 2px; border-top-style: solid; border-top-color: #D3D3D3;"><br /></td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="10"><span data-qmd-base64="QWJicmV2aWF0aW9uczogQ0kgPSBDb25maWRlbmNlIEludGVydmFsLCBPUiA9IE9kZHMgUmF0aW8="><span class='gt_from_md'>Abbreviations: CI = Confidence Interval, OR = Odds Ratio</span></span></td>
    </tr>
    <tr class="gt_sourcenotes">
      <td class="gt_sourcenote" colspan="10">Intraclass correlation coefficient (ICC): null model: 0.5%; Model 1: 0.5%; Model: 2 0.3%.</td>
    </tr>
  </tfoot>
</table>
</div>
```

:::
:::


:::

::: {.callout-note title = "Methodology"}

The intraclass correlation coefficient (ICC), which measures how much variation in the outcome variable remains between level-two units. The following equation was used for calculating ICC:

$$
ICC = \frac{\tau_{00}}{\tau_{00} + \frac{\pi^2}{3}}
$$

$\tau_{00}$ is the district level variance and $\frac{\pi^2}{3}$ corresponds to individual level variance, because this study has a binary outcome variable.

:::


The odds ratios (ORs) for factors associated with the intention to quit smoking among cigarette smokers were estimated using multilevel logistic regression analysis and are presented in Table 4.

- Null model: The intraclass correlation coefficient (ICC) was 1.9%, indicating that approximately 1.9% of the total latent-scale variation in the intention to quit smoking was attributable to differences between districts. The likelihood ratio test revealed statistically significant between-district variation (LRT = 189.79, p < 0.001).

- Variation across models: The ICC decreased across the three models, suggesting that the inclusion of individual- and district-level characteristics helped explain the between-district variation in smoking cessation intention.

- In model 3: Higher level of deprivation index was significantly associated with lower odds of having intention to quit smoking. (Q4, OR: 0.85 (95 CI%: 0.75 to 0.95); Q5, OR: 0.80 (95 CI%: 0.71 to 0.90)).

- Individual variables associated with higher odds of having intention to quit: age group (50-59, >= 60), female, education (high school, college or more), high income quintile (Q5).   

- Individual variables associated with lower odds of having intention to quit: Living without spouse.

## Subgroup analysis


::: {.cell}

```{.r .cell-code}
d <- cig_smk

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

# for (v in covars) {
#   for (lv in levels(d[[v]])) {
#     
#     dat  <- d |> filter(.data[[v]] == lv) |> droplevels()
#     
#     # adjust for the other covariates; the stratifying variable is constant here
#     covs <- setdiff(covars, v)
#     covs <- covs[sapply(covs, function(x) nlevels(dat[[x]]) > 1)]   # skip covariates with one level
#     
#     f <- reformulate(c(cdi_var, covs, "(1 | signgu_code)"), response = "plan_quit")
#     
#     m <- tryCatch(
#       glmer(f, data = dat, family = binomial("logit"),
#             control = glmerControl(optimizer = "bobyqa")),
#       error = function(e) NULL
#     )
#     
#     # one cell per CDI level: the first is the reference
#     cells <- setNames(rep(NA_character_, length(cdi_lv)), cdi_lv)
#     cells[cdi_lv[1]] <- "1.00"
#     
#     if (!is.null(m)) {
#       res <- tidy(m, effects = "fixed", conf.int = TRUE, exponentiate = TRUE) |>
#         filter(startsWith(term, cdi_var)) |>
#         mutate(cdi = sub(paste0("^", cdi_var), "", term),
#                txt = sprintf("%.2f (%.2f to %.2f)", estimate, conf.low, conf.high))
#       cells[res$cdi] <- res$txt
#     } else {
#       message("Model failed for ", v, " = ", lv)
#     }
#     
#     results[[length(results) + 1]] <- bind_cols(
#       tibble(variable = v, level = lv, n = nrow(dat)),
#       as_tibble_row(cells)
#     )
#   }
# }
# 
# 
# tab <- bind_rows(results) |>
#   mutate(variable = factor(variable, levels = covars, labels = strata_vars[covars]))
# 
# 
# # column labels with (lowest) and (highest)
# lab <- as.list(setNames(cdi_lv, cdi_lv))
# lab[[1]]                  <- paste0(cdi_lv[1], " (lowest)")
# lab[[length(cdi_lv)]]     <- paste0(cdi_lv[length(cdi_lv)], " (highest)")
# 
# fn_tab <- tab |>
#   select(-n) |> 
#   gt(groupname_col = "variable", rowname_col = "level") |>
#   tab_spanner(label = "Community Deprivation Index", columns = all_of(cdi_lv)) |>
#   # cols_label(n = "N", .list = lab) |>
#   sub_missing(missing_text = "-") |>
#   cols_align("center", columns = c(all_of(cdi_lv))) |>
#   tab_style(
#     style     = cell_text(weight = "bold"),
#     locations = cells_row_groups()
#   ) |>
#   tab_footnote("OR from multilevel logistic models fitted within each subgroup, adjusted for the other covariates; first CDI level is the reference.")
# 
# saveRDS(fn_tab, paste0(model_dir,"sub_gr.rds"))

fn_tab <- readRDS(paste0(model_dir,"sub_gr.rds"))
fn_tab
```

::: {.cell-output-display}

```{=html}
<div id="qcsaeaoeda" style="padding-left:0px;padding-right:0px;padding-top:10px;padding-bottom:10px;overflow-x:auto;overflow-y:auto;width:auto;height:auto;">
<style>#qcsaeaoeda table {
  font-family: system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif, 'Apple Color Emoji', 'Segoe UI Emoji', 'Segoe UI Symbol', 'Noto Color Emoji';
  -webkit-font-smoothing: antialiased;
  -moz-osx-font-smoothing: grayscale;
}

#qcsaeaoeda thead, #qcsaeaoeda tbody, #qcsaeaoeda tfoot, #qcsaeaoeda tr, #qcsaeaoeda td, #qcsaeaoeda th {
  border-style: none;
}

#qcsaeaoeda p {
  margin: 0;
  padding: 0;
}

#qcsaeaoeda .gt_table {
  display: table;
  border-collapse: collapse;
  line-height: normal;
  margin-left: auto;
  margin-right: auto;
  color: #333333;
  font-size: 16px;
  font-weight: normal;
  font-style: normal;
  background-color: #FFFFFF;
  width: auto;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #A8A8A8;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #A8A8A8;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
}

#qcsaeaoeda .gt_caption {
  padding-top: 4px;
  padding-bottom: 4px;
}

#qcsaeaoeda .gt_title {
  color: #333333;
  font-size: 125%;
  font-weight: initial;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-color: #FFFFFF;
  border-bottom-width: 0;
}

#qcsaeaoeda .gt_subtitle {
  color: #333333;
  font-size: 85%;
  font-weight: initial;
  padding-top: 3px;
  padding-bottom: 5px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-color: #FFFFFF;
  border-top-width: 0;
}

#qcsaeaoeda .gt_heading {
  background-color: #FFFFFF;
  text-align: center;
  border-bottom-color: #FFFFFF;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#qcsaeaoeda .gt_bottom_border {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#qcsaeaoeda .gt_col_headings {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
}

#qcsaeaoeda .gt_col_heading {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 6px;
  padding-left: 5px;
  padding-right: 5px;
  overflow-x: hidden;
}

#qcsaeaoeda .gt_column_spanner_outer {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: normal;
  text-transform: inherit;
  padding-top: 0;
  padding-bottom: 0;
  padding-left: 4px;
  padding-right: 4px;
}

#qcsaeaoeda .gt_column_spanner_outer:first-child {
  padding-left: 0;
}

#qcsaeaoeda .gt_column_spanner_outer:last-child {
  padding-right: 0;
}

#qcsaeaoeda .gt_column_spanner {
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: bottom;
  padding-top: 5px;
  padding-bottom: 5px;
  overflow-x: hidden;
  display: inline-block;
  width: 100%;
}

#qcsaeaoeda .gt_spanner_row {
  border-bottom-style: hidden;
}

#qcsaeaoeda .gt_group_heading {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  text-align: left;
}

#qcsaeaoeda .gt_empty_group_heading {
  padding: 0.5px;
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  vertical-align: middle;
}

#qcsaeaoeda .gt_from_md > :first-child {
  margin-top: 0;
}

#qcsaeaoeda .gt_from_md > :last-child {
  margin-bottom: 0;
}

#qcsaeaoeda .gt_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  margin: 10px;
  border-top-style: solid;
  border-top-width: 1px;
  border-top-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 1px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 1px;
  border-right-color: #D3D3D3;
  vertical-align: middle;
  overflow-x: hidden;
}

#qcsaeaoeda .gt_stub {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
}

#qcsaeaoeda .gt_stub_row_group {
  color: #333333;
  background-color: #FFFFFF;
  font-size: 100%;
  font-weight: initial;
  text-transform: inherit;
  border-right-style: solid;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
  padding-left: 5px;
  padding-right: 5px;
  vertical-align: top;
}

#qcsaeaoeda .gt_row_group_first td {
  border-top-width: 2px;
}

#qcsaeaoeda .gt_row_group_first th {
  border-top-width: 2px;
}

#qcsaeaoeda .gt_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#qcsaeaoeda .gt_first_summary_row {
  border-top-style: solid;
  border-top-color: #D3D3D3;
}

#qcsaeaoeda .gt_first_summary_row.thick {
  border-top-width: 2px;
}

#qcsaeaoeda .gt_last_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#qcsaeaoeda .gt_grand_summary_row {
  color: #333333;
  background-color: #FFFFFF;
  text-transform: inherit;
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
}

#qcsaeaoeda .gt_first_grand_summary_row {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-top-style: double;
  border-top-width: 6px;
  border-top-color: #D3D3D3;
}

#qcsaeaoeda .gt_last_grand_summary_row_top {
  padding-top: 8px;
  padding-bottom: 8px;
  padding-left: 5px;
  padding-right: 5px;
  border-bottom-style: double;
  border-bottom-width: 6px;
  border-bottom-color: #D3D3D3;
}

#qcsaeaoeda .gt_striped {
  background-color: rgba(128, 128, 128, 0.05);
}

#qcsaeaoeda .gt_table_body {
  border-top-style: solid;
  border-top-width: 2px;
  border-top-color: #D3D3D3;
  border-bottom-style: solid;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
}

#qcsaeaoeda .gt_footnotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#qcsaeaoeda .gt_footnote {
  margin: 0px;
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#qcsaeaoeda .gt_sourcenotes {
  color: #333333;
  background-color: #FFFFFF;
  border-bottom-style: none;
  border-bottom-width: 2px;
  border-bottom-color: #D3D3D3;
  border-left-style: none;
  border-left-width: 2px;
  border-left-color: #D3D3D3;
  border-right-style: none;
  border-right-width: 2px;
  border-right-color: #D3D3D3;
}

#qcsaeaoeda .gt_sourcenote {
  font-size: 90%;
  padding-top: 4px;
  padding-bottom: 4px;
  padding-left: 5px;
  padding-right: 5px;
}

#qcsaeaoeda .gt_left {
  text-align: left;
}

#qcsaeaoeda .gt_center {
  text-align: center;
}

#qcsaeaoeda .gt_right {
  text-align: right;
  font-variant-numeric: tabular-nums;
}

#qcsaeaoeda .gt_font_normal {
  font-weight: normal;
}

#qcsaeaoeda .gt_font_bold {
  font-weight: bold;
}

#qcsaeaoeda .gt_font_italic {
  font-style: italic;
}

#qcsaeaoeda .gt_super {
  font-size: 65%;
}

#qcsaeaoeda .gt_footnote_marks {
  font-size: 75%;
  vertical-align: 0.4em;
  position: initial;
}

#qcsaeaoeda .gt_asterisk {
  font-size: 100%;
  vertical-align: 0;
}

#qcsaeaoeda .gt_indent_1 {
  text-indent: 5px;
}

#qcsaeaoeda .gt_indent_2 {
  text-indent: 10px;
}

#qcsaeaoeda .gt_indent_3 {
  text-indent: 15px;
}

#qcsaeaoeda .gt_indent_4 {
  text-indent: 20px;
}

#qcsaeaoeda .gt_indent_5 {
  text-indent: 25px;
}

#qcsaeaoeda .katex-display {
  display: inline-flex !important;
  margin-bottom: 0.75em !important;
}

#qcsaeaoeda div.Reactable > div.rt-table > div.rt-thead > div.rt-tr.rt-tr-group-header > div.rt-th-group:after {
  height: 0px !important;
}
</style>
<table class="gt_table" data-quarto-disable-processing="false" data-quarto-bootstrap="false">
  <thead>
    <tr class="gt_col_headings gt_spanner_row">
      <th class="gt_col_heading gt_columns_bottom_border gt_left" rowspan="2" colspan="1" scope="col" id="a::stub"></th>
      <th class="gt_center gt_columns_top_border gt_column_spanner_outer" rowspan="1" colspan="5" scope="colgroup" id="Community-Deprivation-Index">
        <div class="gt_column_spanner">Community Deprivation Index</div>
      </th>
    </tr>
    <tr class="gt_col_headings">
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="Q1-(Least-deprived)">Q1 (Least deprived)</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="Q2">Q2</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="Q3">Q3</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="Q4">Q4</th>
      <th class="gt_col_heading gt_columns_bottom_border gt_center" rowspan="1" colspan="1" scope="col" id="Q5-(Most-deprived)">Q5 (Most deprived)</th>
    </tr>
  </thead>
  <tbody class="gt_table_body">
    <tr class="gt_group_heading_row">
      <th colspan="6" class="gt_group_heading" style="font-weight: bold;" scope="colgroup" id="Age-(years)">Age (years)</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_1" scope="row" class="gt_row gt_left gt_stub">19-29</th>
<td headers="Age-(years) stub_1_1 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Age-(years) stub_1_1 Q2" class="gt_row gt_center">1.16 (0.92 to 1.47)</td>
<td headers="Age-(years) stub_1_1 Q3" class="gt_row gt_center">1.00 (0.78 to 1.26)</td>
<td headers="Age-(years) stub_1_1 Q4" class="gt_row gt_center">1.18 (0.91 to 1.55)</td>
<td headers="Age-(years) stub_1_1 Q5-(Most-deprived)" class="gt_row gt_center">1.13 (0.84 to 1.52)</td></tr>
    <tr><th id="stub_1_2" scope="row" class="gt_row gt_left gt_stub">30-39</th>
<td headers="Age-(years) stub_1_2 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Age-(years) stub_1_2 Q2" class="gt_row gt_center">0.97 (0.79 to 1.20)</td>
<td headers="Age-(years) stub_1_2 Q3" class="gt_row gt_center">0.97 (0.78 to 1.20)</td>
<td headers="Age-(years) stub_1_2 Q4" class="gt_row gt_center">0.87 (0.68 to 1.10)</td>
<td headers="Age-(years) stub_1_2 Q5-(Most-deprived)" class="gt_row gt_center">0.65 (0.49 to 0.87)</td></tr>
    <tr><th id="stub_1_3" scope="row" class="gt_row gt_left gt_stub">40-49</th>
<td headers="Age-(years) stub_1_3 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Age-(years) stub_1_3 Q2" class="gt_row gt_center">0.82 (0.69 to 0.96)</td>
<td headers="Age-(years) stub_1_3 Q3" class="gt_row gt_center">0.91 (0.77 to 1.08)</td>
<td headers="Age-(years) stub_1_3 Q4" class="gt_row gt_center">0.83 (0.70 to 0.99)</td>
<td headers="Age-(years) stub_1_3 Q5-(Most-deprived)" class="gt_row gt_center">0.72 (0.59 to 0.87)</td></tr>
    <tr><th id="stub_1_4" scope="row" class="gt_row gt_left gt_stub">50-59</th>
<td headers="Age-(years) stub_1_4 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Age-(years) stub_1_4 Q2" class="gt_row gt_center">0.92 (0.77 to 1.11)</td>
<td headers="Age-(years) stub_1_4 Q3" class="gt_row gt_center">0.97 (0.80 to 1.16)</td>
<td headers="Age-(years) stub_1_4 Q4" class="gt_row gt_center">0.83 (0.69 to 1.00)</td>
<td headers="Age-(years) stub_1_4 Q5-(Most-deprived)" class="gt_row gt_center">0.81 (0.67 to 0.97)</td></tr>
    <tr><th id="stub_1_5" scope="row" class="gt_row gt_left gt_stub">&gt;=60</th>
<td headers="Age-(years) stub_1_5 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Age-(years) stub_1_5 Q2" class="gt_row gt_center">0.83 (0.71 to 0.98)</td>
<td headers="Age-(years) stub_1_5 Q3" class="gt_row gt_center">0.80 (0.69 to 0.93)</td>
<td headers="Age-(years) stub_1_5 Q4" class="gt_row gt_center">0.78 (0.67 to 0.91)</td>
<td headers="Age-(years) stub_1_5 Q5-(Most-deprived)" class="gt_row gt_center">0.77 (0.66 to 0.90)</td></tr>
    <tr class="gt_group_heading_row">
      <th colspan="6" class="gt_group_heading" style="font-weight: bold;" scope="colgroup" id="Sex">Sex</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_6" scope="row" class="gt_row gt_left gt_stub">Male</th>
<td headers="Sex stub_1_6 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Sex stub_1_6 Q2" class="gt_row gt_center">0.89 (0.79 to 1.00)</td>
<td headers="Sex stub_1_6 Q3" class="gt_row gt_center">0.89 (0.79 to 1.00)</td>
<td headers="Sex stub_1_6 Q4" class="gt_row gt_center">0.86 (0.76 to 0.96)</td>
<td headers="Sex stub_1_6 Q5-(Most-deprived)" class="gt_row gt_center">0.79 (0.70 to 0.89)</td></tr>
    <tr><th id="stub_1_7" scope="row" class="gt_row gt_left gt_stub">Female</th>
<td headers="Sex stub_1_7 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Sex stub_1_7 Q2" class="gt_row gt_center">1.01 (0.82 to 1.24)</td>
<td headers="Sex stub_1_7 Q3" class="gt_row gt_center">0.98 (0.80 to 1.21)</td>
<td headers="Sex stub_1_7 Q4" class="gt_row gt_center">0.77 (0.62 to 0.97)</td>
<td headers="Sex stub_1_7 Q5-(Most-deprived)" class="gt_row gt_center">0.85 (0.67 to 1.08)</td></tr>
    <tr class="gt_group_heading_row">
      <th colspan="6" class="gt_group_heading" style="font-weight: bold;" scope="colgroup" id="Marital-status">Marital status</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_8" scope="row" class="gt_row gt_left gt_stub">Living with spouse</th>
<td headers="Marital-status stub_1_8 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Marital-status stub_1_8 Q2" class="gt_row gt_center">0.82 (0.72 to 0.94)</td>
<td headers="Marital-status stub_1_8 Q3" class="gt_row gt_center">0.85 (0.74 to 0.98)</td>
<td headers="Marital-status stub_1_8 Q4" class="gt_row gt_center">0.81 (0.71 to 0.93)</td>
<td headers="Marital-status stub_1_8 Q5-(Most-deprived)" class="gt_row gt_center">0.76 (0.66 to 0.87)</td></tr>
    <tr><th id="stub_1_9" scope="row" class="gt_row gt_left gt_stub">Living without spouse</th>
<td headers="Marital-status stub_1_9 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Marital-status stub_1_9 Q2" class="gt_row gt_center">1.01 (0.89 to 1.14)</td>
<td headers="Marital-status stub_1_9 Q3" class="gt_row gt_center">0.96 (0.85 to 1.09)</td>
<td headers="Marital-status stub_1_9 Q4" class="gt_row gt_center">0.89 (0.78 to 1.02)</td>
<td headers="Marital-status stub_1_9 Q5-(Most-deprived)" class="gt_row gt_center">0.85 (0.75 to 0.97)</td></tr>
    <tr class="gt_group_heading_row">
      <th colspan="6" class="gt_group_heading" style="font-weight: bold;" scope="colgroup" id="Occupational-categories">Occupational categories</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_10" scope="row" class="gt_row gt_left gt_stub">White</th>
<td headers="Occupational-categories stub_1_10 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Occupational-categories stub_1_10 Q2" class="gt_row gt_center">0.90 (0.75 to 1.08)</td>
<td headers="Occupational-categories stub_1_10 Q3" class="gt_row gt_center">0.87 (0.72 to 1.05)</td>
<td headers="Occupational-categories stub_1_10 Q4" class="gt_row gt_center">0.78 (0.64 to 0.95)</td>
<td headers="Occupational-categories stub_1_10 Q5-(Most-deprived)" class="gt_row gt_center">0.68 (0.54 to 0.84)</td></tr>
    <tr><th id="stub_1_11" scope="row" class="gt_row gt_left gt_stub">Pink</th>
<td headers="Occupational-categories stub_1_11 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Occupational-categories stub_1_11 Q2" class="gt_row gt_center">0.84 (0.68 to 1.04)</td>
<td headers="Occupational-categories stub_1_11 Q3" class="gt_row gt_center">0.88 (0.71 to 1.08)</td>
<td headers="Occupational-categories stub_1_11 Q4" class="gt_row gt_center">0.87 (0.70 to 1.09)</td>
<td headers="Occupational-categories stub_1_11 Q5-(Most-deprived)" class="gt_row gt_center">0.69 (0.55 to 0.88)</td></tr>
    <tr><th id="stub_1_12" scope="row" class="gt_row gt_left gt_stub">Blue</th>
<td headers="Occupational-categories stub_1_12 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Occupational-categories stub_1_12 Q2" class="gt_row gt_center">0.87 (0.75 to 1.00)</td>
<td headers="Occupational-categories stub_1_12 Q3" class="gt_row gt_center">0.89 (0.77 to 1.03)</td>
<td headers="Occupational-categories stub_1_12 Q4" class="gt_row gt_center">0.85 (0.73 to 0.98)</td>
<td headers="Occupational-categories stub_1_12 Q5-(Most-deprived)" class="gt_row gt_center">0.78 (0.67 to 0.89)</td></tr>
    <tr><th id="stub_1_13" scope="row" class="gt_row gt_left gt_stub">Inoccupation</th>
<td headers="Occupational-categories stub_1_13 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Occupational-categories stub_1_13 Q2" class="gt_row gt_center">1.01 (0.84 to 1.21)</td>
<td headers="Occupational-categories stub_1_13 Q3" class="gt_row gt_center">0.98 (0.82 to 1.17)</td>
<td headers="Occupational-categories stub_1_13 Q4" class="gt_row gt_center">0.90 (0.74 to 1.08)</td>
<td headers="Occupational-categories stub_1_13 Q5-(Most-deprived)" class="gt_row gt_center">0.98 (0.81 to 1.18)</td></tr>
    <tr class="gt_group_heading_row">
      <th colspan="6" class="gt_group_heading" style="font-weight: bold;" scope="colgroup" id="Educational-level">Educational level</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_14" scope="row" class="gt_row gt_left gt_stub">Middle school or less</th>
<td headers="Educational-level stub_1_14 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Educational-level stub_1_14 Q2" class="gt_row gt_center">1.01 (0.81 to 1.26)</td>
<td headers="Educational-level stub_1_14 Q3" class="gt_row gt_center">0.99 (0.80 to 1.23)</td>
<td headers="Educational-level stub_1_14 Q4" class="gt_row gt_center">0.93 (0.75 to 1.14)</td>
<td headers="Educational-level stub_1_14 Q5-(Most-deprived)" class="gt_row gt_center">0.93 (0.76 to 1.15)</td></tr>
    <tr><th id="stub_1_15" scope="row" class="gt_row gt_left gt_stub">High school</th>
<td headers="Educational-level stub_1_15 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Educational-level stub_1_15 Q2" class="gt_row gt_center">0.84 (0.73 to 0.98)</td>
<td headers="Educational-level stub_1_15 Q3" class="gt_row gt_center">0.91 (0.78 to 1.05)</td>
<td headers="Educational-level stub_1_15 Q4" class="gt_row gt_center">0.82 (0.71 to 0.95)</td>
<td headers="Educational-level stub_1_15 Q5-(Most-deprived)" class="gt_row gt_center">0.73 (0.63 to 0.85)</td></tr>
    <tr><th id="stub_1_16" scope="row" class="gt_row gt_left gt_stub">College or over</th>
<td headers="Educational-level stub_1_16 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Educational-level stub_1_16 Q2" class="gt_row gt_center">0.94 (0.82 to 1.07)</td>
<td headers="Educational-level stub_1_16 Q3" class="gt_row gt_center">0.88 (0.76 to 1.01)</td>
<td headers="Educational-level stub_1_16 Q4" class="gt_row gt_center">0.86 (0.75 to 1.00)</td>
<td headers="Educational-level stub_1_16 Q5-(Most-deprived)" class="gt_row gt_center">0.82 (0.70 to 0.95)</td></tr>
    <tr class="gt_group_heading_row">
      <th colspan="6" class="gt_group_heading" style="font-weight: bold;" scope="colgroup" id="Household-income">Household income</th>
    </tr>
    <tr class="gt_row_group_first"><th id="stub_1_17" scope="row" class="gt_row gt_left gt_stub">Q1</th>
<td headers="Household-income stub_1_17 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Household-income stub_1_17 Q2" class="gt_row gt_center">0.88 (0.70 to 1.10)</td>
<td headers="Household-income stub_1_17 Q3" class="gt_row gt_center">0.81 (0.65 to 1.00)</td>
<td headers="Household-income stub_1_17 Q4" class="gt_row gt_center">0.78 (0.63 to 0.96)</td>
<td headers="Household-income stub_1_17 Q5-(Most-deprived)" class="gt_row gt_center">0.78 (0.63 to 0.96)</td></tr>
    <tr><th id="stub_1_18" scope="row" class="gt_row gt_left gt_stub">Q2</th>
<td headers="Household-income stub_1_18 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Household-income stub_1_18 Q2" class="gt_row gt_center">0.96 (0.78 to 1.17)</td>
<td headers="Household-income stub_1_18 Q3" class="gt_row gt_center">0.84 (0.69 to 1.02)</td>
<td headers="Household-income stub_1_18 Q4" class="gt_row gt_center">0.89 (0.73 to 1.09)</td>
<td headers="Household-income stub_1_18 Q5-(Most-deprived)" class="gt_row gt_center">0.86 (0.70 to 1.05)</td></tr>
    <tr><th id="stub_1_19" scope="row" class="gt_row gt_left gt_stub">Q3</th>
<td headers="Household-income stub_1_19 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Household-income stub_1_19 Q2" class="gt_row gt_center">0.88 (0.75 to 1.04)</td>
<td headers="Household-income stub_1_19 Q3" class="gt_row gt_center">0.93 (0.79 to 1.09)</td>
<td headers="Household-income stub_1_19 Q4" class="gt_row gt_center">0.79 (0.67 to 0.94)</td>
<td headers="Household-income stub_1_19 Q5-(Most-deprived)" class="gt_row gt_center">0.78 (0.65 to 0.93)</td></tr>
    <tr><th id="stub_1_20" scope="row" class="gt_row gt_left gt_stub">Q4</th>
<td headers="Household-income stub_1_20 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Household-income stub_1_20 Q2" class="gt_row gt_center">0.92 (0.77 to 1.11)</td>
<td headers="Household-income stub_1_20 Q3" class="gt_row gt_center">0.99 (0.82 to 1.19)</td>
<td headers="Household-income stub_1_20 Q4" class="gt_row gt_center">0.88 (0.72 to 1.06)</td>
<td headers="Household-income stub_1_20 Q5-(Most-deprived)" class="gt_row gt_center">0.76 (0.62 to 0.93)</td></tr>
    <tr><th id="stub_1_21" scope="row" class="gt_row gt_left gt_stub">Q5</th>
<td headers="Household-income stub_1_21 Q1-(Least-deprived)" class="gt_row gt_center">1.00</td>
<td headers="Household-income stub_1_21 Q2" class="gt_row gt_center">0.88 (0.75 to 1.03)</td>
<td headers="Household-income stub_1_21 Q3" class="gt_row gt_center">0.93 (0.78 to 1.10)</td>
<td headers="Household-income stub_1_21 Q4" class="gt_row gt_center">0.90 (0.76 to 1.07)</td>
<td headers="Household-income stub_1_21 Q5-(Most-deprived)" class="gt_row gt_center">0.74 (0.61 to 0.89)</td></tr>
  </tbody>
  <tfoot>
    <tr class="gt_footnotes">
      <td class="gt_footnote" colspan="6"> OR from multilevel logistic models fitted within each subgroup, adjusted for the other covariates; first CDI level is the reference.</td>
    </tr>
  </tfoot>
</table>
</div>
```

:::
:::



