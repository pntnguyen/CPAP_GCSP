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
  "paletteer"
)
to_install <- required[!required %in% installed.packages()[, "Package"]]
if (length(to_install))
  install.packages(to_install)
invisible(sapply(required, library, character.only = TRUE))

### gugunsi code

ggs_code <- read_excel("../data/gugusi_code/KIKcd_B.20261026(말소코드포함).xlsx")

ggs_code <- ggs_code |>
  select(1:3) |>
  set_colnames(c("code", "city", "gugunsi")) |>
  mutate(code_5 = str_sub(code, start = 1, end = 5),
         gugunsi = case_when(code_5 == "36110" ~ city,.default = gugunsi)) |>
  filter(!is.na(gugunsi)) |>
  select(-code) |>
  distinct() |>
  mutate(check = code_5 %in% df$signgu_code,
         full_name = str_c(city, gugunsi, sep = " ")) |>
  filter(check == TRUE) |>
  select(-check)

### Korea map
kor_map_sido <- read_sf("../data/gugusi_code/bnd_sido_00_2025_2Q/bnd_sido_00_2025_2Q.shp")
kor_map_ggs <- read_sf("../data/gugusi_code/bnd_sigungu_00_2025_2Q/bnd_sigungu_00_2025_2Q.shp")

city_code_ref <- kor_map_sido |>
  as.data.frame() |>
  select(SIDO_CD,SIDO_NM)

kor_map_ggs <- kor_map_ggs |>
  mutate(city_code = str_extract(SIGUNGU_CD, "^.{2}")) |>
  left_join(city_code_ref, by = join_by(city_code == SIDO_CD,
                                        SIDO_NM == SIDO_NM)) |>
  mutate(full_name = str_c(SIDO_NM, SIGUNGU_NM, sep = " ")) |>
  left_join(ggs_code[,c("code_5","full_name")], by = "full_name")




kor_map_ggs |>
  ggplot(aes()) +
  geom_sf() +
  theme_void()


####

# census name -> reference name
province_fix <- c("강원도" = "강원특별자치도", "전라북도" = "전북특별자치도")
skip_rows    <- c("전국", "동부", "읍부", "면부")

to_reference_address <- function(data, col, reference) {

  out <- data |>
    mutate(
      .raw    = as.character({{col}}),
      .indent = str_detect(.raw, "^[\\s\\u3000]"),   # full-width or normal space
      .name   = str_squish(.raw)
    ) |>
    filter(!.name %in% skip_rows) |>                 # nation total, 동부/읍부/면부
    mutate(
      .province = if_else(
        !.indent,
        coalesce(unname(province_fix[.name]), .name),
        NA_character_
      )
    ) |>
    fill(.province) |>
    filter(.indent) |>                               # drop the province header rows
    group_by(.province) |>
    mutate(
      .type = str_sub(.name, -1),
      .last = if_else(.type != "구", .name, NA_character_)
    ) |>
    fill(.last) |>                                   # latest 시/군 above each row
    mutate(
      .parent    = if_else(.type == "구" & str_detect(.last, "시$"),
                           .last, NA_character_),
      .is_parent = .type == "시" & .name %in% na.omit(.parent)
    ) |>
    ungroup() |>
    mutate(
      address = case_when(
        .name == "세종시" ~ "세종특별자치시 세종특별자치시",
        .default = str_c(.province, " ",
                         coalesce(str_c(.parent, " "), ""), .name)
      )
    )

  kept <- out |> filter(!.is_parent, address %in% reference)

  # diagnostics
  message("Rows kept: ", nrow(kept), " | reference rows: ", length(reference))
  not_in_ref  <- out |> filter(!.is_parent, !address %in% reference) |> pull(address)
  not_in_data <- setdiff(reference, kept$address)
  if (length(not_in_ref))  message("In data but not in reference: ",
                                   paste(not_in_ref, collapse = ", "))
  if (length(not_in_data)) message("In reference but not in data: ",
                                   paste(not_in_data, collapse = ", "))

  kept |>
    relocate(address) |>
    select(-starts_with("."))
}


### community deprivation index
#### car ownership
car_ownership <- read_excel( "../data/2025_census/gugunsi/car_ownership_ggs.xlsx",
                             col_types = c("text", "numeric", "numeric",
                                          "numeric", "numeric", "numeric",
                                          "numeric", "numeric", "numeric",
                                          "numeric", "numeric", "numeric")) |>
  slice(-1) |>
  select(1:3) |>
  set_colnames(c("address", "total_house", "house_without_cars"))

car_ownership_clean <- to_reference_address(car_ownership, address, ggs_code$full_name) |>
  mutate(house_without_cars_per = house_without_cars/total_house) |>
  select(address,house_without_cars_per)

### older pop indicators
older_pop <- read_excel("D:/Nguyen/project/data/2025_census/gugunsi/older_pop.xlsx",
                        col_types = c("text", "text", "numeric")) |>
  slice(-1) |>
  set_colnames(c("address", "age_group", "person")) |>
  fill(address)

older_pop_clean <- to_reference_address(older_pop, address, ggs_code$full_name) |>
  pivot_wider(names_from = age_group, values_from = person) |>
  set_colnames(c("address", "total_pop", "older_65y")) |>
  mutate(older_per = older_65y / total_pop) |>
  select(address, older_per)

## single-person households

single_person_hh <- read_excel("D:/Nguyen/project/data/2025_census/gugunsi/one_person_hh.xlsx",
                               col_types = c("text", "numeric", "numeric")) |>
  slice(-1) |>
  set_colnames(c("address", "total_hh", "single_person_hh"))


single_person_hh_clean <- to_reference_address(single_person_hh, address, ggs_code$full_name) |>
  mutate(single_person_hh_per = single_person_hh / total_hh) |>
  select(address, single_person_hh_per)

## female-headed households

female_headed_hh <- read_excel("D:/Nguyen/project/data/2025_census/gugunsi/female_headed_hh.xlsx",
                               col_types = c("text", "text", "text",
                                             "numeric")) |>
  select(-3) |>
  slice(-1) |>
  set_colnames(c("address","head_hh_gender","number_hh")) |>
  fill(address)

female_headed_hh_clean <- to_reference_address(female_headed_hh, address, ggs_code$full_name) |>
  pivot_wider(names_from = head_hh_gender, values_from = number_hh) |>
  set_colnames(c("address", "total_hh", "female_head_hh")) |>
  mutate(fm_head_per = female_head_hh / total_hh) |>
  select(address, fm_head_per)

### non-apartment
apartment_hh <- read_excel("D:/Nguyen/project/data/2025_census/gugunsi/apartment_hh.xlsx",
                           col_types = c("text", "text", "numeric")) |>
  slice(-1) |>
  set_colnames(c("address","type","number_hh")) |>
  fill(address)

non_apartment_hh_clean <- to_reference_address(apartment_hh, address, ggs_code$full_name) |>
  pivot_wider(names_from = type, values_from = number_hh) |>
  set_colnames(c("address", "total_hh", "aparment_hh")) |>
  mutate(non_apartment_hh = 1 - (aparment_hh / total_hh)) |>
  select(address, non_apartment_hh)

## disvorce
## note: population older than 18y
disvorce <- read_excel("D:/Nguyen/project/data/2025_census/gugunsi/disvorce.xlsx",
                       col_types = c("text", "text", "numeric",
                                     "numeric")) |>
  select(-2) |>
  slice(-1) |>
  set_colnames(c("address","older_18y_pop","disvorce_widowed"))

disvorce_cleaned <- to_reference_address(disvorce, address, ggs_code$full_name) |>
  mutate(disvorce_prevalence = disvorce_widowed/older_18y_pop) |>
  select(address, disvorce_prevalence)

## person with less than secondary education

education <- read_excel("D:/Nguyen/project/data/2025_census/gugunsi/education.xlsx",
                        col_types = c("text", "text", "text",
                                      "text", "numeric", "numeric", "numeric"))|>
  slice(-1) |>
  select(-2, -4) |>
  set_colnames(c("address", "age_group", "total", "elementary", "primary")) |>
  fill(address)

education_cleaned <- to_reference_address(education, address, ggs_code$full_name) |>
  mutate(across(c(total, elementary, primary), ~ replace_na(.x, 0))) |>
  group_by(address) |>
  summarise(total = sum(total),
          elementary = sum(elementary),
          primary = sum(primary)) |>
  mutate(lower_highschool = elementary + primary,
         lower_highschool_per = lower_highschool/total) |>
  select(address,lower_highschool_per)

## A substandard living environment:

living_evironment <- read_excel("D:/Nguyen/project/data/2025_census/gugunsi/living_evironment.xlsx",
                                col_types = c("text", "text", "numeric",
                                              "numeric", "numeric", "numeric",
                                              "numeric", "numeric", "numeric",
                                              "numeric", "numeric", "numeric",
                                              "numeric"))|>
  slice(-1) |>
  select(-2) |>
  mutate(across(-1, ~ replace_na(.x, 0))) |>
  mutate(total = rowSums(across(3:12), na.rm = TRUE)) |>
  select(1:2,total) |>
  set_colnames(c("address", "total_hh", "substandard"))

living_evironment_cleaned <- to_reference_address(living_evironment, address, ggs_code$full_name) |>
  mutate(substandard_per = substandard / total_hh) |>
  select(address, substandard_per)

### low social class household
### need micro data to calculate it as answer from kosis
## https://kosis.kr/civilComplaint/qnaDetail.do%3Bjsessionid%3DNvSHaB7PKgxO60bXyLG6JrQiTd6oRHAt9PNlEF5208V10jSMnnQUu4lCOdAfa9DK.STAT_WAS1_servlet_engine1?boardIdx=21528
## 1st option: use 8 indicators
## 2nd option: use 8 indicators in 2025, and 1 indicators in 2020 (need submit the request to MDIS, was rejected)

## z-score

cdi_list <- list(
  car_ownership_clean,
  older_pop_clean,
  single_person_hh_clean,
  female_headed_hh_clean,
  non_apartment_hh_clean,
  disvorce_cleaned,
  education_cleaned,
  living_evironment_cleaned
)

cdi_df <- cdi_list |>
  reduce(full_join, by = "address")

### standardization using z-score

cdi_df <- cdi_df |>
  mutate(
    across(2:9, ~ as.vector(scale(.x)), .names = "{.col}_z"),
    address = case_when(address == "세종특별자치시 세종특별자치시" ~ "세종특별자치시 세종시",
                        .default = address)
  ) |>
  select(1, ends_with("z"))

cdi_df |>
  select(-1) |>
  pivot_longer(everything(), names_to = "indicator", values_to = "value") |>
  ggplot(aes(x = value)) +
  geom_histogram(bins = 30,
                 fill = "#0072B2",
                 color = "white") +
  facet_wrap( ~ indicator, scales = "free", ncol = 3) +
  labs(x = NULL, y = "Count") +
  theme_bw()

## factor analysis

x <- cdi_df |> select(ends_with("_z")) |> na.omit()

KMO(x)                                   # suitability; above 0.6 is acceptable
cortest.bartlett(cor(x), n = nrow(x))    # correlations are not all zero
fa.parallel(x, fa = "fa")                # suggests the number of factors

fit <- fa(x, nfactors = 2, rotate = "varimax", fm = "ml")
print(fit$loadings, cutoff = 0.3)
fit$loadings

###

cdi_df <- cdi_df |>
  mutate(cdi = rowSums(pick(2:9), na.rm = TRUE),
         cdi_q5 = ntile(cdi, 5),
         cdi_q5 = factor(cdi_q5,
                         levels = 1:5,
                         labels = c("Q1 (Least deprived)", "Q2", "Q3", "Q4", "Q5 (Most deprived)"))
         )

cols <- as.character(paletteer::paletteer_c("ggthemes::Classic Red", 5))

cdi_df |>
  select(1,cdi_q5) |>
  right_join(kor_map_ggs, by = join_by("address" == "full_name")) |>
  ggplot(aes(fill = cdi_q5, geometry = geometry)) +
  geom_sf(color = "white") +
  scale_fill_manual(
    values   = cols,
    name     = "Area Deprivation Index (ADI)"
  ) +
  theme_void()

colnames(kor_map_ggs)

kor_map_ggs |>
  ggplot(aes()) +
  geom_sf() +
  theme_void()


