required <- c("readxl", "magrittr", "lubridate", "janitor", "dplyr", "stringr", "tidyr")
to_install <- required[!required %in% installed.packages()[, "Package"]]
if (length(to_install))
  install.packages(to_install)
invisible(sapply(required, library, character.only = TRUE))

### gugunsi code

ggs_code <- read_excel("D:/Nguyen/project/data/gugusi_code/KIKcd_B.20261026(말소코드포함).xlsx")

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
  filter(check == TRUE)

ggs_code |>
  filter(gugunsi == "수원시")


### community deprivation index
car_ownership <- read_excel( "../data/2025_census/gugunsi/car_ownership_ggs.xlsx",
                             col_types = c("text", "numeric", "numeric",
                                          "numeric", "numeric", "numeric",
                                          "numeric", "numeric", "numeric",
                                          "numeric", "numeric", "numeric"))

car_ownership[-1,] |>
  select(1:3) |>
  set_colnames(c("address","total_house","house_without_cars")) |>
  filter(!(address %in% c("동부", "읍부", "면부", "전국"))) |>
  mutate(
      is_sub  = str_detect(address, "^[\\s\\u3000]"),
      name    = str_squish(address),
      city    = if_else(!is_sub, name, NA_character_),
      gugunsi = if_else(is_sub, name, NA_character_)
    ) |>
  fill(city, .direction = "down") |>
  filter(!(gugunsi %in% c("동부", "읍부", "면부", "전국"))) |>
  mutate(gugunsi = case_when(city == "세종특별자치시" ~ city,.default = gugunsi),
         full_name = str_c(city, gugunsi, sep = " ")) |>
  select(city, gugunsi, full_name, total_house, house_without_cars) |>
  filter(!is.na(full_name)) |>
  # mutate(
  #   type = str_sub(gugunsi, -1),
  #   si_marker = case_when(
  #     type == "시" ~ gugunsi,
  #     type == "군" ~ "",
  #     .default = NA_character_
  #   )
  # ) |>
  # group_by(city) |>
  # fill(si_marker, .direction = "down") |>
  # ungroup() |>
  # mutate(
  #   parent_si = if_else(type == "구" & !is.na(si_marker) & si_marker != "",
  #                       si_marker, NA_character_)
  # ) |>
  # unite("full_name", city, parent_si, gugunsi,
  #       sep = " ", na.rm = TRUE, remove = FALSE)|>
  # select(-type, -si_marker) |>
  # filter(city == "경기도") |>
  # mutate(full_name2 = str_c(parent_si, gugunsi, sep = " ")) |>
  mutate(check_full = full_name %in% ggs_code$full_name) |>
  filter(check_full == FALSE) |> View()

ggs_code |>
  filter(city == "경기도")

"부산광역시"


  mutate(
    type = str_sub(gugunsi, -1),
    si_marker = case_when(
      type == "시" ~ gugunsi,
      type == "군" ~ "",
      .default = NA_character_
    )
  ) |>
  group_by(city) |>
  fill(si_marker, .direction = "down") |>
  ungroup() |>
  mutate(
    parent_si = if_else(type == "구" & !is.na(si_marker) & si_marker != "",
                        si_marker, NA_character_)
  ) |>
  unite("full_name", city, parent_si, gugunsi,
        sep = " ", na.rm = TRUE, remove = FALSE)|>
  select(-type, -si_marker) |>
  mutate(parent_add = str_c(parent_si, gugunsi, sep = " "),
         gugunsi = case_when(city == "세종특별자치시" ~ city,.default = gugunsi),
         check_ggs = gugunsi %in% ggs_code$gugunsi,
         check_parent = parent_add %in% ggs_code$gugunsi) |>
  filter(check_ggs == TRUE | check_parent == TRUE) |>
  mutate(final_add = case_when(check_ggs == TRUE ~ gugunsi,
                               check_parent == TRUE ~ parent_add),
         car_own = house_without_cars/total_house) |>
  select(city, final_add,car_own)

ggs_code |>
  full_join(car_ownership, by = join_by(gugunsi == final_add,
                                        city == city))


df_fixed

ggs_code |>
  filter(gugunsi == "세종특별자치시")
