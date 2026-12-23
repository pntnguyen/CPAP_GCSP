### not in high risk drinking group
## non-drinker, drink under 5 shots (for women) or under seven shots (for men) in a single sitting
## sex: 1 male, 2 female
## drb_03z1 == (1,2) women, drb_03z1 == (1,2,3) men

## and consuming alcohol less than once per week.
# drb_01z3: Annual frequency of alcohol consumption. in 1,2,3,4

df |>
  pull(drb_01z3) |>
  unique()


df <- df |>
  filter(!drb_03z1 %in% c(7, 9)) |>
  mutate(
    low_amount = case_when(
      sex == 1 ~ drb_03z1 %in% c(1, 2, 3),
      # men: under 7 drinks per sitting
      sex == 2 ~ drb_03z1 %in% c(1, 2),
      # women: under 5 drinks per sitting
      .default = NA
    ),
    low_freq = drb_01z3 %in% c(1, 2, 3, 4),
    # less than once per week

    non_highrisk_drink = case_when(
      is.na(sex) ~ NA_character_,
      low_amount & low_freq        ~ "Yes",
      .default                     = "No"
    ),
    non_highrisk_drink = factor(non_highrisk_drink, levels = c("Yes", "No"))
  )


###

df |>
  select(signgu_code,non_highrisk_drink,dre_04z1) |>
  filter(dre_04z1 %in% c(1,2)) |>
  group_by(signgu_code,non_highrisk_drink) |>
  count(dre_04z1) |>
  ungroup() |>
  pivot_wider(names_from = dre_04z1, values_from = n) |>
  set_colnames(c("district","non_highrisk_drink","yes","no")) |>
  mutate(total = yes + no,
         per = yes/total)


df |>
  select(signgu_code,non_highrisk_drink,dre_04z1) |>
  filter(dre_04z1 %in% c(1,2)) |>
  ggplot()

# library(dplyr)
# library(ggplot2)
# library(broom)

# 1. Percentage of each variable per district
dist_df <- df |>
  filter(dre_04z1 %in% c(1, 2)) |>
  mutate(
    x_flag = dre_04z1 == 1,
    y_flag = non_highrisk_drink == "Yes"      # or == 1
  ) |>
  group_by(signgu_code) |>
  summarise(
    n     = n(),
    pct_x = 100 * mean(x_flag, na.rm = TRUE),
    pct_y = 100 * mean(y_flag, na.rm = TRUE),
    .groups = "drop"
  )

# 4. Plot
ggplot(dist_df, aes(pct_x, pct_y)) +
  geom_point(aes(), alpha = 0.6, color = "#0072B2") +
  geom_smooth(method = "lm", alpha = 0.2) +
  scale_size_continuous(name = "Respondents", range = c(1, 5)) +
  labs(x = "Percentage of dre_04z1 = yes (%)",
       y = "Percentage of non high-risk drinking (%)") +
  theme_bw() +
  theme(legend.position = "bottom")


# 1. Percentage of each variable per district
state_df <- df |>
  filter(dre_04z1 %in% c(1, 2)) |>
  mutate(
    x_flag = dre_04z1 == 1,
    y_flag = non_highrisk_drink == "Yes"      # or == 1
  ) |>
  group_by(CTPRVN_CODE) |>
  summarise(
    n     = n(),
    pct_x = 100 * mean(x_flag, na.rm = TRUE),
    pct_y = 100 * mean(y_flag, na.rm = TRUE),
    .groups = "drop"
  )

# 4. Plot
ggplot(state_df, aes(pct_x, pct_y)) +
  geom_point(aes(), alpha = 0.6, color = "#0072B2") +
  geom_smooth(method = "lm", alpha = 0.2) +
  # scale_size_continuous(name = "Respondents", range = c(1, 5)) +
  labs(x = "Percentage of dre_04z1 = yes (%)",
       y = "Percentage of non high-risk drinking (%)") +
  theme_bw() +
  theme(legend.position = "bottom")

## check sucessful to quit

# sma_03z2: Current smoking status
#
# 1. Smoke every day
# 2. Smoke occasionally
# 3. Used to smoke in the past, but do not smoke now
# 7. Refuse to answer
# 8. Not applicable
# 9. Don't know

# smf_01z1: Lifetime experience using tobacco products
#
# 1. Yes
# 2. No
# 7. Refuse to answer
# 9. Don't know

## smd_01z3: Smoking Cessation Plans of Current Smokers

# 1. Currently have no intention to quit smoking
# 2. Plan to quit smoking Within the next 6 months
# 3. Plan to quit smoking within the next month
# 4. Currently in the process of quitting smoking, for a duration of less than 6 months

df |>
  filter(smf_01z1 == 1 | sma_03z2 == 3) |>
  pull(smd_01z4) |>
  unique()


df |>
  filter(smf_01z1 == 1 & sma_03z2 == 3 & smd_01z4 == 4) |>
  pull(smd_01z4) |>
  unique()
