library(dplyr)
library(readr)
library(here)
library(glue)
library(tidyr)
library(stringr)
library(scales) ## format label_number
library(gt) ## gt table
library(ggplot2)
library(lubridate) # interval
library(arrow)
library(ggalluvial)

df_tirzepatide_included_practices <- read_parquet(
  here("data", "df_tirzepatide_practice.parquet")
)

df_tirzepatide_practice <- read_parquet(here::here(
  "data",
  "op_df_tirzepatide.parquet"
))

df_tirzepatide_included_practices |> nrow()
# 252561

df_tirzepatide_included_practices |>
  distinct(practice) |>
  nrow()
## 6322

df_tirzepatide_included_practices_sha <- df_tirzepatide_included_practices |>
  left_join(
    df_tirzepatide_practice |>
      select(practice, month, sha) |>
      summarise(sha = last(sha), .by = c(month, practice))
  )

df_tirzepatide_included_practices_sha |> nrow()
# 252561

df_tirzepatide_included_practices_sha |>
  distinct(practice) |>
  nrow()
## 6322

df_tirzepatide_included_practices_distinct <- df_tirzepatide_included_practices_sha |>
  drop_na(sha) |>
  arrange(month, practice) |>
  select(practice, sha) |>
  distinct() |>
  group_by(practice) %>%
  mutate(id = glue("sha_{row_number()}"))

df_tirzepatide_included_practices_distinct |>
  distinct(practice) |>
  nrow()
## 6145

df_tirzepatide_included_practices_sha_wide <- df_tirzepatide_included_practices_distinct |>
  pivot_wider(names_from = id, values_from = sha) |>
  full_join(
    df_tirzepatide_included_practices |>
      select(practice, icb_code) |>
      distinct()
  )


df_tirzepatide_included_practices_sha_wide |> nrow()
## 6322

df_tirzepatide_alluvial <- df_tirzepatide_included_practices_sha_wide |>
  mutate(
    across(c(sha_1, icb_code), as.character),
    across(
      c(sha_1, icb_code),
      ~ factor(.x, levels = unique(c(sha_1, icb_code)))
    )
  ) |>
  group_by(sha_1, icb_code) |>
  count() |>
  ungroup()

palette_48 <- c(
  "#000000",
  "#E69F00",
  "#56B4E9",
  "#009E73",
  "#F0E442",
  "#0072B2",
  "#D55E00",
  "#CC79A7",
  "#882255",
  "#44AA99",
  "#999933",
  "#AA4499",
  "#332288",
  "#88CCEE",
  "#DDCC77",
  "#117733",
  "#661100",
  "#6699CC",
  "#AA4466",
  "#447744",
  "#EE6677",
  "#228833",
  "#66CCEE",
  "#CCBB44",
  "#4477AA",
  "#BBBBBB",
  "#1B9E77",
  "#D95F02",
  "#7570B3",
  "#E7298A",
  "#66A61E",
  "#A6761D",
  "#1F78B4",
  "#E31A1C",
  "#6A3D9A",
  "#FF7F00",
  "#A6CEE3",
  "#B2DF8A",
  "#FB9A99",
  "#FDBF6F",
  "#CAB2D6",
  "#FFFF99",
  "#B15928",
  "#8DD3C7",
  "#BC80BD",
  "#FB8072",
  "#80B1D3",
  "#B3DE69"
)

df_tirzepatide_alluvial |>
  ggplot(
    aes(y = n, axis1 = sha_1, axis2 = icb_code)
  ) +
  geom_alluvium(aes(fill = icb_code), width = 1 / 6) +
  geom_stratum(width = 1 / 12, fill = "black", color = "grey") +
  geom_label(stat = "stratum", aes(label = after_stat(stratum))) +
  scale_fill_manual(values = palette_48)


#######

both <- df_tirzepatide_practice |>
  filter(month == end_date_qof) |>
  inner_join(df_tirzepatide_practice_qof, by = join_by(practice)) |>
  distinct(practice)


setdiff(
  df_tirzepatide_practice |>
    filter(month == end_date_qof) |>
    distinct(practice),
  both |> distinct(practice)
)

setdiff(
  df_tirzepatide_practice_qof |> distinct(practice),
  both |> distinct(practice)
)
