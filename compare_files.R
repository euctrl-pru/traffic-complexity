library(conflicted)
library(tidyverse)
library(eurocontrol)
library(withr)
library(arrow)

conflicts_prefer(dplyr::filter)

withr::local_envvar(c(TZ = "UTC", ORA_SDTZ = "UTC", NLS_LANG = ".AL32UTF8"))
conn <- withr::local_db_connection(db_connection(schema = "PRU_READ"))

query <- "
SELECT TO_CHAR(t.cplx_date, 'YYYY') year,
       EXTRACT(MONTH FROM t.cplx_date) MONTH_NUM,
       TO_CHAR(t.cplx_date, 'MON') MONTH_MON,
       TO_CHAR(TRUNC(t.cplx_date), 'YYYY-MM-DD') as FLT_DATE,
       u.ansp_name ENTITY_NAME,
       'ANSP (AUA)' ENTITY_TYPE,
       'BADA_13' Bada_type,
       fl as FL,
       SUM(ft)/12 CPLX_FLIGHT_HRS,
       SUM(tx)/12 CPLX_INTER_HRS,
       SUM(txv)/12 VERTICAL_INTER_HRS,
       SUM(txh)/12 HORIZ_INTER_HRS,
       SUM(txs)/12 SPEED_INTER_HRS,
       source,
       bada_version
FROM PRU_CPLX.AUA_COMPLEXITY_3_13 t,
     prudev.V_PRU_REL_CFMU_AUA_ANSP u
WHERE cplx_date >= DATE '2018-01-01'
  AND cplx_date <  DATE '2027-01-01'
  AND t.unit_code = u.aua_code
  AND fl >= 100
  AND t.cplx_date BETWEEN u.wef AND u.till
  AND u.ANSP_ACE_CODE IS NOT NULL
GROUP BY TO_CHAR(t.cplx_date, 'YYYY'),
         EXTRACT(MONTH FROM t.cplx_date),
         TO_CHAR(t.cplx_date, 'MON'),
         TRUNC(t.cplx_date),
         u.ansp_name,
         fl,
         source,
         bada_version
ORDER BY TRUNC(t.cplx_date)
"
result <- DBI::dbGetQuery(conn, query)
arrow::write_parquet(result, "query.parquet")
head(result)

comments <- DBI::dbGetQuery(conn, "
  SELECT column_name, comments
  FROM all_col_comments
  WHERE owner = 'PRU_CPLX'
    AND table_name = 'AUA_COMPLEXITY_3_13'
  ORDER BY column_name
")
print(comments)


# Connection to table BADA = 3_13
con3.13 <- dplyr::tbl(conn, dbplyr::in_schema("PRU_CPLX", "AUA_COMPLEXITY_3_13"))

# Connection to table BADA = 3_16
con3.16 <- dplyr::tbl(conn, dbplyr::in_schema("PRU_CPLX", "AUA_COMPLEXITY_3_16_LEGACY"))

# Retrieve data from Oracle version BADA 3_13.1 and PRU 1.3
a <- con3.13 |>
  filter(
    TO_DATE("2019-01-15", "YYYY-MM-DD") <= CPLX_DATE,
    CPLX_DATE < TO_DATE("2019-01-16", "YYYY-MM-DD"),
    FL >= 100
  ) |>
  collect()
write_parquet(a, "cucu1.parquet")

# Retrieve data from Oracle BADA version 3_16 and PRU 1.3 LAA
aa <- con3.16 |>
  filter(
    TO_DATE("2019-01-15", "YYYY-MM-DD") <= CPLX_DATE,
    CPLX_DATE < TO_DATE("2019-01-16", "YYYY-MM-DD"),
    FL >= 100 ) |>
    group_by(FL) |>
    summarise(
    FT = sum(FT, na.rm = TRUE),
    FD = sum(FD, na.rm = TRUE),
    DH = sum(DH, na.rm = TRUE),
    TX = sum(TX, na.rm = TRUE),
    TXH= sum(TXH, na.rm = TRUE),
    .groups = "drop"
  ) |>
  collect()
write_parquet(aa, "cucu2.parquet")
cucu2 <- read_parquet("cucu2.parquet")

cucu2 <- cucu2 |>
  arrange(FL)

write_parquet(cucu2, "cucu2_sorted.parquet")
cucu2_sorted <- read_parquet("cucu2_sorted.parquet")

# Retrieve data from the Excel tables generated from bat files
df_csv_1.2 <- read_delim(
  "complexity_20190115_PRU1.2_BADA3.13.1.csv",
  delim = "\t"
)

# df_csv_1.2_313 <- df_csv_1.2_313 |>
#   select(FT) |>
#   collect()

# df_csv_1.2_316 <- df_csv_1.2_316 |>
#   select(FT) |>
#   collect()

df_csv_1.3 <- read_delim(
  "complexity_20190115_PRU1.3_BADA3.13.1.csv",
  delim = "\t"
)

df_csv_1.3LAA <- read_delim(
  "complexity_20190115_PRU1.3LAA_BADA3.13.1.csv",
  delim = "\t"
)

df_csv_313 <- read_delim(
  "complexity_20190115_PRU1.2_BADA3.13.1.csv",
  delim = "\t"
)

df_csv_316 <- read_delim(
  "complexity_20190115_PRU1.2_BADA3.16.csv",
  delim = "\t"
)

sum(df_csv_1.2$FD, na.rm = TRUE)- sum(df_csv_1.3$FD, na.rm = TRUE)

# csv_agg <- df_csv |>
#   group_by(FL) |>
#   summarise(
#     FT = sum(FT, na.rm = TRUE),
#     FD = sum(FD, na.rm = TRUE),
#     DH = sum(DH, na.rm = TRUE),
#     TX = sum(TX, na.rm = TRUE),
#     TXH= sum(TXH, na.rm = TRUE),
#     .groups = "drop"
#   )
# write_parquet(csv_agg, "csv_agg.parquet")

# total_FT <- df_csv |>
#   summarise(total_FT = sum(FT, na.rm = TRUE))

# Check whether two chosen tables are the same
isTRUE(all.equal(
  as.data.frame(df_csv_1.2_313),
  as.data.frame(df_csv_1.2_316),
  check.attributes = FALSE
))

# Compare values, treating NA in both tables as equal
diff_mask <- (df_csv_1.3LAA != df_csv_1.3) &
  !(is.na(df_csv_1.3LAA) & is.na(df_csv_1.3))

# Treat NA comparisons safely
diff_mask[is.na(diff_mask)] <- TRUE

# Get the row and column positions of differences
diff_positions <- which(diff_mask, arr.ind = TRUE)

# Create a readable table
differences <- data.frame(
  row = diff_positions[, "row"],
  column = names(df_csv_1.3LAA)[diff_positions[, "col"]],
  value_1.3LAA = mapply(
    function(r, c) df_csv_1.3LAA[[c]][r],
    diff_positions[, "row"], diff_positions[, "col"]
  ),
  value_1.3 = mapply(
    function(r, c) df_csv_1.3[[c]][r],
    diff_positions[, "row"], diff_positions[, "col"]
  )
)
print(differences)

ft_comparison <- df_csv_313 |>
  select(UNIT_CODE, FL, TXS) |>
  rename(TXS_313 = TXS) |>
  inner_join(
    df_csv_316 |>
      select(UNIT_CODE, FL, TXS) |>
      rename(TXS_316 = TXS),
    by = c("UNIT_CODE", "FL")
  ) |>
  mutate(
    diff_TXS = TXS_316 - TXS_313,
    abs_diff_TXS = abs(diff_TXS),
    pct_diff_TXS = if_else(
      TXS_313 != 0,
      100 * diff_TXS / TXS_313,
      NA_real_
    )
  )

View(ft_comparison)

ft_by_state <- ft_comparison |>
  group_by(UNIT_CODE) |>
  summarise(
    FLs_compared = n(),
    FLs_different = sum(abs_diff_TXS > 1e-8, na.rm = TRUE),
    total_TXS_313 = sum(TXS_313, na.rm = TRUE),
    total_TXS_316 = sum(TXS_316, na.rm = TRUE),
    difference_TXS = total_TXS_316 - total_TXS_313,
    mean_abs_difference = mean(abs_diff_TXS, na.rm = TRUE),
    max_abs_difference = max(abs_diff_TXS, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    pct_difference = if_else(
      total_TXS_313 != 0,
      100 * difference_TXS / total_TXS_313,
      NA_real_
    )
  ) |>
  arrange(desc(abs(difference_TXS)))

sum(ft_by_state$difference_FD != 0, na.rm = TRUE)
sum(ft_comparison$diff_FD != 0, na.rm = TRUE)
View(ft_by_state)

ft_by_state <- ft_by_state |>
  arrange(difference_FT)
write.csv(ft_by_state, "ft_by_state_1.2_vs_1.3.csv", row.names = FALSE)

ft_by_state |>
  summarise(
    states_with_FL_differences =
      sum(FLs_different > 0)
  )

states_cancelling <- ft_by_state |>
  filter(
    FLs_different > 0,
    abs(difference_FD) <= 1e-8
  ) |>
  select(
    UNIT_CODE
  )

print(states_cancelling, n = Inf)


















bbb1 <- a |>
  filter(
    TO_DATE("2019-01-15", "YYYY-MM-DD") <= CPLX_DATE,
    CPLX_DATE < TO_DATE("2019-01-16", "YYYY-MM-DD"),
    FL >= 100
  ) |>
  collect() |>
  group_by(FL) |>
  summarise(
    FT = sum(FT, na.rm = TRUE),
    FD = sum(FD, na.rm = TRUE),
    .groups = "drop"
  )

write_parquet(bbb5, "cucu4.parquet")
write_parquet(bbb1, "cucu3.parquet")

# Aggregate FT by flight level in case there are multiple records per FL
aaa_summary <- aaa|>
  group_by(FL) |>
  summarise(FT_13 = sum(FT, na.rm = TRUE), .groups = "drop")

bbb_summary <- bbb |>
  group_by(FL) |>
  summarise(FT_16 = sum(FT, na.rm = TRUE), .groups = "drop")

# Match the two datasets by flight level
comparison <- inner_join(df_csv, cucu2, by = "FL")

# Fit linear model: FT_16 = intercept + slope * FT_13
model <- lm(FT_16 ~ FT_13, data = comparison)

# Print model results
summary(model)
coef(model)

# Plot the relationship and fitted regression line
ggplot(comparison, aes(x = FT_13, y = FT_16)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = paste("FT relationship between versions for"),
    subtitle = "1 January 2018",
    x = "FT in AUA_COMPLEXITY_3_13",
    y = "FT in AUA_COMPLEXITY_3_16_LEGACY"
  ) +
  theme_minimal(base_size = 15)

comparison <- comparison |>
  mutate(
    FT_16_predicted = predict(model, df_csv_1.3data = comparison),
    residual = FT_16 - FT_16_predicted
  )

# Residuals by flight level
comparison <- comparison |>
  mutate(
    FT_16_predicted = predict(model, df_csv_1.3data = comparison),
    residual = FT_16 - FT_16_predicted
  )
ggplot(comparison, aes(x = FL, y = residual)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(size = 3) +
  labs(
    title = "Regression residuals by flight level",
    x = "Flight Level (FL)",
    y = "Observed FT_16 - Predicted FT_16"
  ) +
  theme_minimal(base_size = 15)

# Move from “why are the two datasets different?” to “what do these differences mean for the results we intend to publish?”

df_legacy <- read_parquet("cplx_raw_13.parquet") # the data from the portal with flight levels

df_new <- read_parquet("cplx_raw.parquet")       # the data that they want to publish in the portal

df_new_2018 <- df_new |>
  filter(lubridate::year(as.Date(FLT_DATE)) == 2018)

df_new_2026 <- df_new |>
  filter(lubridate::year(as.Date(FLT_DATE)) == 2026)

df_new_2019 <- df_new |>
  filter(lubridate::year(as.Date(FLT_DATE)) == 2019)

df_legacy_2018 <- df_legacy |>
  filter(lubridate::year(as.Date(FLT_DATE)) == 2018)

df_legacy_2019 <- df_legacy |>
  filter(lubridate::year(as.Date(FLT_DATE)) == 2019)

df_new_2018_aggregated <- df_new_2018 |>
  group_by(ENTITY_NAME) |>
  summarise(
    across(
      c(
        CPLX_FLIGHT_HRS,
        CPLX_INTER_HRS,
        VERTICAL_INTER_HRS,
        HORIZ_INTER_HRS,
        SPEED_INTER_HRS
      ),
      ~ sum(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )

df_new_2018_aggregated <- df_new_2018_aggregated |>
  mutate(
    `Adj. Density` = CPLX_INTER_HRS / CPLX_FLIGHT_HRS * 60,

    `Structural index` = (
      VERTICAL_INTER_HRS +
      HORIZ_INTER_HRS +
      SPEED_INTER_HRS
    ) / CPLX_INTER_HRS,

    Complexity = `Adj. Density` * `Structural index`
  )

df_new_2019_aggregated <- df_new_2019 |>
  group_by(ENTITY_NAME) |>
  summarise(
    across(
      c(
        CPLX_FLIGHT_HRS,
        CPLX_INTER_HRS,
        VERTICAL_INTER_HRS,
        HORIZ_INTER_HRS,
        SPEED_INTER_HRS
      ),
      ~ sum(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )

df_new_2019_aggregated <- df_new_2019_aggregated |>
  mutate(
    `Adj. Density` = CPLX_INTER_HRS / CPLX_FLIGHT_HRS * 60,

    `Structural index` = (
      VERTICAL_INTER_HRS +
      HORIZ_INTER_HRS +
      SPEED_INTER_HRS
    ) / CPLX_INTER_HRS,

    Complexity = `Adj. Density` * `Structural index`
  )

df_legacy_2018_aggregated <- df_legacy_2018 |>
  group_by(ENTITY_NAME) |>
  summarise(
    across(
      c(
        CPLX_FLIGHT_HRS,
        CPLX_INTER_HRS,
        VERTICAL_INTER_HRS,
        HORIZ_INTER_HRS,
        SPEED_INTER_HRS
      ),
      ~ sum(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )

df_legacy_2018_aggregated <- df_legacy_2018_aggregated |>
  mutate(
    `Adj. Density` = CPLX_INTER_HRS / CPLX_FLIGHT_HRS * 60,

    `Structural index` = (
      VERTICAL_INTER_HRS +
      HORIZ_INTER_HRS +
      SPEED_INTER_HRS
    ) / CPLX_INTER_HRS,

    Complexity = `Adj. Density` * `Structural index`
  )

df_legacy_2019_aggregated <- df_legacy_2019 |>
  group_by(ENTITY_NAME) |>
  summarise(
    across(
      c(
        CPLX_FLIGHT_HRS,
        CPLX_INTER_HRS,
        VERTICAL_INTER_HRS,
        HORIZ_INTER_HRS,
        SPEED_INTER_HRS
      ),
      ~ sum(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )

df_legacy_2019_aggregated <- df_legacy_2019_aggregated |>
  mutate(
    `Adj. Density` = CPLX_INTER_HRS / CPLX_FLIGHT_HRS * 60,

    `Structural index` = (
      VERTICAL_INTER_HRS +
      HORIZ_INTER_HRS +
      SPEED_INTER_HRS
    ) / CPLX_INTER_HRS,

    Complexity = `Adj. Density` * `Structural index`
  )


ggplot(df_new_2018_aggregated,
       aes(x = reorder(ENTITY_NAME, Complexity),
           y = Complexity)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Complexity by State (2018)",
    x = "State",
    y = "Complexity"
  ) +
  theme_minimal()


# Combine the two tables
df_combined <- bind_rows(
  df_new_2018_aggregated |> mutate(Source = "New"),
  df_legacy_2018_aggregated   |> mutate(Source = "Legacy (portal)")
)

# Plot both tables
ggplot(df_combined,
       aes(x = reorder(ENTITY_NAME, Complexity),
           y = Complexity,
           fill = Source)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = "Complexity by State (2018)",
    x = "State",
    y = "Complexity",
    fill = "Dataset"
  ) +
  theme_minimal()

# Plot both tables
ggplot(df_combined,
       aes(x = reorder(ENTITY_NAME, `Adj. Density`),
           y = `Adj. Density`,
           fill = Source)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = "Adjusted density by State (2018)",
    x = "State",
    y = "Adjusted density",
    fill = "Dataset"
  ) +
  theme_minimal()

# Plot both tables
ggplot(df_combined,
       aes(x = reorder(ENTITY_NAME, `Structural index`),
           y = `Structural index`,
           fill = Source)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = "Structural Index by State (2018)",
    x = "State",
    y = "Structural Index",
    fill = "Dataset"
  ) +
  theme_minimal()



df_legacy_2019_aggregated_FL <- df_legacy_2019 |>
  group_by(ENTITY_NAME, FL) |>
  summarise(
    across(
      c(
        CPLX_FLIGHT_HRS,
        CPLX_INTER_HRS,
        VERTICAL_INTER_HRS,
        HORIZ_INTER_HRS,
        SPEED_INTER_HRS
      ),
      ~ sum(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )

df_legacy_2019_aggregated_FL <- df_legacy_2019_aggregated_FL |>
  mutate(
    `Adj. Density` = CPLX_INTER_HRS / CPLX_FLIGHT_HRS * 60,

    `Structural index` = (
      VERTICAL_INTER_HRS +
      HORIZ_INTER_HRS +
      SPEED_INTER_HRS
    ) / CPLX_INTER_HRS,

    Complexity = `Adj. Density` * `Structural index`
  )

selected_entity <- "ANS CR"  # Replace with your entity name

df_legacy_2019_aggregated_FL |>
  filter(ENTITY_NAME == selected_entity) |>
  ggplot(aes(x = factor(FL), y = Complexity)) +
  geom_col() +
  labs(
    title = paste("Flight Complexity Hours -", selected_entity),
    x = "Flight Level",
    y = "Complexity Flight Hours"
  ) +
  theme_minimal()


df_new_2026_aggregated_FL <- df_new_2026 |>
  group_by(ENTITY_NAME, FL) |>
  summarise(
    across(
      c(
        CPLX_FLIGHT_HRS,
        CPLX_INTER_HRS,
        VERTICAL_INTER_HRS,
        HORIZ_INTER_HRS,
        SPEED_INTER_HRS
      ),
      ~ sum(.x, na.rm = TRUE)
    ),
    .groups = "drop"
  )

df_new_2026_aggregated_FL <- df_new_2026_aggregated_FL |>
  mutate(
    `Adj. Density` = CPLX_INTER_HRS / CPLX_FLIGHT_HRS * 60,

    `Structural index` = (
      VERTICAL_INTER_HRS +
      HORIZ_INTER_HRS +
      SPEED_INTER_HRS
    ) / CPLX_INTER_HRS,

    Complexity = `Adj. Density` * `Structural index`
  )

selected_entity <- "LGS"  # Replace with your entity name

df_new_2026_aggregated_FL |>
  filter(ENTITY_NAME == selected_entity) |>
  ggplot(aes(x = factor(FL), y = Complexity)) +
  geom_col() +
  labs(
    title = paste("Flight Complexity Hours -", selected_entity),
    x = "Flight Level",
    y = "Complexity Flight Hours"
  ) +
  theme_minimal()

df_legacy_2019_aggregated_FL |>
  filter(ENTITY_NAME == selected_entity) |>
  ggplot(aes(x = factor(FL), y = Complexity)) +
  geom_col() +
  labs(
    title = paste("Flight Complexity Hours -", selected_entity),
    x = "Flight Level",
    y = "Complexity Flight Hours"
  ) +
  theme_minimal()



df_combined1 <- bind_rows(
  df_legacy_2019_aggregated_FL |> mutate(Source = "2019"),
  df_new_2026_aggregated_FL |> mutate(Source = "2026")
)

ggplot(df_combined1,
       aes(
         x = VERTICAL_INTER_HRS,
         y = factor(FL),
         fill = Source
       )) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = paste0("Complexity comparison per flight level for ", selected_entity),
    x = "Complexity",
    y = "Flight level",
    fill = "Dataset"
  ) +
  theme_minimal()