# CIF 3.2.1 ---------------------------------------------------------------


# load libraries
library(dplyr)
library(cansim)


# load CODR table from stc api
Raw_data_main <- get_cansim("13-10-0948-01", factors = FALSE)
Raw_data_breakdowns <- get_cansim("13-10-0950-01", factors = FALSE)


# Load geocodes from a CSV file
geocodes <- read.csv("geocodes.csv")


data_main <- Raw_data_main %>%
  filter(
    Characteristics == "Percentage",
    Indicators == "Used e-cigarette or vaping device, past 30 days"
  ) %>%
  select(
    Geography = GEO,
    Indicators,
    Characteristics,
    Year = REF_DATE,
    Sex,
    Value = VALUE
  ) %>%
  na.omit() %>%
  left_join(geocodes, by = "Geography") %>%
  mutate(GeoCode = as.character(GeoCode)) %>%
  relocate(GeoCode, .before = "Value")


data_breakdowns <- Raw_data_breakdowns %>%
  filter(
    Characteristics == "Percentage",
    Indicators == "Used e-cigarette or vaping device, past 30 days"
  ) %>%
  select(
    Geography = GEO,
    `Income and education`,
    Indicators,
    Characteristics,
    Year = REF_DATE,
    Value = VALUE
  ) %>%
  na.omit() %>%
  left_join(geocodes, by = "Geography") %>%
  mutate(GeoCode = as.character(GeoCode)) %>%
  relocate(GeoCode, .before = "Value")


data_prefinal <- bind_rows(data_main, data_breakdowns) %>%
  select(
    Year,
    Geography,
    `Income and education`,
    Sex,
    GeoCode,
    Value
  ) %>%
  mutate(
    `Income and education` = coalesce(`Income and education`, ""),
    Sex = coalesce(Sex, "")
  )


total <-
  data_prefinal %>%
  filter(
    Geography == "Canada (excluding territories)",
    `Income and education` == "",
    Sex == "Both sexes"
  ) %>%
  mutate(
    Geography = "",
    `Income and education` = "",
    Sex = ""
  ) %>%
  mutate_at(2:(ncol(.) - 2), ~ "")


non_total <-
  data_prefinal %>%
  filter(
    !(
      Geography == "Canada (excluding territories)" &
      Sex == "Both sexes" &
      `Income and education` == ""
    )
  )


# Add the rows together to create the final
final_data <-
  bind_rows(total, non_total)


write.csv(final_data, "data/indicator_3-2-1.csv",
          na = "", row.names = FALSE, fileEncoding = "UTF-8")
