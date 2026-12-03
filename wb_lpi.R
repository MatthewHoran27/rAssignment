install.packages("readxl")
install.packages("ggplot2")
install.packages("dplyr")
install.packages("tidyr")
install.packages("treemapify")
install.packages("extrafont")
install.packages("OECDdata")
install.packages("stringr")
font_import()
loadfonts()

library(readxl)
library(ggplot2)
library(dplyr)
library(tidyr)
library(treemapify)
library(extrafont)
library(OECDdata)
library(stringr)

ds2 = read.csv("datasets/WB_LPI.csv")

# Fixing the labels in the INDICATOR_LABEL column (missing ':')
ds2 <- ds2 %>%
  mutate(
    INDICATOR_LABEL = str_replace_all(
      INDICATOR_LABEL,
      "Logistics Performance Index \\(LPI\\) Overall Score",
      "Logistics Performance Index \\(LPI\\): Overall Score"
    )
  )

#ds2_OVR23 = ds2 %>% filter(TIME_PERIOD == 2023)
ds2_OVR23 = ds2 %>% filter(TIME_PERIOD == 2023 & COMP_BREAKDOWN_1 == "WB_LPI_SC")# & COMP_BREAKDOWN_1 == "_T")
ds2_OVR23 = subset(ds2_OVR23, select = c("REF_AREA", "REF_AREA_LABEL", "INDICATOR", "INDICATOR_LABEL", "UNIT_MEASURE", "TIME_PERIOD", "OBS_VALUE", "COMP_BREAKDOWN_1", "COMP_BREAKDOWN_2"))
#ds2_OVR23 <- ds2_OVR23 %>% select(where(~ n_distinct(.x) > 1))

ds2CZEIndexBarPlot = ggplot(
  data = ds2_OVR23 %>% filter(REF_AREA == "CZE"),
  mapping = aes(x = INDICATOR, y = OBS_VALUE, fill = INDICATOR_LABEL)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = OBS_VALUE), colour = ds1_lightMain, vjust = -1) +
  scale_fill_discrete(
    labels = function(x) sub(".*: ", "", x)) +# shortens the legend labels
  labs(
    title = "Logistics performance indexes - Czechia",
    subtitle = "Time period: 2023",
    caption = "Source: World Bank",
    x = "",
    dictionary = c(
      INDICATOR_LABEL = "Indicator",
      INDICATOR = "Indicator",
      OBS_VALUE = "Value"
    )
  ) +
  theme_ds1 +
  theme(
    axis.text.x = element_blank()
  )

ds2IndexFacetBarPlot = ggplot(
  data = ds2_OVR23 %>% filter(REF_AREA %in% c("CZE", "IRL")),
  mapping = aes(x = INDICATOR, y = OBS_VALUE, fill = INDICATOR_LABEL)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = OBS_VALUE), colour = ds1_darkMain, vjust = 2, size = 4) +
  scale_fill_discrete(
    labels = function(x) sub(".*: ", "", x)) +# shortens the legend labels
  labs(
    title = "Logistics Performance Index comparison between CZE and IRL",
    subtitle = "Time period: 2023",
    caption = "Source: World Bank",
    x = "",
    dictionary = c(
      INDICATOR_LABEL = "Indicator",
      INDICATOR = "Indicator",
      OBS_VALUE = "Value"
    )
  ) +
  theme_ds1 +
  theme(
    axis.text.x = element_blank()
  ) +
  facet_grid(rows = vars(REF_AREA))

# Adding the "CONTINENT" column for grouping by continent
ds2ByContinent <- ds2 %>%
  mutate(CONTINENT = case_when(
    REF_AREA %in% europeSortArr ~ "Europe",
    REF_AREA %in% asiaSortArr ~ "Asia",
    REF_AREA %in% africaSortArr ~ "Africa",
    REF_AREA %in% northAmericaSortArr ~ "North America",
    REF_AREA %in% southAmericaSortArr ~ "South America",
    REF_AREA %in% oceaniaSortArr ~ "Oceania",
    TRUE ~ "Other"
  ))

ds2ByContinent <- ds2ByContinent %>% filter(COMP_BREAKDOWN_2 == "WB_LPI_SC" & COMP_BREAKDOWN_1 == "_T")
ds2ByContinent = subset(ds2ByContinent, select = c("REF_AREA", "REF_AREA_LABEL", "INDICATOR", "INDICATOR_LABEL", "UNIT_MEASURE", "TIME_PERIOD", "OBS_VALUE", "CONTINENT"))
# Removing empty values
#ds2ByContinent <- ds2ByContinent[!is.na(ds2ByContinent$OBS_VALUE), ]

ds2ByContinentOVRAVG23 <- ds2ByContinent %>% filter(TIME_PERIOD == 2023 & INDICATOR == "LPI_OVR")
# Grouping the values by continent, getting the AVERAGE values
ds2ByContinentOVRAVG23 <- ds2ByContinentOVRAVG23 %>%
  group_by(CONTINENT, INDICATOR, INDICATOR_LABEL, TIME_PERIOD) %>%
  summarise(OBS_VALUE = mean(OBS_VALUE, na.rm = TRUE), .groups = "drop")

# Very useful!
ds2LPIOVRByContinent23Plot <- ggplot(
  data = ds2ByContinentOVRAVG23,
  mapping = aes(x = reorder(CONTINENT, -OBS_VALUE), y = OBS_VALUE)) +
  geom_bar(stat = "identity", fill = "#cf0") +
  geom_text(aes(label = round(OBS_VALUE, 2)), colour = ds1_darkBg, vjust = 2, size = 4) +
  labs(
    title = "LPI: Overall score average - by continent",
    subtitle = "Time period: 2023",
    caption = "Source: World Bank",
    dictionary = c(
      CONTINENT = "Continent",
      `reorder(CONTINENT, -OBS_VALUE)` = "Continent",
      OBS_VALUE = "Score value"
    )
  ) +
  theme_ds1 +
  theme(
    axis.title.x = element_blank()
  )

ds2G7OVRProgressData = ds2 %>% filter(INDICATOR == "LPI_OVR" & COMP_BREAKDOWN_2 == "WB_LPI_SC" & COMP_BREAKDOWN_1 == "_T" & REF_AREA %in% g7SortArr)
ds2G7OVRProgressData <- ds2G7OVRProgressData %>% select(where(~ n_distinct(.x) > 1))

ds2G7OVRProgressLinePlot <- ggplot(
  data = ds2G7OVRProgressData,
  mapping = aes(x = TIME_PERIOD, y = OBS_VALUE, group = REF_AREA, colour = REF_AREA_LABEL)) +
  geom_line(linewidth = 1.1) +
  geom_point() +
  scale_x_continuous(breaks = unique(ds2G7OVRProgressData$TIME_PERIOD)) +
  labs(
    title = "LPI Overall score progress",
    subtitle = "Time period: 2007-2023\nReference area: G7",
    caption = "Note: Several values missing - Source: World Bank",
    dictionary = c(
      TIME_PERIOD = "Year",
      REF_AREA_LABEL = "Country",
      OBS_VALUE = "Score value"
    )
  ) +
  theme_ds1

ds2RCEP23OVRData = ds2 %>% filter(INDICATOR == "LPI_OVR" & COMP_BREAKDOWN_2 == "WB_LPI_SC" & COMP_BREAKDOWN_1 == "_T" & REF_AREA %in% aseanSortArr & TIME_PERIOD == 2023)
ds2RCEP23OVRData <- ds2RCEP23OVRData %>% select(where(~ n_distinct(.x) > 1))

ds2RCEPOVRLollipopPlot <- ggplot(
  data = ds2RCEP23OVRData, 
  mapping = aes(x = reorder(REF_AREA, OBS_VALUE), y = OBS_VALUE)) +
  geom_segment(
    aes(x = REF_AREA, xend = REF_AREA, y = 0, yend = OBS_VALUE), colour = ds1_darkMain, linewidth = 1.2) +
  geom_point(size = 10, color = ds1_darkMain, fill = "white", shape=21, stroke=1.5) +
  geom_text(aes(label = OBS_VALUE)) +
  labs(
    title = "LPI Overall score in ASEAN countries",
    subtitle = "Time period: 2023",
    caption = "Source: World Bank",
    dictionary = c(
      TIME_PERIOD = "Year",
      REF_AREA = "Country",
      OBS_VALUE = "Score value"
    )
  ) +
  theme_ds1

ds2AfricaOVRData = ds2 %>% filter(INDICATOR == "LPI_OVR" & COMP_BREAKDOWN_2 == "WB_LPI_SC" & COMP_BREAKDOWN_1 == "_T" & REF_AREA %in% africaSortArr & TIME_PERIOD == 2023)
ds2AfricaOVRData <- ds2AfricaOVRData %>% select(where(~ n_distinct(.x) > 1))

ds2AfricaOVRRowChart <- ggplot(
  data = ds2AfricaOVRData,
  mapping = aes(x = OBS_VALUE, y = reorder(REF_AREA_LABEL, -OBS_VALUE))) +
  geom_bar(stat = "identity", fill = "#00BC12", orientation = "y") +
  geom_label(aes(label = OBS_VALUE), hjust = -0.1, colour = "#00BC12", fill = ds1_darkBg, size = 3, fontface = "bold") +
  scale_x_continuous(labels = shortenLabels) +
  labs(
    title = "LPI Overall score in African countries",
    subtitle = "Time period: 2023",
    caption = "Source: World Bank",
    dictionary = c(
      `reorder(REF_AREA_LABEL, -OBS_VALUE)` = "Country",
      OBS_VALUE = "Score value"
# Attach CONTINENT directly to ds2_OVR23 (which already has valid 2023 scores)
ds2GlobalSubInd23 <- ds2_OVR23 %>%
  mutate(
    CONTINENT = case_when(
      REF_AREA %in% europeSortArr ~ "Europe",
      REF_AREA %in% asiaSortArr ~ "Asia",
      REF_AREA %in% africaSortArr ~ "Africa",
      REF_AREA %in% northAmericaSortArr ~ "North America",
      REF_AREA %in% southAmericaSortArr ~ "South America",
      REF_AREA %in% oceaniaSortArr ~ "Oceania",
      TRUE ~ "Other"
    ),
    SHORT_INDICATOR = sub(".*: ", "", INDICATOR_LABEL)
  ) %>%
  filter(
    INDICATOR != "LPI_OVR",
    CONTINENT != "Other",
    !is.na(OBS_VALUE)
  )

# Quick sanity check — should print > 0 rows
nrow(ds2GlobalSubInd23)

# Render Option 1 Boxplot
ds2GlobalLPIBoxplot <- ggplot(
  data = ds2GlobalSubInd23,
  mapping = aes(x = CONTINENT, y = OBS_VALUE, fill = CONTINENT)
) +
  geom_boxplot(alpha = 0.75, outlier.shape = NA, colour = ds1_lightMain) +
  geom_jitter(width = 0.18, alpha = 0.45, size = 1.5, colour = ds1_lightMain) +
  facet_wrap(~ SHORT_INDICATOR, ncol = 3) +
  scale_fill_manual(
    values = c(
      "Europe"        = "#00BF7D",
      "North America" = "#9590FF",
      "Oceania"       = "#00B0F6",
      "Asia"          = "#FFDD00",
      "South America" = "#D89000",
      "Africa"        = "#D680A4"
    ),
    guide = "none"
  ) +
  labs(
    title = "Global Logistics Performance distribution across sub-indicators",
    subtitle = "Time period: 2023 | Every dot represents a country",
    caption = "Source: World Bank",
    x = NULL,
    y = "LPI Score (1 - 5)",
    dictionary = c(
      CONTINENT = "Continent",
      OBS_VALUE = "Score value",
      SHORT_INDICATOR = "LPI Sub-indicator"
    )
  ) +
  theme_ds1 +
  theme(
    axis.text.x = element_blank()
  )
    axis.text.x = element_text(angle = 35, hjust = 1)
  )
