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

# Dataset 1: OECD Transport
# Note, url is more convenient, but the data is quarterly only!
#url = "https://sdmx.oecd.org/public/rest/data/OECD.ITF,DSD_ST@DF_STFREIGHT,/.Q......?startPeriod=2025-Q2&dimensionAtObservation=AllDimensions&format=csvfilewithlabels"
#ds1 <- read.csv(url)
ds1_complete = read.csv("datasets/OECD_freight_complete.csv")
ds1_yearly <- ds1_complete %>% filter(FREQ == "A")


ds1Rail <- ds1_complete %>% filter(TRANSPORT_MODE == "RAIL")
ds1Road <- ds1_complete %>% filter(TRANSPORT_MODE == "ROAD")

ds1ByContinent <- ds1_complete %>%
  mutate(CONTINENT = case_when(
    REF_AREA %in% europeSortArr ~ "Europe",
    REF_AREA %in% asiaSortArr ~ "Asia",
    REF_AREA %in% africaSortArr ~ "Africa",
    REF_AREA %in% northAmericaSortArr ~ "North America",
    REF_AREA %in% southAmericaSortArr ~ "South America",
    REF_AREA %in% oceaniaSortArr ~ "Oceania",
    TRUE ~ "Other"
  ))

# Rail transport 'Q1'24 to Q4'25 Volume per Quarter
ds1RailColPlot <- ggplot(
  data = ds1Rail %>% filter(REF_AREA %in% c(visegrad4SortArr, "NLD", "AUT") & FREQ == "Q" & TIME_PERIOD >= "2024-Q1" & TIME_PERIOD <= "2025-Q4"),
  mapping = aes(x = TIME_PERIOD, y = OBS_VALUE, fill = Reference.area)) +
    geom_col() +
    labs(
      title = "Rail transport quarterly - Area: Visegrad Group + IRL and AUT",
      subtitle = "From Q1'24 to Q4'25",
      x = "Year",
      y = "Volume",
      fill = "Country",
      caption = "Units: Millions of tons - Source: OECD"
    ) +
    theme_ds1

ds1Total2025 <- ds1_yearly %>% filter(TIME_PERIOD == 2025)

ds1TotalBarPlot <- ggplot(
  data = ds1Total2025 %>% filter(REF_AREA %in% c(visegrad4SortArr, "IRL", "AUT")),
  mapping = aes(x = REF_AREA, y = OBS_VALUE, fill = TRANSPORT_MODE)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Freight transport volume per transport mode in the Visegrad 4 (Incl. IRL and AUT)",
    subtitle = "Time period: 2025",
    fill = "Transport\nmode",
    caption = "Units: Millions of tons - Source: OECD",
    dictionary = c(
      REF_AREA = "Country/Area",
      OBS_VALUE = "Value",
      TRANSPORT_MODE = "Transport mode"
    )
  ) +
  theme_ds1

# TODO: FIX (GOOD LUCK!)
ds1TotalWafflePlot <- ggplot(
  data = ds1Total2025,
  mapping = aes(x = OBS_VALUE, y = OBS_VALUE, fill = REF_AREA)) +
    geom_tile(colour = "black", linewidth = 0.5) +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0), trans = 'reverse') 

# Pie chart with OBS_VALUE per country
# NOTE: weird artifact on the left side, no idea how to get rid of it
ds1RailPiePlot <- ggplot(
  data = ds1Rail %>% filter(FREQ == "Q" & REF_AREA %in% c(visegrad4SortArr, "SVN", "ROU")),
  mapping = aes(x = "", y = OBS_VALUE, fill = Reference.area)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  labs(
    title = "Total freight transport volume distribution in the\nVisegrad Group (Incl. SVN and ROU)",
    subtitle = "Time period: 2025",
    caption = "Units: Millions of tons - Source: OECD",
    fill = "Reference\narea",
    x = NULL,
    y = NULL
  ) +
  theme_ds1 +
  theme(
    axis.line.x = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_blank()
  )

ds1EURoadTreemapData <- ds1Road %>% filter(FREQ == "A" & TIME_PERIOD %in% c("2020", "2025") & REF_AREA %in% euSortArr)
ds1EURoadTreemapData <- ds1EURoadTreemapData %>%
  group_by(REF_AREA, TIME_PERIOD) %>%
  summarise(OBS_VALUE = sum(OBS_VALUE, na.rm = TRUE))

# Tree plot diagram for road data per country (looks interesting, but unusable in practice)
ds1EURoadTreePlot <- ggplot(
  data = ds1EURoadTreemapData,
  mapping = aes(area = OBS_VALUE, fill = REF_AREA, label = REF_AREA)) +
  geom_treemap() +
  geom_treemap_text(colour = "white", place = "centre") +
  labs(
    title = "Total freight transport volume distribution in the EU",
    subtitle = "Time period: 2025",
    caption = "Units: Millions of tons - Source: OECD"
  ) +
  theme_ds1 +
  theme(legend.position = "none")

# Tree plot diagram for road data per country (looks interesting, but unusable in practice)
ds1EURoadTreeFacetPlot <- ggplot(
  data = ds1EURoadTreemapData,
  mapping = aes(area = OBS_VALUE, fill = REF_AREA, label = REF_AREA)) +
  geom_treemap() +
  geom_treemap_text(colour = "white", place = "centre") +
  labs(
    title = "Difference between total freight transport volume distribution in the EU",
    subtitle = "Time period: 2020/2025",
    caption = "Units: Millions of tons - Source: OECD"
  ) +
  theme_ds1 +
  theme(legend.position = "none") +
  facet_grid(col = vars(TIME_PERIOD))

ds1V4TotalTreeData <- ds1_complete %>% filter(FREQ == "A" & TIME_PERIOD == 2025 & TRANSPORT_MODE %in% c("COASTAL", "PIPE", "RAIL", "ROAD", "IWW") & REF_AREA %in% c(visegrad4SortArr, "IRL"))

ds1V4TotalTreeData <- ds1V4TotalTreeData %>%
  group_by(Reference.area, Transport.mode) %>%
  summarise(OBS_VALUE = sum(OBS_VALUE, na.rm = TRUE), .groups = "drop")

# Removing values so small they're basically invisible in the plot anyways
ds1V4TotalTreeData <- ds1V4TotalTreeData %>% filter(OBS_VALUE > 250)
ds1V4TotalTreePlot <- ggplot(
  data = ds1V4TotalTreeData,
  mapping = aes(area = OBS_VALUE, fill = Reference.area, group = Reference.area, label = Transport.mode, subgroup = Reference.area)) +
    geom_treemap(colour = ds1_BG, size = 3) +
    geom_treemap_text(colour = "white", family = "HP Simplified", place = "centre", size = 12, min.size = 0, reflow = TRUE) +
    labs(
      title = "Annual freight transport in the Visegrad 4 (Inc. IRL)",
      subtitle = "Time period: 2025",
      fill = "Reference\nArea",
      caption = "Units: Millions of tons - Source: OECD"
    ) +
  theme_ds1

ds1TotalRoadV4Data <- ds1Road %>% filter(FREQ == "A" & REF_AREA %in% c(visegrad4SortArr, "IRL"))
ds1TotalRoadV4Data <- ds1TotalRoadV4Data %>%
  group_by(Reference.area, TIME_PERIOD) %>%
  summarise(OBS_VALUE = sum(OBS_VALUE, na.rm = TRUE), .groups = "drop")

ds1RoadLinePlot <- ggplot(
  data = ds1TotalRoadV4Data,
  mapping = aes(x = TIME_PERIOD, y = OBS_VALUE, group = Reference.area, colour = Reference.area)) +
  geom_line(linewidth = 1.1) +
  labs(
    title = "Progress of road freight transport in the Visegrad Group (+ IRL)",
    subtitle = "Time period: 1994-2025",
    caption = "Source: OECD",
    dictionary = c(
      Reference.area = "Country/Area",
      OBS_VALUE = "Value",
      TIME_PERIOD = "Year"
    )
  ) +
  theme_ds1 +
  theme(
    axis.text.x = element_blank()
  )
#c(visegrad4SortArr, "IRL")
ds1EUCovidDifferenceData <- ds1_complete %>% filter(FREQ == "A" & REF_AREA %in% euSortArr & TIME_PERIOD %in% c("2019", "2020"))
ds1EUCovidDifferenceData <- ds1EUCovidDifferenceData %>%
  group_by(TIME_PERIOD, Reference.area) %>%
  summarise(OBS_VALUE = sum(OBS_VALUE, na.rm = TRUE), .groups = "drop")


ds1EUCovidDifferenceData <- ds1EUCovidDifferenceData %>%
  group_by(Reference.area) %>%
  arrange(TIME_PERIOD, .by_group = TRUE) %>%
  summarise(DIFF_VALUE = last(OBS_VALUE) - first(OBS_VALUE), .groups = "drop")

#testTEMP <- data.frame(
#  Name = c("A", "B", "C", "D", "E"),
#  Value = c(-100, -50, 15, 60, 90)
#)

ds1EUCovidDifferenceBarPlot <- ggplot(
  data = ds1EUCovidDifferenceData,
  mapping = aes(x = reorder(Reference.area, DIFF_VALUE), y = DIFF_VALUE)) +
  geom_bar(stat = "identity", fill = euBlue) +
  geom_label(aes(label = round(DIFF_VALUE, 0)), fill = "white", colour = "black", vjust = 0.5, size = 3) +
  geom_hline(yintercept = 0, colour = ds1_darkMain, linewidth = 1.1) +
  labs(
    title = "Difference between total transport volume in 2019 and 2020",
    subtitle = "Reference area: European Union",
    caption = "Source: OECD",
    dictionary = c(
      DIFF_VALUE = "Difference in values"
    )
  ) +
  theme_ds1 +
  theme(
    axis.title.x = element_blank(),
    axis.text.y = element_blank()
  )

# Same plot, just for the G7 this time
ds1G7CovidDifferenceData <- ds1_complete %>% filter(FREQ == "A" & REF_AREA %in% g7NoUSASortArr & TIME_PERIOD %in% c("2019", "2020"))
ds1G7CovidDifferenceData <- ds1G7CovidDifferenceData %>%
  group_by(TIME_PERIOD, Reference.area) %>%
  summarise(OBS_VALUE = sum(OBS_VALUE, na.rm = TRUE), .groups = "drop")


ds1G7CovidDifferenceData <- ds1G7CovidDifferenceData %>%
  group_by(Reference.area) %>%
  arrange(TIME_PERIOD, .by_group = TRUE) %>%
  summarise(DIFF_VALUE = last(OBS_VALUE) - first(OBS_VALUE), .groups = "drop")

ds1G7CovidDifferenceBarPlot <- ggplot(
  data = ds1G7CovidDifferenceData,
  mapping = aes(x = reorder(Reference.area, DIFF_VALUE), y = DIFF_VALUE)) +
  geom_bar(stat = "identity", fill = "yellow") +
  geom_label(aes(label = round(DIFF_VALUE, 0)), fill = "white", colour = "black", vjust = 0.5, size = 3) +
  geom_hline(yintercept = 0, colour = ds1_darkMain, linewidth = 1.1) +
  labs(
    title = "Difference between total transport volume in 2019 and 2020",
    subtitle = "Reference area: G7 (excl. USA)",
    caption = "Includes road, rail and iww - Source: OECD",
    dictionary = c(
      DIFF_VALUE = "Difference in values"
    )
  ) +
  theme_ds1 +
  theme(
    axis.title.x = element_blank(),
    axis.text.y = element_blank()
  )

# Same plot x2, but grouped by continent this time
ds1ContinentalCovidDifferenceData <- ds1ByContinent %>% filter(FREQ == "A" & TIME_PERIOD %in% c("2019", "2020"))
ds1ContinentalCovidDifferenceData <- ds1ContinentalCovidDifferenceData %>%
  group_by(TIME_PERIOD, CONTINENT) %>%
  summarise(OBS_VALUE = sum(OBS_VALUE, na.rm = TRUE), .groups = "drop")


ds1ContinentalCovidDifferenceData <- ds1ContinentalCovidDifferenceData %>%
  group_by(CONTINENT) %>%
  arrange(TIME_PERIOD, .by_group = TRUE) %>%
  summarise(DIFF_VALUE = last(OBS_VALUE) - first(OBS_VALUE), .groups = "drop")

ds1ContinentCovidDifferenceBarPlot <- ggplot(
  data = ds1ContinentalCovidDifferenceData,
  mapping = aes(x = reorder(CONTINENT, DIFF_VALUE), y = DIFF_VALUE)) +
  geom_bar(stat = "identity", fill = "green") +
  geom_label(aes(label = round(DIFF_VALUE, 0)), fill = "white", colour = "black", vjust = 1.2, size = 3) +
  geom_hline(yintercept = 0, colour = ds1_darkMain, linewidth = 1.1) +
  labs(
    title = "Difference between total transport volume in 2019 and 2020",
    subtitle = "Reference area: G7 (excl. USA)",
    caption = "Includes road, rail and iww - Source: OECD",
    dictionary = c(
      DIFF_VALUE = "Difference in values"
    )
  ) +
  theme_ds1 +
  theme(
    axis.title.x = element_blank(),
    axis.text.y = element_blank()
  )
