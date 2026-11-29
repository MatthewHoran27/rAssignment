install.packages("readxl")
install.packages("ggplot2")
install.packages("dplyr")
install.packages("tidyr")
install.packages("treemapify")
install.packages("extrafont")
install.packages("OECDdata")
install.packages("stringr")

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

# Rail transport '21 - '25 Volume per Quarter
ds1RailColPlot <- ggplot(
  data = ds1Rail %>% filter(REF_AREA %in% visegrad4SortArr & FREQ == "Q" & TIME_PERIOD >= "2025-Q2"),
  mapping = aes(x = TIME_PERIOD, y = OBS_VALUE, fill = REF_AREA)) +
    geom_col() +
    #scale_fill_viridis_d(option = fill) +
    labs(
      title = "Rail transport quarterly",
      subtitle = "From Q2'25 to Q2'26",
      x = "Year",
      y = "Volume",
      fill = "Country",
      caption = "Source: OECD"
    ) +
    theme_ds1

ds1Total2025 <- ds1_yearly %>% filter(TIME_PERIOD == 2025 & TRANSPORT_MODE %in% c("COASTAL", "PIPE", "RAIL", "ROAD", "IWW"))

# TODO: FIX
ds1TotalBarPlot <- ggplot(
  data = ds1Total2025 %>% filter(REF_AREA %in% visegrad4SortArr),
  mapping = aes(x = REF_AREA, y = OBS_VALUE, fill = TRANSPORT_MODE)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Freight transport volume per transport mode in the Visegrad 4",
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
  data = ds1Rail %>% filter(FREQ == "Q" & REF_AREA %in% visegrad4SortArr),
  mapping = aes(x = "", y = OBS_VALUE, fill = Reference.area)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +
  labs(
    title = "Total freight transport volume distribution in the Visegrad Group",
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

ds1RoadTreemap <- ds1Road %>%
  group_by(REF_AREA) %>%
  summarise(OBS_VALUE = sum(OBS_VALUE, na.rm = TRUE))

# Tree plot diagram for road data per country (looks interesting, but unusable in practice)
ds1RoadTreePlot <- ggplot(
  data = ds1RoadTreemap,
  mapping = aes(area = OBS_VALUE, fill = REF_AREA, label = REF_AREA)) +
  geom_treemap() +
  geom_treemap_text(colour = "white", place = "centre") +
  theme(legend.position = "none")

ds1TotalTreeData <- ds1_complete %>% filter(FREQ == "A" & TIME_PERIOD == 2025 & TRANSPORT_MODE %in% c("COASTAL", "PIPE", "RAIL", "ROAD", "IWW") & REF_AREA %in% c(visegrad4SortArr, "IRL"))

ds1TotalTreeData <- ds1TotalTreeData %>%
  group_by(Reference.area, Transport.mode) %>%
  summarise(OBS_VALUE = sum(OBS_VALUE, na.rm = TRUE), .groups = "drop")

# Removing values so small they're basically invisible in the plot anyways
ds1TotalTreeData <- ds1TotalTreeData %>% filter(OBS_VALUE > 250)
# TODO: FIX
ds1TotalTreePlot <- ggplot(
  data = ds1TotalTreeData,
  mapping = aes(area = OBS_VALUE, fill = Reference.area, group = Reference.area, label = Transport.mode, subgroup = Reference.area)) +
    geom_treemap(colour = ds1_BG, size = 3) +
    geom_treemap_text(colour = "white", family = "HP Simplified", place = "centre", size = 12, min.size = 0, reflow = TRUE) +
    labs(
      title = "Annual freight transport in the Visegrad 4",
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

