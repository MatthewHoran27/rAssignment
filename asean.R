install.packages("readxl")
install.packages("ggplot2")
install.packages("dplyr")
install.packages("tidyr")
install.packages("treemapify")
install.packages("extrafont")
install.packages("remotes")
font_import()
loadfonts()
extrafont::loadfonts(device = "win", quiet = TRUE)
# For the geom_waffle package
remotes::install_github("hrbrmstr/waffle")

library(readxl)
library(ggplot2)
library(dplyr)
library(tidyr)
library(treemapify)
library(extrafont)
library("waffle")
library(scales)
library(stringr)


# Dateset 4: ASEANstats - Trade in Goods (IMTS), by Mode of Transport (MoT), HS 2-digit, Category 1-digit, in US$
# https://data.aseanstats.org/trade-by-mot
ds4_raw <- read.csv("datasets/ASEAN_IMTS_A_HS2_83236392CADB4B60ADCBFBA4525C7C75.csv")

ds4 <- rename(ds4_raw, "Trade.Value.USD" = "Trade.Value..US..")
ds4 <- ds4 %>% mutate(Trade.Value.USD = round(Trade.Value.USD, 2))

ds4World <- ds4 %>% filter(Partner == " WORLD [99]")
ds4WorldExport <- ds4World %>% filter(Flow == "Export")
ds4WorldImport <- ds4World %>% filter(Flow == "Import")

ds4WaffleData <- ds4WorldExport %>% filter(Reporter != "ASEAN" & Year == 2025)
ds4WaffleData <- ds4WorldExport %>%
  group_by(Reporter) %>%
  summarise(Trade.Value.USD = sum(Trade.Value.USD, na.rm = TRUE), .groups = "drop")

ds4ExportTradeValueWafflePlot <- ggplot(
  data = ds4WaffleData %>% filter(Reporter != "ASEAN"),
  mapping = aes(fill = Reporter, values = Trade.Value.USD)) +
  geom_waffle(n_rows = 10, make_proportional = TRUE, size = 0.33, colour = "white") +
  scale_fill_manual(name = NULL,
                    values = c("#D680A4", "#D89000", "#FFDD00", "#808080", "#00BF7D", "blue", "lightblue","#9590FF", "#FF62BC", "#f80"),
                    labels = c("Brunei Darussalam", "Cambodia", "Indonesia", "Lao PDR", "Malaysia", "Myanmar", "Philippines", "Singapore", "Thailand", "Timor Leste", "Viet Nam")) +
  labs(
    title = "Freight transport export value distribution",
    subtitle = "Time period: 2025",
    caption = "Units: Millions of USD - Source: ASEANstats"
  ) +
  coord_equal() +
  theme_ds1

ds4ImportTotalData <- ds4WorldImport %>% filter(Reporter != "ASEAN" & Year == 2025)
ds4ImportTotalData <- ds4ImportTotalData %>%
  group_by(Reporter) %>%
  summarise(Trade.Value.USD = sum(Trade.Value.USD, na.rm = TRUE), .groups = "drop")

shortenLabels <- label_number(accuracy = 0.1, scale_cut = cut_short_scale())

ds4ImportRowPlot <- ggplot(
  data = ds4ImportTotalData , 
  mapping = aes(y = reorder(Reporter, -Trade.Value.USD), x = Trade.Value.USD)) +
  geom_bar(stat = "identity", fill = "#f80", orientation = "y") +
  geom_label(aes(label = shortenLabels(Trade.Value.USD)), hjust = -0.1, colour = "#f80", fill = ds1_darkBg, size = 3, fontface = "bold") +
  scale_x_continuous(labels = shortenLabels) +
  labs(
    title = "Total import trade value in ASEAN countries",
    subtitle = "Time period: 2025",
    caption = "Units: Millions of USD - Source: ASEANstats",
    dictionary = c(
      Trade.Value.USD = "Trade value",
      `reorder(Reporter, -Trade.Value.USD)` = "Country"
    )
  ) +
  theme_ds1

ds4CircularData <- ds4WorldExport %>% filter(Reporter != "ASEAN" & Year == 2025)
ds4CircularData <- ds4CircularData %>%
  group_by(Commodity, Reporter) %>%
  summarise(Trade.Value.USD = sum(Trade.Value.USD, na.rm = TRUE), .groups = "drop")


# -------------------------------------------------------------------------
# PLOT 3: Logistics & Transport Equipment Exports (HS 86-89)
# -------------------------------------------------------------------------
ds4LogisticsEquip <- ds4WorldExport %>%
  filter(Reporter != "ASEAN", Year == 2025, grepl("\\b(86|87|88|89)\\b", Commodity)) %>%
  mutate(
    Transport_Sector = case_when(
      grepl("\\b86\\b", Commodity) ~ "Rail & Containers (HS 86)",
      grepl("\\b87\\b", Commodity) ~ "Road Vehicles & Parts (HS 87)",
      grepl("\\b88\\b", Commodity) ~ "Aircraft & Aerospace (HS 88)",
      grepl("\\b89\\b", Commodity) ~ "Ships & Maritime Vessels (HS 89)"
    )
  ) %>%
  group_by(Reporter, Transport_Sector) %>%
  summarise(Trade.Value.USD = sum(Trade.Value.USD, na.rm = TRUE) / 1e6, .groups = "drop")

ds4LogisticsEquipPlot <- ggplot(
  data = ds4LogisticsEquip,
  aes(x = reorder(Reporter, Trade.Value.USD, FUN = sum), y = Trade.Value.USD, fill = Transport_Sector)
) +
  geom_col(position = "stack", width = 0.7) +
  coord_flip() +
  scale_fill_manual(
    name = "Logistics Equipment Sector",
    values = c(
      "Rail & Containers (HS 86)"        = "#808080",
      "Road Vehicles & Parts (HS 87)"    = "#00BF7D",
      "Aircraft & Aerospace (HS 88)"     = "#9590FF",
      "Ships & Maritime Vessels (HS 89)" = "#00B0F6"
    )
  ) +
  labs(
    title = "ASEAN Transport & Logistics Equipment Exports",
    subtitle = "HS Chapters 86-89 | Time period: 2025",
    x = NULL,
    y = "Export Value (Millions of USD)",
    caption = "Source: ASEANstats"
  ) +
  theme_ds1

# -------------------------------------------------------------------------
# PLOT 4: Bulk Freight vs. High-Value Air Cargo Commodities (2025)
# -------------------------------------------------------------------------
ds4LogisticsBalance <- ds4World %>%
  filter(
    Reporter != "ASEAN",
    Year == 2025,
    Flow %in% c("Export", "Import"),
    grepl("\\b(86|87|88|89)\\b", Commodity)
  ) %>%
  group_by(Reporter, Flow) %>%
  summarise(Trade.Value.USD = sum(Trade.Value.USD, na.rm = TRUE) / 1e6, .groups = "drop")

ds4LogisticsBalancePlot <- ggplot(
  data = ds4LogisticsBalance,
  aes(x = reorder(Reporter, Trade.Value.USD, FUN = sum), y = Trade.Value.USD, fill = Flow)
) +
  geom_col(position = "dodge", width = 0.7) +
  coord_flip() +
  scale_fill_manual(
    name = "Trade Flow",
    values = c("Export" = "#00BF7D", "Import" = "#D680A4")
  ) +
  labs(
    title = "ASEAN Transport Equipment Exports vs. Imports",
    subtitle = "HS Chapters 86-89 | Partner: World | 2025",
    x = NULL,
    y = "Trade Value (Millions of USD)",
    caption = "Source: ASEANstats"
  ) +
  theme_ds1

# -------------------------------------------------------------------------
# PLOT 5: Bulk Freight vs. High-Value Air Cargo Commodities (2025)
# -------------------------------------------------------------------------
ds4FreightProfile <- ds4WorldExport %>%
  filter(Reporter != "ASEAN", Year == 2025, grepl("\\b(26|27|72|30|85|90)\\b", Commodity)) %>%
  mutate(
    Freight_Profile = ifelse(
      grepl("\\b(26|27|72)\\b", Commodity),
      "Bulk Maritime/Rail Freight (Fuels, Ores, Steel)",
      "High-Value Air/Express Cargo (Electronics, Pharma, Precision)"
    )
  ) %>%
  group_by(Reporter, Freight_Profile) %>%
  summarise(Trade.Value.USD = sum(Trade.Value.USD, na.rm = TRUE) / 1e6, .groups = "drop")

ds4FreightProfilePlot <- ggplot(
  data = ds4FreightProfile,
  aes(x = Reporter, y = Freight_Profile, size = Trade.Value.USD, color = Freight_Profile)
) +
  geom_point(alpha = 0.85) +
  scale_size_continuous(range = c(3, 16), name = "Export Value (M USD)") +
  scale_color_manual(
    values = c(
      "Bulk Maritime/Rail Freight (Fuels, Ores, Steel)"              = "#D89000",
      "High-Value Air/Express Cargo (Electronics, Pharma, Precision)" = "#00B0F6"
    ),
    guide = "none"
  ) +
  labs(
    title = "Freight Cargo Profile by ASEAN Exporter",
    subtitle = "Bulk Heavy Freight vs. High-Value Express Cargo | 2025",
    x = NULL,
    y = NULL,
    caption = "Units: Millions of USD - Source: ASEANstats"
  ) +
  theme_ds1 +
  theme(axis.text.x = element_text(angle = 35, hjust = 1))
