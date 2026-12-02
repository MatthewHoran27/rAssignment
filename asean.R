install.packages("readxl")
install.packages("ggplot2")
install.packages("dplyr")
install.packages("tidyr")
install.packages("treemapify")
install.packages("extrafont")
install.packages("remotes")
font_import()
loadfonts()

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

# Dateset 4: ASEANstats - Trade in Goods (IMTS), by Mode of Transport (MoT), HS 2-digit, Category 1-digit, in US$
# https://data.aseanstats.org/trade-by-mot
ds4_raw <- read.csv("datasets/ASEAN_IMTS_A_HS2_D523092A7203440EA0ECD88EE9BAF85C.csv")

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

