
# Packages ----------------------------------------------------------------

library(tidyverse)
library(hrbrthemes)
library(ggtext)
library(here)
library(showtext)

showtext_auto()
showtext_opts(dpi = 300)

# Fonts -------------------------------------------------------------------

font_add(family = "EconSans2", regular = path.expand("~/Library/Fonts/econsans-condensed-primary-subset-rg.ttf"))
font_add(family = "EconSansBd2", regular = path.expand("~/Library/Fonts/econsans-condensed-primary-subset-bd.ttf"))
# theme_ipsum_es() uses Econ Sans Condensed Light for captions and axis titles.
font_add(family = "EconSansCndLig", regular = path.expand("~/Library/Fonts/econsans-condensed-primary-subset-li.ttf"))

econsans <- "EconSans2"

# Data --------------------------------------------------------------------
# Nationwide encounters of Nicaraguans: all CBP components, Title 8 and
# Title 42, summed by month. Months with no encounters count as zero.

encounters <- read_rds(here("Data", "clean", "encounters_monthly_fy2020_fy2027.rds"))

nicaragua_monthly <- encounters %>%
  filter(citizenship == "NICARAGUA") %>%
  count(fiscal_year, month, wt = encounters, name = "migrants") %>%
  complete(
    month = seq(min(encounters$month), max(encounters$month), by = "month"),
    fill = list(migrants = 0)
  ) %>%
  mutate(fiscal_year = if_else(month(month) >= 10, year(month) + 1L, year(month)))

# The latest month in the data sets the labels. The highlighted fiscal year is
# the latest complete one; a fiscal year still in progress is labelled in grey.
latest_month <- max(encounters$month)
latest_fy    <- max(encounters$fiscal_year)
highlight_fy <- if (month(latest_month) == 9) latest_fy else latest_fy - 1L
partial_fy   <- if (month(latest_month) == 9) integer(0) else latest_fy
data_as_of   <- format(latest_month, "%B %Y")
partial_note <- if (length(partial_fy)) paste0(" FY ", partial_fy, " is fiscal year to date.") else ""

# Monthly encounters by fiscal year ---------------------------------------

nicaragua <- nicaragua_monthly %>%
  mutate(
    month = fct_relevel(
      str_to_lower(month.abb[month(month)]),
      "oct", "nov", "dec", "jan", "feb", "mar",
      "apr", "may", "jun", "jul", "aug", "sep"
    ),
    year   = as_factor(fiscal_year),
    cgroup = fiscal_year == highlight_fy
  )

# Each FY label sits above that year's peak month.
fy_labels <- nicaragua %>%
  filter(fiscal_year %in% c(highlight_fy, partial_fy)) %>%
  group_by(fiscal_year) %>%
  slice_max(migrants, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(
    label = paste("FY", fiscal_year),
    color = if_else(fiscal_year == highlight_fy, "#ca0e19", "grey")
  )

nicaragua %>%
  ggplot(
    aes(
      x = month,
      y = migrants,
      group = year,
      color = cgroup
    )
  ) +
  geom_line(
    linewidth = 1
  ) +
  geom_text(
    aes(x = month, y = migrants, label = label),
    data = fy_labels,
    vjust = -0.8,
    hjust = 0,
    size = 4.5,
    family = econsans,
    color = fy_labels$color,
    inherit.aes = FALSE
  ) +
  coord_cartesian(clip = "off", expand = FALSE) +
  scale_y_continuous(labels = scales::comma) +
  scale_color_manual(values = c("grey", "#ca0e19")) +
  labs(
    caption = "**Source**: U.S. Customs and Border Protection (CBP) · **Plot**: @rrmaximiliano",
    x = "",
    y = "Encounters",
    title = paste0("Nationwide Encounters of Nicaraguans by Month in <span style = 'color:#ca0e19;'>Fiscal Year ", highlight_fy, "</span>"),
    subtitle = paste0("Data as of ", data_as_of, ".")
  ) +
  theme_ipsum_es(base_family = econsans) +
  theme(
    plot.title = element_markdown(size = rel(2), family = "EconSansBd2"),
    plot.subtitle = element_markdown(size = rel(1.3), margin = margin(0,0,30,0), family = econsans),
    plot.caption = element_markdown(size = rel(1.2), hjust = 0, family = "EconSans2"),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_blank(),
    axis.text.x = element_text(size = rel(1.1), vjust = -1, color = "black"),
    axis.text.y = element_text(size = rel(1), color = "black", family = econsans),
    axis.title.y = element_text(size = rel(1.6), hjust = 0.5),
    axis.ticks.x = element_line(linewidth = .5, color = "black"),
    axis.ticks.length.x = unit(.25, "cm"),
    strip.text = element_text(size = rel(1.5), face = "bold", hjust = 0.5),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "none",
    plot.margin = margin(20, 40, 20, 40),
    axis.line = element_line(colour = "grey70")
  )

ggsave(
  here("Figs", "encounters.png"),
  dpi = 320,
  height = 8,
  width = 14,
  bg = "white"
)

# Clear version by true year ----------------------------------------------

nicaragua_monthly %>%
  ggplot(
    aes(
      x = month,
      y = migrants
    )
  ) +
  geom_col(
    color = "black", fill = "grey",
  ) +
  coord_cartesian(clip = "off", expand = FALSE) +
  scale_y_continuous(
    label = scales::comma,
    limits = c(0, ceiling(max(nicaragua_monthly$migrants) * 1.1 / 5000) * 5000)
  ) +
  labs(
    x = "Regular Year",
    y = "Encounters",
    title = "Nationwide Encounters of Nicaraguans by (Regular) Year",
    subtitle = paste0("Data as of ", data_as_of, "."),
    caption = "**Source**: U.S. Customs and Border Protection (CBP) · **Plot**: @rrmaximiliano",
  ) +
  theme_ipsum_es(base_family = econsans) +
  theme(
    legend.position = "none",
    plot.title    = element_markdown(size = rel(2), family = "EconSansBd2"),
    plot.subtitle = element_markdown(size = rel(1.5), margin = margin(0,0,30,0), family = econsans),
    plot.caption  = element_markdown(size = rel(1.2), hjust = 0),
    axis.line.x   = element_line(color = "black"),
    axis.line.y   = element_blank(),
    axis.text.x   = element_text(size = rel(1.1), vjust = -1, color = "black", family = econsans),
    axis.text.y   = element_text(size = rel(1), color = "black", family = econsans),
    axis.title.y  = element_text(size = rel(1.6), hjust = 0.5),
    axis.title.x  = element_text(size = rel(1.6), hjust = 1, vjust = -1),
    axis.ticks.x  = element_line(linewidth = .5, color = "black"),
    axis.ticks.length.x = unit(.25, "cm"),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.margin = margin(20, 40, 20, 40),
    axis.line   = element_line(colour = "grey70")
  )

ggsave(
  here("Figs", "regyear_encounters.png"),
  dpi = 320,
  height = 8,
  width = 14,
  bg = "white"
)


# yearly data -------------------------------------------------------------
# FY2007-2019 from the USBP apprehensions panel, FY2020 on from encounters.

all <- read_rds(here("Data", "clean", "apprehensions_2007_2020.rds")) %>%
  filter(country == "Nicaragua") %>%
  group_by(year) %>%
  summarize(
    migrants = sum(migrants, na.rm = TRUE)
  ) %>%
  filter(year != 2020)

nicaragua_2007_2021 <- nicaragua_monthly %>%
  group_by(year = fiscal_year) %>%
  summarize(
    migrants = sum(migrants, na.rm = TRUE)
  ) %>%
  mutate(year = as.numeric(year)) %>%
  bind_rows(all) %>%
  arrange(year)

nicaragua_2007_2021 %>%
  mutate(
    cgroup = ifelse(year == highlight_fy, TRUE, FALSE)
  ) %>%
  ggplot(
    aes(
      x = year,
      y = migrants,
      fill = cgroup
    )
  ) +
  geom_col(
    color = "black",
  ) +
  geom_text(
    aes(
      label = scales::comma(migrants),
      x = year,
      y = migrants
    ),
    family = econsans,
    vjust = -1,
    inherit.aes = FALSE,
    data = filter(nicaragua_2007_2021, year > latest_fy - 4)
  ) +
  coord_cartesian(clip = "off", expand = FALSE) +
  scale_y_continuous(
    label = scales::comma,
    limits = c(0, ceiling(max(nicaragua_2007_2021$migrants) * 1.15 / 5000) * 5000)
  ) +
  scale_fill_manual(values = c("#666666", "#254b84")) +
  labs(
    x = "Fiscal Year",
    y = "Encounters",
    title = "Nationwide Encounters of Nicaraguans by Year",
    subtitle = paste0("Data as of ", data_as_of, ". Fiscal year runs from October of one calendar year through September 30 of the next.", partial_note),
    caption = "**Source**: U.S. Customs and Border Protection (CBP) · **Plot**: @rrmaximiliano",
  ) +
  theme_ipsum_es(base_family = econsans) +
  theme(
    legend.position = "none",
    plot.title    = element_markdown(size = rel(2), family = "EconSansBd2"),
    plot.subtitle = element_markdown(size = rel(1.5), margin = margin(0,0,30,0), family = econsans),
    plot.caption  = element_markdown(size = rel(1.2), hjust = 0, family = econsans),
    axis.line.x   = element_line(color = "black"),
    axis.line.y   = element_blank(),
    axis.text.x   = element_text(size = rel(1.1), vjust = -1, color = "black"),
    axis.text.y   = element_text(size = rel(1), color = "black", family = econsans),
    axis.title.y  = element_text(size = rel(1.6), hjust = 0.5),
    axis.title.x  = element_text(size = rel(1.6), hjust = 1, vjust = -1),
    axis.ticks.x  = element_line(linewidth = .5, color = "black"),
    axis.ticks.length.x = unit(.25, "cm"),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.margin = margin(20, 40, 20, 40),
    axis.line   = element_line(colour = "grey70")
  )

ggsave(
  here("Figs", "encounters_yearly.png"),
  dpi = 320,
  height = 8,
  width = 14,
  bg = "white"
)
