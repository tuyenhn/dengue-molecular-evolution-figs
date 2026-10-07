library(tidyverse)
library(readxl)
library(janitor)
library(scales)
library(ggh4x)

theme_set(theme_bw())

sero_dat <- read_excel("data/fig1/Viral Load_2008-2023_To end of 2024.xlsx") %>%
  select(YEAR, Serotype) %>%
  clean_names() %>%
  filter(!is.na(serotype), serotype > 0) %>%
  mutate(
    series = factor(
      serotype,
      levels = c("1", "2", "3", "4"),
      labels = c("DENV-1", "DENV-2", "DENV-3", "DENV-4")
    )
  ) %>%
  group_by(year, series) %>%
  tally() %>%
  ungroup() %>%
  complete(year, series, fill = list(n = 0)) %>%
  mutate(value = n / sum(n), panel = "serotype", .by = year) %>%
  select(-n)

inc_dat <- read_csv("data/fig1/incidence_full_2000_2020.csv") %>%
  mutate(year = year(date)) %>%
  filter(year > 2005) %>%
  group_by(year) %>%
  tally() %>%
  rename(value = n) %>%
  mutate(series = "incidence", panel = "incidence")

plot_dat <- sero_dat %>%
  bind_rows(inc_dat)

plot_dat %>%
  ggplot(aes(x = year, y = value, group = series, color = series)) +
  # covid lockdown period
  annotate(
    "rect",
    xmin = 2020,
    xmax = 2022,
    ymin = 0,
    ymax = 1e5,
    fill = "#f00",
    alpha = 0.3
  ) +
  annotate(
    "label",
    x = 2021,
    y = 9e4,
    label = "COVID-19\nlockdowns",
    color = "#ff4946"
  ) +
  # circ 54
  # annotate(
  #   "segment",
  #   x = 2018,
  #   y = 0,
  #   yend = 1,
  #   linetype = 2,
  #   color = "blue"
  # ) +
  # annotate(
  #   "label",
  #   x = 2018,
  #   y = 1,
  #   label = "Circular\n54/2017/TT-BYT\nin effect",
  #   color = "blue"
  # ) +
  geom_line() +
  geom_point() +
  scale_x_continuous(
    "Year",
    breaks = seq(2006, 2024),
    minor_breaks = NULL
  ) +
  scale_color_manual(
    name = "Serotype",
    values = c(
      "DENV-1" = "#F8766D",
      "DENV-2" = "#7CAE00",
      "DENV-3" = "#00BFC4",
      "DENV-4" = "#C77CFF",
      "incidence" = "#000"
    ),
    breaks = c("DENV-1", "DENV-2", "DENV-3", "DENV-4")
  ) +
  # coord_cartesian(ylim = c(0, 1)) +
  facet_wrap(
    vars(panel),
    ncol = 1,
    scales = "free_y",
    labeller = as_labeller(c(
      "incidence" = "Annual dengue incidence",
      "serotype" = "Serotype distribution (%)"
    ))
  ) +
  facetted_pos_scales(
    y = list(
      scale_y_continuous(labels = label_comma(), limits = c(0, 9e4 + 1e3)),
      scale_y_continuous(
        labels = label_percent(),
        limits = c(0, 1)
      )
    )
  ) +
  labs(
    title = "Annual reported dengue incidence (2006-2022) and\ndengue serotype distribution in Ho Chi Minh City (2006-2024)"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_blank(),
    text = element_text(size = 15)
  )

ggsave("fig1.png", height = 10, width = 13)
