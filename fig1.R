library(readxl)
library(ggplot2)
library(janitor)
library(dplyr)
library(scales)

theme_set(theme_bw())

dat <- read_excel("data/fig1/Viral Load_2008-2023_To end of 2024.xlsx") %>%
  select(YEAR, Serotype) %>%
  clean_names() %>%
  filter(!is.na(serotype), serotype > 0) %>%
  mutate(
    serotype = factor(
      serotype,
      levels = c("1", "2", "3", "4"),
      labels = c("DENV-1", "DENV-2", "DENV-3", "DENV-4")
    )
  ) %>%
  group_by(year, serotype) %>%
  tally() %>%
  mutate(pct_n = n / sum(n))

dat %>%
  ggplot(aes(x = year, y = pct_n, group = serotype, color = serotype)) +
  # covid lockdown period
  annotate(
    "rect",
    xmin = 2020,
    xmax = 2022,
    ymin = 0,
    ymax = 1.5,
    fill = "red",
    alpha = 0.3
  ) +
  annotate(
    "label",
    x = 2021,
    y = 1,
    label = "COVID-19\nlockdowns",
    color = "#ff4946"
  ) +
  # circ 54
  annotate(
    "segment",
    x = 2018,
    y = 0,
    yend = 1,
    linetype = 2,
    color = "blue"
  ) +
  annotate(
    "label",
    x = 2018,
    y = 1,
    label = "Circular\n54/2017/TT-BYT\nin effect",
    color = "blue"
  ) +
  geom_line() +
  geom_point() +
  scale_x_continuous(
    "Year",
    breaks = seq(2006, 2024),
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    "Serotype distribution (%)",
    labels = label_percent()
  ) +
  scale_color_discrete("Serotype") +
  coord_cartesian(ylim = c(0, 1)) +
  ggtitle(
    "Dengue serotype distribution (%) - Dengue group studies (2006-2024)"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    text = element_text(size = 15)
  )

ggsave("fig1.png", height = 8, width = 11)
