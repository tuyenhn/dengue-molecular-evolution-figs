library(ggplot2)
library(tidyverse)
library(patchwork)
library(ggh4x)

source("00_utils.R")

theme_set(theme_bw())

beast_logfile <- "data/fig3/strict_VN-run1_VN_dominant_Cos_strick.log.txt"
beast_treefile <- "data/fig3/strict_VN-run1_VN_dominant_Cos_strick.trees.txt"
sky_dat <- get.skyline(beast_logfile, beast_treefile) %>%
  {
    tibble(
      date = .$time,
      mean = .$mean,
      lower = .$lower,
      upper = .$upper
    ) %>%
      mutate(
        date = date_decimal(date, tz = "Asia/Ho_Chi_Minh"),
        year = year(date)
      )
  }

inc_dat <- read_csv("data/fig3/incident 1.csv")

inc_plot_dat <- inc_dat %>%
  group_by(Year) %>%
  tally(name = "incidence") %>%
  mutate(date = sprintf("%04d-06-15", Year) %>% as.Date())

sec_ax <- help_secondary(
  left_join(
    sky_dat,
    inc_plot_dat,
    by = join_by(year == Year)
  ),
  primary = mean,
  secondary = incidence,
  method = "max",
  name = "Reported dengue incidence in HCMC"
)

ggplot(mapping = aes(x = date)) +
  geom_ribbon(
    data = sky_dat,
    mapping = aes(ymin = lower, ymax = upper),
    alpha = 0.2
  ) +
  geom_line(data = sky_dat, mapping = aes(y = mean)) +
  geom_point(
    data = inc_plot_dat,
    mapping = aes(y = sec_ax$proj(incidence)),
    color = "red"
  ) +
  geom_line(
    data = inc_plot_dat,
    mapping = aes(y = sec_ax$proj(incidence)),
    color = "red"
  ) +
  scale_x_date(
    "Year",
    date_breaks = "5 years",
    date_labels = "%Y"
  ) +
  scale_y_continuous(
    "Effective Population Size (Ne)",
    sec.axis = sec_ax
  ) +
  labs(
    title = "DENV2 Effective Population Size vs. Reported incidence in Vietnam"
  ) +
  theme(
    text = element_text(size = 15),
    axis.title.y.right = element_text(colour = "red"),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )


ggsave("fig3.png", width = 10, height = 10)
