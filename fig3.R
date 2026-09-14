library(ggplot2)
library(tidyverse)
library(patchwork)
library(ggh4x)

source("00_utils.R")

theme_set(theme_bw())

read_skyline <- function(fpath) {
  read_tsv(fpath, skip = 1) %>%
    select(-c(time, datetime, milliseconds)) %>%
    mutate(year = year(date))
}


d1_dat <- read_skyline("data/fig3/DENV1.tsv")
d2_dat <- read_skyline("data/fig3/DENV2.tsv")
inc_dat <- read_csv("data/fig3/incident 1.csv")

inc_plot_dat <- inc_dat %>%
  group_by(Year) %>%
  tally(name = "incidence") %>%
  mutate(date = sprintf("%04d-06-15", Year) %>% as.Date())


plot_skyline <- function(denv_dat, title, coord_y_lims = c(NA, NA)) {
  plot_dat <- left_join(denv_dat, inc_plot_dat, by = join_by(year == Year))
  sec_ax <- help_secondary(
    plot_dat,
    primary = mean,
    secondary = incidence,
    method = "max",
    name = "Reported dengue incidence in HCMC"
  )
  ggplot(mapping = aes(x = date)) +
    geom_ribbon(
      data = denv_dat,
      mapping = aes(ymin = lower, ymax = upper),
      alpha = 0.2
    ) +
    geom_line(data = denv_dat, mapping = aes(y = mean)) +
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
      limits = c(
        as.Date("1973-01-01"),
        max(max(d1_dat$date), max(d2_dat$date))
      ),
      date_breaks = "5 years",
      date_labels = "%Y"
    ) +
    scale_y_continuous(
      "Effective Population Size (Ne)",
      sec.axis = sec_ax
    ) +
    coord_cartesian(ylim = coord_y_lims) +
    ggtitle(title) +
    theme(
      text = element_text(size = 15),
      axis.title.y.right = element_text(colour = "red"),
      plot.title = element_text(face = "bold", hjust = 0.5)
    )
}

p_d1 <- plot_skyline(
  d1_dat,
  "DENV1 Effective Population Size vs. Reported incidence in Ho Chi Minh City",
  c(1, 180)
)
p_d2 <- plot_skyline(
  d2_dat,
  "DENV2 Effective Population Size vs. Reported incidence in Ho Chi Minh City",
  c(1, 460)
)

(p_d1 / p_d2) + plot_layout(axes = "collect")


ggsave("fig3.png", width = 12, height = 10)
