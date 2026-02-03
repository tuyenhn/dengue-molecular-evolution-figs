library(ggplot2)
library(tidyverse)

source("00_utils.R")

theme_set(theme_bw())

read_skyline <- function(fpath) {
  read_tsv(fpath, skip = 1) %>%
    select(-c(time, datetime, milliseconds)) %>%
    mutate(year = year(date))
}


d1_dat <- read_skyline("data/fig3/DENV1.tsv")
d2_dat <- read_skyline("data/fig3/DENV2.tsv")
inc_dat <- read_csv("data/fig3/incident 1.csv") %>%
  group_by(Year) %>%
  tally(name = "incidence")

normalised_inc <- normalise(inc_dat$incidence, 100)
inc_dat$incidence <- normalised_inc$vec + 1

sec_ax_breaks <- c(1, 3, 10, 30, 100)
d1_dat %>%
  left_join(inc_dat, by = join_by(year == Year)) %>%
  ggplot(aes(x = date)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2) +
  geom_line(aes(y = mean)) +
  geom_line(aes(y = incidence), color = "red") +
  scale_x_date(
    "Year",
    date_breaks = "5 years",
    date_labels = "%Y"
  ) +
  scale_y_log10(
    "Effective Population Size (Ne, log-10 scale)",
    n.breaks = 6L,
    sec.axis = sec_axis(
      transform = ~.,
      name = "Reported dengue incidence in HCMC",
      breaks = sec_ax_breaks,
      labels = round(
        unnormalise(normalised_inc, new_vec = sec_ax_breaks),
        digits = -2
      )
    )
  ) +
  coord_cartesian(ylim = c(1, 160)) +
  theme(
    text = element_text(size = 16),
    axis.title.y.right = element_text(colour = "red"),
  )

ggsave("fig3.png", width = 10)
