library(ggplot2)
library(tidyverse)
library(patchwork)
library(ggh4x)

source("00_utils.R")

theme_set(theme_bw())

beast_logfile <- "data/fig3/VN_dominant_Cos_strick.log.txt"
beast_treefile <- "data/fig3/VN_dominant_Cos_strick.trees.txt"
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

inc_hcmc_dat <- read_csv("data/fig3/incident 1.csv")
inc_vnm_dat <- read_csv("data/fig3/filtered_data_WPRO_1791371956567.csv") %>%
  janitor::clean_names() %>%
  select(year, dengue_total) %>%
  group_by(year) %>%
  summarise(incidence = sum(dengue_total))

inc_plot_dat <- bind_rows(
  inc_hcmc_dat %>%
    group_by(Year) %>%
    tally(name = "incidence") %>%
    mutate(region = "HCMC"),
  inc_vnm_dat %>% rename(Year = year) %>% mutate(region = "VNM")
) %>%
  mutate(
    date = sprintf("%04d-06-15", Year) %>% as.Date(),
    year_start = as.Date(sprintf("%04d-01-01", Year)),
    year_end = as.Date(sprintf("%04d-01-01", Year + 1)),
    region = factor(
      region,
      levels = c("VNM", "HCMC"),
      labels = c("Vietnam", "Ho Chi Minh City")
    )
  ) %>%
  arrange(date)

sec_ax <- help_secondary(
  left_join(
    sky_dat,
    inc_plot_dat %>%
      group_by(Year, date) %>%
      summarise(incidence = min(incidence)),
    by = join_by(year == Year)
  ),
  primary = mean,
  secondary = incidence,
  method = "max",
  name = "Reported dengue incidence in HCMC"
)

ggplot(mapping = aes(x = date)) +
  geom_rect(
    data = filter(inc_plot_dat, region == "Vietnam"),
    mapping = aes(
      xmin = year_start,
      xmax = year_end,
      ymin = 0,
      ymax = sec_ax$proj(incidence),
      fill = region
    ),
    inherit.aes = FALSE,
    colour = "white",
    linewidth = 0.2
  ) +
  geom_rect(
    data = filter(inc_plot_dat, region == "Ho Chi Minh City"),
    mapping = aes(
      xmin = year_start + 30,
      xmax = year_end - 30,
      ymin = 0,
      ymax = sec_ax$proj(incidence),
      fill = region
    ),
    inherit.aes = FALSE,
    colour = "white",
    linewidth = 0.2
  ) +
  geom_ribbon(
    data = sky_dat,
    mapping = aes(ymin = lower, ymax = upper),
    alpha = 0.2
  ) +
  geom_line(data = sky_dat, mapping = aes(y = mean)) +
  scale_fill_discrete("Region") +
  scale_x_date(
    "Year",
    date_breaks = "1 year",
    date_labels = "%Y",
    minor_breaks = NULL
  ) +
  scale_y_continuous(
    "Effective Population Size (Ne)",
    sec.axis = sec_ax
  ) +
  labs(
    title = "DENV2-II Effective Population Size vs. Reported incidence in Vietnam"
  ) +
  theme(
    text = element_text(size = 15),
    plot.title = element_text(face = "bold", hjust = 0.5),
    # legend pos
    legend.direction = 'horizontal',
    legend.position = 'inside',
    legend.position.inside = c(0.2, 0.9)
  )


ggsave("fig3.png", width = 15, height = 8)
