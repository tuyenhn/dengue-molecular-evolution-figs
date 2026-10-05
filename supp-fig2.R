library(tidyverse)
library(ggpmisc)

theme_set(theme_bw())

dat <- read_tsv("data/supp-fig2/export_data_file")

dat %>%
  ggplot(aes(x = date, y = distance)) +
  geom_point(size = 2, color = "#819595") +
  stat_poly_line(method = "lm", color = "black", se = FALSE) +
  stat_poly_eq(use_label(c("eq", "R2")))
