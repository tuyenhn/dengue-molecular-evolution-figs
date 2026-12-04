library(tidyverse)
library(ggpmisc)

theme_set(theme_bw())

dat <- read_tsv("data/supp-fig1/export_data_file")

f <- y ~ x

dat %>%
  ggplot(aes(x = date, y = distance)) +
  geom_point(size = 2, color = "#819595") +
  stat_poly_line(formula = f, color = "black", se = FALSE) +
  stat_poly_eq(
    formula = f,
    output.type = "numeric",
    parse = FALSE,
    mapping = aes(
      label = after_stat(
        sprintf(
          "R\u00b2 = %.4f\nSlope (rate) = %.4e\nX-intercept (tMRCA) = %4.3f",
          r.squared,
          b_1,
          -b_0 / b_1
        )
      )
    )
  ) +
  stat_fit_glance(
    method = "lm",
    method.args = list(formula = f),
    label.y = 0.86,
    mapping = aes(
      label = after_stat(
        sprintf(
          "Residual Mean Squared = %.4e",
          sigma^2
        )
      )
    )
  ) +
  scale_x_continuous("Date") +
  scale_y_continuous("Root-to-tip divergence")

ggsave("supp-fig1.png", width = 8, height = 8)
