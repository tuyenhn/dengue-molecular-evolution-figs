library(ggplot2)
library(ggtree)
library(dplyr)
library(readr)
library(patchwork)

beast_dat <- treeio::read.beast("data/fig5/MCC_combine_7")
mutation_df <- read_tsv("data/fig5/Interesting mutations.txt") %>%
  janitor::clean_names()


plot_dat <- beast_dat %>%
  as_tibble() %>%
  left_join(mutation_df, by = join_by(label == id)) %>%
  tidytree::as.treedata()

.ggtree_dat <- ggtree(plot_dat, mrsd = "2024-11-18")

interesting_mutation_seqs <- c(
  "66DX-1117|Vietnam|NA|NA|Dengue_2|2023-11-27|2023.90410958904",
  "66DX-1104|Vietnam|NA|NA|Dengue_2|2023-07-21|2023.55068493151",
  "PP269918.1|Viet_Nam|NA|NA|Dengue_2|2022-06-20|2022.46575342466"
)
interesting_mutation_mrca <- MRCA(
  .ggtree_dat,
  interesting_mutation_seqs
)

p1 <- .ggtree_dat +
  ## Tip point
  geom_tippoint(
    data = ~ .x %>% filter(!(label %in% interesting_mutation_seqs)),
    aes(color = ns5_414),
    size = 2,
    alpha = 0.8
  ) +
  geom_tippoint(
    data = ~ .x %>% filter((label %in% interesting_mutation_seqs)),
    aes(color = ns5_414),
    size = 2,
  ) +
  ## Scales and theme settings
  scale_color_discrete(
    "NS5-414 mutation",
    palette = c(palette.colors(n = 4, palette = "ggplot2")[2:4], "grey50")
  ) +
  scale_size_continuous(guide = "none") +
  scale_y_reverse() +
  theme_tree2(
    legend.position = "inside",
    legend.position.inside = c(0.15, 0.4),
    text = element_text(size = 16)
  )

p2 <- viewClade(p1, interesting_mutation_mrca)


funnel_df <- p1$data %>%
  tidytree::offspring(interesting_mutation_mrca) %>%
  group_by(Country) %>%
  summarise(ytop = min(y), ybot = max(y), xleft = max(x))
poly_df <- tibble(
  x = c(
    funnel_df$xleft + 1.9,
    2060,
    2060,
    funnel_df$xleft + 1.9
  ),
  y = c(
    funnel_df$ytop,
    0,
    funnel_df$ytop + 53,
    funnel_df$ybot
  )
)

p1_new <- p1 +
  ## Highlight clade of interest
  geom_hilight(
    extend = 2,
    node = interesting_mutation_mrca,
    to.bottom = TRUE,
    alpha = 0.5,
    fill = "lightblue"
  ) +
  ## Funnel top
  annotate(
    "polygon",
    x = poly_df$x,
    y = poly_df$y,
    alpha = 0.5,
    fill = "lightblue",
  ) +
  coord_cartesian(xlim = c(NA, 2050)) +
  theme(plot.margin = unit(c(1, 0, 1, 1), "mm"))

p2_new <- p2 +
  ## Tip point
  geom_tippoint(
    aes(color = ns5_414),
    size = 5,
    alpha = 0.8,
    show.legend = FALSE
  ) +
  theme(
    plot.background = element_rect(fill = alpha("lightblue", 0.5)),
    plot.margin = unit(c(1, 1, 1, 1), "mm")
  )

(p1_new + p2_new + guide_area()) +
  plot_layout(
    design = "
    ABB
    ABB
    AC#",
    guides = "collect"
  ) &
  theme(
    legend.title = element_text(size = 20),
    legend.text = element_text(size = 18, family = "mono", face = "bold")
  )

ggsave("fig5.png", width = 15, height = 12)
