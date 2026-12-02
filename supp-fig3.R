library(ggplot2)
library(ggtree)
library(tidyverse)
library(patchwork)

# Clades of interest
.clades <- c("2II_F.2", "2II_F.1.3", "2II_F.1.1")

# Load genotype metadata
geno_dat <- read_tsv("data/fig2/DENV2_Cos_3sd.txt") %>%
  select(Sequence_name, Lineages, Country, Country_region)

# Load NEXUS tree
beast_dat <- treeio::read.beast("data/fig2/MCMC_combinetree")

# Generate `tidytree` data from NEXUS tree and genotype metadata
tidytree_dat <- beast_dat %>%
  as_tibble() %>%
  mutate(Sequence_name = str_split_i(label, "\\|", 1)) %>%
  left_join(
    geno_dat,
    by = join_by("Sequence_name")
  ) %>%
  tidytree::as.treedata()

node_df <- tibble(
  node = c(
    494L, # 2II_F.2
    340L, # 2II_F.1.3
    416L # 2II_F.1.1, Southern Vietnam
  ),
  note = c(
    "Singapore",
    "Indonesia",
    "Cambodia"
  )
)

grey_col <- "#838383"
countries <- geno_dat$Country %>% unique() %>% sort()
country_cols <- c(scales::brewer_pal(type = "qual", palette = "Set3")(10)) %>%
  set_names(countries)
tree_mrsd <- "2024-11-18"

# boxes for clades (possibly) introduced from other countries
.ggtree_dat <- ggtree(tidytree_dat, mrsd = tree_mrsd)
.box_pad_x <- 0.25 # years
.box_pad_y <- 0.5 # tips (half-way to the neighbouring tip)

box_df <- node_df %>%
  mutate(
    tip = map(node, \(n) tidytree::offspring(tidytree_dat, n, type = "tips"))
  ) %>%
  unnest(tip) %>%
  inner_join(
    select(.ggtree_dat$data, tip = node, tip_x = x, tip_y = y),
    by = join_by(tip)
  ) %>%
  group_by(node, note) %>%
  summarise(
    xmax = max(tip_x),
    ymin = min(tip_y),
    ymax = max(tip_y),
    .groups = "drop"
  ) %>%
  inner_join(select(.ggtree_dat$data, node, xmin = x), by = join_by(node)) %>%
  mutate(
    xmin = xmin - .box_pad_x,
    xmax = xmax + .box_pad_x,
    ymin = ymin - .box_pad_y,
    ymax = ymax + .box_pad_y
  )

ggtree(
  tidytree_dat,
  aes(color = Country, alpha = Country, linewidth = Country),
  mrsd = tree_mrsd
) +
  ## Boxes around Vietnam clades introduced from other countries
  geom_rect(
    data = box_df,
    mapping = aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
    inherit.aes = FALSE,
    fill = NA,
    color = "#c9c9c9",
    linewidth = 0.6,
    linetype = "dashed"
  ) +
  geom_text(
    data = box_df,
    mapping = aes(
      x = xmax + 0.3,
      y = (ymin + ymax) / 2,
      label = paste0("estimated\nintroduction from\n", note)
    ),
    inherit.aes = FALSE,
    hjust = 0,
    lineheight = 0.9,
    size = 4,
    color = "#a1a1a1"
  ) +
  scale_color_manual(
    values = country_cols,
    breaks = names(country_cols)
  ) +
  scale_alpha_manual(
    values = rep(1.0, 10),
    breaks = names(country_cols),
    na.value = 0.5
  ) +
  scale_linewidth_manual(
    values = rep(1.5, 10),
    breaks = names(country_cols),
    na.value = 0.5
  ) +
  scale_x_continuous(
    breaks = c(1950, 1960, 1980, 2000, 2010, 2015, 2020),
    expand = expansion(mult = c(0, 0.12))
  ) +
  scale_y_reverse() +
  theme_tree2(
    legend.position = "inside",
    legend.position.inside = c(0.2, 0.4),
    text = element_text(size = 16)
  )

ggsave("supp-fig3.png", height = 8, width = 14)
