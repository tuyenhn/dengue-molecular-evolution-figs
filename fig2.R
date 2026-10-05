library(ggplot2)
library(ggtree)
library(tidyverse)
library(patchwork)

# Clades of interest
.clades <- c("2II_F.2", "2II_F.1.3", "2II_F.1.1")

# Load NEXUS tree
beast_dat <- treeio::read.beast("data/fig2/MCC_relax_simple")

# Load genotype metadata
geno_dat <- read_tsv("data/fig2/DENV2_Cos_3sd.txt") %>%
  select(Sequence_name, Lineages) %>%
  filter(Lineages %in% .clades) %>%
  mutate(
    Lineages = case_when(
      startsWith(Sequence_name, "PQ465587.1") ~ NA,
      .default = Lineages
    )
  )

# Generate `tidytree` data from NEXUS tree and genotype metadata
tidytree_dat <- beast_dat %>%
  as_tibble() %>%
  mutate(
    Country_region = factor(
      Country_region,
      levels = c(
        "Northern Vietnam",
        "Central Vietnam",
        "Southern Vietnam",
        "Non-Vietnam"
      )
    )
  ) %>%
  left_join(geno_dat, by = join_by(label == Sequence_name)) %>%
  tidytree::as.treedata()

# Generate `ggtree` data using specified MRSD
tree_mrsd <- "2024-11-18"
.ggtree_dat <- ggtree(tidytree_dat, mrsd = tree_mrsd)

# Calculate MRCA nodes for clades
clade_df <- .ggtree_dat$data %>%
  filter(isTip, !is.na(Lineages), Lineages %in% .clades) %>%
  group_by(Lineages) %>%
  summarise(
    node = MRCA(.ggtree_dat, label),
    .groups = "drop"
  )

# Calculate MRCA nodes for VN-regional subclades
subclade_df <- .ggtree_dat$data %>%
  filter(isTip, !is.na(Lineages), Lineages %in% .clades) %>%
  group_by(Lineages, Country_region) %>%
  summarise(
    node = MRCA(.ggtree_dat, label),
    .groups = "drop"
  )

tmrca_df <- tibble(
  node = c(
    # magic numbers, just test out to find your root node
    502L,
    428L,
    367L,
    384L
  ),
  vn_subclade_lineages = c(
    "2II_F.2",
    "2II_F.1.3",
    "2II_F.1.1", # Central Vietnam
    "2II_F.1.1" # Southern Vietnam
  )
)

tmrca_df2 <- tmrca_df %>%
  mutate(node = tidytree::offspring(tidytree_dat, node)) %>%
  unnest(node)


tmrca_hpd_df <- tmrca_df %>%
  left_join(
    beast_dat@data %>%
      select(node, height_0.95_HPD) %>%
      mutate(node = as.integer(node)) %>%
      rename(hpd_95 = height_0.95_HPD),
    by = "node"
  ) %>%
  unnest_wider(hpd_95, names_sep = "_") %>%
  mutate(
    hpd_95_1 = decimal_date(as.Date(tree_mrsd)) - hpd_95_1,
    hpd_95_2 = decimal_date(as.Date(tree_mrsd)) - hpd_95_2,
  ) %>%
  left_join(.ggtree_dat$data %>% select(node, y), by = "node")

clade_pal <- c("#E69F00", "#0072B2", "#009E73")
tip_pal <- c("#D55E00", "#CC79A7", "#56B4E9")

tidytree_dat %>%
  left_join(tmrca_df2, by = "node") %>%
  ggtree(mrsd = tree_mrsd) +
  ## tMRCA vertical segments for important roots
  geom_segment(
    data = inner_join(tmrca_df, .ggtree_dat$data, by = join_by(node)),
    mapping = aes(
      x = x,
      y = max(.data$y) + 50,
      yend = y,
      color = vn_subclade_lineages
    ),
    linetype = "dashed",
    linewidth = 1.1
  ) +
  ggrepel::geom_label_repel(
    data = inner_join(tmrca_df, .ggtree_dat$data, by = join_by(node)),
    mapping = aes(
      x = x,
      y = max(.data$y) + 50,
      label = paste0("~", round(x)),
      color = vn_subclade_lineages
    ),
    direction = "x",
    nudge_y = -15,
    fontface = 2,
    hjust = 0.5,
    vjust = 0.5
  ) +
  ## Main tree
  geom_tree(aes(
    # color = if_else(Country == "Vietnam", vn_subclade_lineages, NA)
  )) +
  # ## MRCA
  # geom_segment(
  #   data = tmrca_hpd_df,
  #   mapping = aes(x = hpd_95_1, xend = hpd_95_2, y = y),
  #   color = 'red',
  #   alpha = 0.6,
  #   size = 2
  # ) +
  ## Clade labelled bar
  geom_cladelab(
    data = clade_df,
    mapping = aes(
      node = node,
      label = Lineages,
      color = Lineages,
      fontface = "bold"
    ),
    align = TRUE,
    offset = -38,
    offset.text = -20
  ) +
  scale_color_manual(
    guide = "none",
    values = clade_pal
  ) +
  ggnewscale::new_scale_color() +
  ## Tip point
  geom_tippoint(
    aes(color = Country_region, size = Country_region),
    alpha = 0.9
  ) +
  ## Scales and theme settings
  scale_color_discrete(
    "Country region",
    palette = c(tip_pal, "grey50"),
    guide = guide_legend(
      override.aes = list(
        size = 5,
        alpha = 1
      )
    )
  ) +
  scale_size_manual(guide = "none", values = c(2, 2, 2, 1)) +
  scale_x_continuous(
    breaks = c(1950, 1960, 1980, 2000, 2010, 2015, 2020),
    expand = expansion(mult = c(0, 0.1))
  ) +
  scale_y_reverse() +
  theme_tree2(
    legend.position = "inside",
    legend.position.inside = c(0.2, 0.4),
    text = element_text(size = 16)
  )

ggsave("fig2.png", height = 8, width = 14)
