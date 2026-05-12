library(ggplot2)
library(ggtree)
library(dplyr)
library(readr)
library(patchwork)

# Clades of interest
.clades <- c("2II_F.2", "2II_F.1.3", "2II_F.1.1")

# Load NEXUS tree
beast_dat <- treeio::read.beast("data/fig4/MCC_combine_7")

# Load genotype metadata
geno_dat <- read_tsv("data/fig4/DENV2_Cos.txt") %>%
  select(Sequence_name, Lineages) %>%
  filter(Lineages %in% .clades) %>%
  mutate(
    Lineages = case_when(
      startsWith(Sequence_name, "PQ465587.1") ~ NA,
      .default = Lineages
    )
  )

# Generate `tidytree` data from NEXUS tree and genotype metadata
plot_dat <- beast_dat %>%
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
.ggtree_dat <- ggtree(plot_dat, mrsd = tree_mrsd)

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
    502,
    428,
    367,
    384
  ),
  my_lineages = c(
    "2II_F.2",
    "2II_F.1.3",
    "2II_F.1.1", # Central Vietnam
    "2II_F.1.1" # Southern Vietnam
  )
) %>%
  inner_join(.ggtree_dat$data, by = join_by(node))

ggtree(plot_dat, mrsd = tree_mrsd) +
  ## tMRCA vertical segments for important roots
  geom_segment(
    data = tmrca_df,
    mapping = aes(
      x = x,
      y = max(.ggtree_dat$data$y),
      yend = y,
      color = my_lineages
    ),
    linetype = "dashed",
    linewidth = 1.1
  ) +
  ggrepel::geom_label_repel(
    data = tmrca_df,
    mapping = aes(
      x = x,
      y = max(.ggtree_dat$data$y),
      label = paste0("~", round(x)),
      color = my_lineages
    ),
    direction = "x",
    nudge_y = -10,
    fontface = 2,
    hjust = 0.5,
    vjust = 0.5,
  ) +
  ## Main tree
  geom_tree(aes(color = Lineages)) +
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
  scale_color_brewer(
    guide = "none",
    type = "qual",
    palette = "Dark2",
    na.value = "black"
  ) +
  ggnewscale::new_scale_color() +
  ## Tip point
  geom_tippoint(
    aes(color = Country_region),
    size = 2,
    alpha = 0.8
  ) +
  ## Scales and theme settings
  scale_color_discrete(
    "Country region",
    palette = c(palette.colors(n = 4, palette = "ggplot2")[2:4], "grey50")
  ) +
  scale_size_continuous(guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  scale_y_reverse() +
  theme_tree2(
    legend.position = "inside",
    legend.position.inside = c(0.15, 0.4),
    text = element_text(size = 16)
  )

ggsave("fig4.png", height = 8, width = 14)
