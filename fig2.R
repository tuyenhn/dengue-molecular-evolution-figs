library(ggplot2)
library(ggtree)
library(tidyverse)
library(patchwork)

# Clades of interest
.clades_of_interest <- c("2II_F.2", "2II_F.1.3", "2II_F.1.1")

# Load genotype metadata
geno_dat <- read_tsv("data/fig2/DENV2_Cos_3sd.txt") %>%
  select(Sequence_name, Lineages, Country, Country_region) %>%
  mutate(
    Lineages = case_when(
      Lineages %in% .clades_of_interest ~ Lineages,
      startsWith(Lineages, "2II_A") ~ "2II_A",
      startsWith(Lineages, "2II_C") ~ "2II_C",
      startsWith(Lineages, "2II_D") ~ "2II_D",
      startsWith(Lineages, "2II_E") ~ "2II_E"
    ),
    Country_region = case_when(
      Country %in%
        c(
          "Cambodia",
          "Indonesia",
          "Malaysia",
          "Philippines",
          "Singapore",
          "Thailand"
        ) ~ "Southeast Asia",
      Country %in% c("China", "Taiwan") ~ "East Asia",
      Country %in% c("India") ~ "South Asia",
      .default = Country_region
    )
  )

.clades <- geno_dat$Lineages %>% unique()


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
  mutate(
    Country_region = factor(
      Country_region,
      levels = c(
        "Northern Vietnam",
        "Central Vietnam",
        "Southern Vietnam",
        "Southeast Asia",
        "East Asia",
        "South Asia"
      )
    )
  ) %>%
  tidytree::as.treedata()

# Generate `ggtree` data using specified MRSD
tree_mrsd <- "2024-11-17"
.ggtree_dat <- ggtree(tidytree_dat, mrsd = tree_mrsd)

.clade_bar_exclude <- c("PQ465587.1")

# Calculate MRCA nodes for clades
clade_df <- .ggtree_dat$data %>%
  filter(isTip, !is.na(Lineages), Lineages %in% .clades) %>%
  filter(!str_split_i(label, "\\|", 1) %in% .clade_bar_exclude) %>%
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
    # start with the numbers in `subclade_df`
    494L,
    340L,
    478L,
    416L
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

clade_pal <- c(rep("#838383", 4), "#E69F00", "#0072B2", "#009E73")
tip_pal <- c(
  "#D55E00",
  "#CC79A7",
  "#56B4E9",
  scales::pal_brewer(type = "qual", palette = 1)(3)
)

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
    linetype = "twodash",
    linewidth = 1.1
  ) +
  ggrepel::geom_label_repel(
    data = inner_join(tmrca_df, .ggtree_dat$data, by = join_by(node)),
    mapping = aes(
      x = x,
      y = max(.data$y) + 50,
      label = date_decimal(x) %>% strftime("%Y/%m"),
      color = vn_subclade_lineages
    ),
    direction = "x",
    nudge_y = -15,
    fontface = 2,
    hjust = 0.5,
    vjust = 0.5
  ) +
  ## Main tree
  geom_tree(color = "#838383") +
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
    aes(
      color = Country_region,
      size = I(ifelse(str_detect(Country_region, "Vietnam"), 2, 1.5))
    ),
    alpha = 0.9
  ) +
  ## Scales and theme settings
  scale_color_discrete(
    "Country region",
    palette = tip_pal,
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
