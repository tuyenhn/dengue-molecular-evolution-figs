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
beast_dat <- treeio::read.beast("data/fig2/MCC_relax_simple")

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
    # magic numbers, just test out to find your root node
    491L,
    420L,
    349L
  ),
  note = c(
    "Singapore",
    "Indonesia",
    "Cambodia" # Southern Vietnam
  )
)

grey_col <- "#838383"
countries <- geno_dat$Country %>% unique() %>% sort()
country_cols <- c(scales::brewer_pal(type = "qual", palette = "Set3")(10)) %>%
  set_names(countries)
tree_mrsd <- "2024-11-18"

ggtree(
  tidytree_dat,
  aes(color = Country, alpha = Country, linewidth = Country),
  mrsd = tree_mrsd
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
    expand = expansion(mult = c(0, 0.1))
  ) +
  scale_y_reverse() +
  theme_tree2(
    legend.position = "inside",
    legend.position.inside = c(0.2, 0.4),
    text = element_text(size = 16)
  )

ggsave("supp-fig3.png", height = 8, width = 14)
