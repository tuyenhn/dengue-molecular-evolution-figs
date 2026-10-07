library(ggplot2)
library(ggtree)
library(dplyr)
library(patchwork)
library(tidyr)
library(purrr)
library(ape)
library(stringr)

dat_d1 <- treeio::read.beast("data/supp-fig1/ML-Ber-DENV1-allgeno") %>%
  as_tibble() %>%
  mutate(
    genotype = case_match(
      genotype,
      "DENV1/I" ~ "DENV1-I",
      "DENV1/III" ~ "DENV1-III",
      "DENV1/IV" ~ "DENV1-IV"
    )
  ) %>%
  tidytree::as.treedata()
dat_d2 <- treeio::read.beast("data/supp-fig1/ML-Ber-DENV2-allgeno") %>%
  as_tibble() %>%
  mutate(
    genotype = case_match(
      genotype,
      "DENV2/AA" ~ "DENV2-III",
      "DENV2/AI" ~ "DENV2-V",
      "DENV2/AII" ~ "DENV2-IV",
      "DENV2/C" ~ "DENV2-II",
      "DENV2/S" ~ "DENV2-VI"
    )
  ) %>%
  tidytree::as.treedata()

plot_phylo <- function(tree_dat, title, clades = NULL) {
  tree_tbl <- tree_dat %>% as_tibble()

  print(table(tree_tbl$genotype))

  .clades <- tree_tbl$genotype %>% unique() %>% discard(is.na)
  if (!is.null(clades)) {
    stopifnot(any(.clades %in% clades))
    .clades <- .clades[.clades %in% clades]
  }

  .ggtree_dat <- ggtree(tree_dat)

  clade_df <- .ggtree_dat$data %>%
    filter(isTip, !is.na(genotype), genotype %in% .clades) %>%
    group_by(genotype) %>%
    summarise(
      node = MRCA(.ggtree_dat, label),
      .groups = "drop"
    ) %>%
    rename(my_geno = genotype)

  .plot_dat <- tree_tbl %>%
    mutate(
      .sample_id = str_extract(label, "([A-Z0-9]+)_.+", group = 1),
      Country_group = case_when(
        endsWith(.sample_id, "DX") ~ "This study Vietnam",
        Country == "Vietnam" ~ "Other Vietnam",
        .default = "Non-Vietnam"
      ),
      Country_group = factor(
        Country_group,
        levels = c("This study Vietnam", "Other Vietnam", "Non-Vietnam")
      )
    ) %>%
    select(-.sample_id) %>%
    tidytree::as.treedata()

  ggtree(.plot_dat) +
    geom_tree(color = "#838383") +
    geom_tippoint(aes(color = Country_group), size = 2, alpha = 0.9) +
    geom_treescale(y = -15, offset = -20, width = 0.01) +
    geom_cladelab(
      data = clade_df,
      mapping = aes(node = node, label = my_geno, size = 8),
      # size = 8,
      align = TRUE,
      extend = -2
    ) +
    scale_size_continuous(guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
    scale_color_discrete(
      "Country group",
      guide = guide_legend(
        override.aes = list(
          size = 5,
          alpha = 1
        )
      )
    ) +
    theme_tree(
      # legend.position = "inside",
      # legend.position.inside = c(0.1, 1 - 0.1),
    ) +
    ggtitle(title)
}

p_d1 <- plot_phylo(dat_d1, "(A)", c("DENV1-I", "DENV1-III", "DENV1-IV"))
p_d2 <- plot_phylo(dat_d2, "(B)", c("DENV2-V", "DENV2-II", "DENV2-III"))

(p_d1 / p_d2) +
  plot_layout(guides = "collect") &
  theme(text = element_text(size = 15))

ggsave("supp-fig1.png", height = 12, width = 10)
