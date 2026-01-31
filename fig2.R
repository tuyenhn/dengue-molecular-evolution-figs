library(ggplot2)
library(ggtree)
library(dplyr)
library(patchwork)
library(tidyr)
library(purrr)
library(ape)

dat_d1 <- treeio::read.beast("data/fig2/ML-Ber-DENV1-allgeno")
dat_d2 <- treeio::read.beast("data/fig2/ML-Ber-DENV2-allgeno")

plot_phylo <- function(tree_dat, title, clades = NULL) {
  print(table(tree_dat@data$genotype))

  .clades <- tree_dat@data$genotype %>% unique() %>% discard(is.na)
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

  ggtree(tree_dat, aes(color = Country_group)) +
    geom_tree() +
    geom_tippoint(size = 2) +
    geom_treescale(y = -15, offset = -20, width = 0.01) +
    geom_cladelab(
      data = clade_df,
      mapping = aes(node = node, label = my_geno),
      align = TRUE
    ) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
    scale_color_discrete(
      "Country group",
      labels = c("Vietnam", "Non-Vietnam")
    ) +
    theme_tree(
      legend.position = "inside",
      legend.position.inside = c(0.1, 1 - 0.1)
    ) +
    ggtitle(title)
}

p_d1 <- plot_phylo(dat_d1, "(A)", c("DENV1/I", "DENV1/III", "DENV1/IV"))
p_d2 <- plot_phylo(dat_d2, "(B)")

(p_d1 / p_d2) +
  plot_layout(guides = "collect")

ggsave("temp_fig2.png", height = 12, width = 10)
