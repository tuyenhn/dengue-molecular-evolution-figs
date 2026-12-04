library(tidyverse)
library(ggtree)
library(treeio)
library(patchwork)

D2II_F_1_1_fpath <- "data/supp-fig2/F.1.1_aligned_name_clean_forMLtree_ver2_addcountry.fas.treefile"
D2II_F_1_3_1_fpath <- "data/supp-fig2/F.1.3.1_aligned_name_clean_forMLtree.fas_edited.treefile"
D2II_F_2_3_fpath <- "data/supp-fig2/F.2.3_aligned_name_clean_forMLtree.fas_edited.treefile"

grey_col <- "#838383"
other_label <- "Other"

# One palette shared by every panel: highlighted countries + a single grey "Other"

country_cols <- c(
  scales::brewer_pal(type = "qual", palette = "Set1")(5),
  grey_col
) %>%
  set_names(c(
    "Cambodia",
    "Indonesia",
    "Singapore",
    "Viet Nam",
    "Viet Nam - OUCRU",
    other_label
  ))

# Identical scales (same limits/breaks) in every panel -> patchwork can merge
# the three legends into one with `guides = "collect"`
country_scales <- list(
  scale_color_manual(
    values = country_cols,
    limits = names(country_cols),
    breaks = names(country_cols)
  ),
  scale_alpha_manual(
    values = rep(1.0, length(country_cols)),
    limits = names(country_cols),
    breaks = names(country_cols),
    na.value = 0.5
  ),
  scale_linewidth_manual(
    values = rep(1.2, length(country_cols)),
    limits = names(country_cols),
    breaks = names(country_cols),
    na.value = 0.5
  )
)

plot_ml_tree <- function(
  treefile_path,
  highlight_countries,
  title = NULL,
  clade_tips = NULL
) {
  tree_dat <- read.beast(treefile_path)
  tree_dat@data <- rename(tree_dat@data, any_of(c(support = "label")))

  # Keep only the clade descending from the MRCA of `clade_tips`
  if (!is.null(clade_tips)) {
    clade_mrca <- ape::getMRCA(as.phylo(tree_dat), clade_tips)
    tree_dat <- tidytree::tree_subset(
      tree_dat,
      node = clade_mrca,
      levels_back = 0,
      root_edge = FALSE
    )
  }

  tree_dat <- tree_dat %>%
    mutate(
      Country = if_else(
        Country %in% highlight_countries | is.na(Country),
        Country,
        other_label
      )
    )

  ggtree(
    tree_dat,
    aes(color = Country, alpha = Country, linewidth = Country),
    show.legend = TRUE
  ) +
    scale_y_reverse() +
    theme_tree2() +
    ggtitle(title)
}

p_f_1_1 <- plot_ml_tree(
  D2II_F_1_1_fpath,
  highlight_countries = c("Cambodia", "Viet Nam", "Viet Nam - OUCRU"),
  title = "(A) F.1.1",
  clade_tips = c("56DX-804", "OL414718.1")
)

p_f_1_3_1 <- plot_ml_tree(
  D2II_F_1_3_1_fpath,
  highlight_countries = c("Indonesia", "Viet Nam", "Viet Nam - OUCRU"),
  title = "(B) F.1.3"
)

p_f_2_3 <- plot_ml_tree(
  D2II_F_2_3_fpath,
  highlight_countries = c("Singapore", "Viet Nam", "Viet Nam - OUCRU"),
  title = "(C) F.2"
)

(p_f_1_1 | p_f_1_3_1 | p_f_2_3) +
  plot_layout(guides = "collect") +
  plot_annotation() &
  country_scales &
  theme(legend.position = "right", text = element_text(size = 16))

ggsave("supp-fig2.png", height = 8, width = 14)
