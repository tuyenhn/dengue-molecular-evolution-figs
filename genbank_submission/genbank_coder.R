library(tidyverse)
library(readxl)
library(seqinr)

master_list_mat <- read_excel(
  "genbank_submission/Master List GenBank and OUCRU Dengue Sequence Code.xlsx"
) %>%
  select(GenBankCode, OUCRUCode) %>%
  column_to_rownames("OUCRUCode") %>%
  as.matrix()

# used_samples_fna <- read.fasta("genbank_submission/genomic_extra_dengue.fna")
used_samples_fna <- list_c(list(
  read.fasta(
    "genbank_submission/Upload Genbank_Cut/DENV-1.fas"
  ),
  read.fasta(
    "genbank_submission/Upload Genbank_Cut/DENV-2.fas"
  )
)) %>%
  map(\(seq) {
    stripped_name <- str_split_i(attr(seq, "name"), "\\|", 1)
    attr(seq, "name") <- stripped_name
    attr(seq, "Annot") <- paste0(">", stripped_name)
    seq
  })
names(used_samples_fna) <- map(
  names(used_samples_fna),
  ~ str_split_i(.x, "\\|", 1)
)


if (
  !all(names(used_samples_fna) %in% rownames(master_list_mat)) &&
    (length(used_samples_fna) ==
      length(used_samples_fna[rownames(master_list_mat)]))
) {
  stop("Sample name(s) not found in Excel master list")
}

renamed_samples_fna <- used_samples_fna[rownames(master_list_mat)] %>%
  map(\(seq) {
    orig_name <- attr(seq, "name")
    new_name <- master_list_mat[orig_name, ]
    attr(seq, "name") <- new_name
    attr(seq, "Annot") <- paste0(">", new_name)
    seq
  }) %>%
  set_names(map_chr(., ~ attr(.x, "name")))

renamed_samples_fna <- map(renamed_samples_fna, ~ replace(.x, .x == "-", "n"))


map(renamed_samples_fna, ~ .x[.x == "-"]) %>% unlist()


write.fasta(
  renamed_samples_fna,
  names(renamed_samples_fna),
  "genbank_submission/renamed_dengue_seq.fna"
)
