library(tidyverse)
library(readxl)
library(seqinr)

master_list_mat <- read_excel(
  "genbank_submission/Master List GenBank and OUCRU Dengue Sequence Code.xlsx"
) %>%
  select(GenBankCode, OUCRUCode) %>%
  column_to_rownames("OUCRUCode") %>%
  as.matrix()

used_samples_fna <- read.fasta("genbank_submission/genomic_extra_dengue.fna")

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


write.fasta(
  renamed_samples_fna,
  names(renamed_samples_fna),
  "genbank_submission/renamed_dengue_seq.fna"
)
