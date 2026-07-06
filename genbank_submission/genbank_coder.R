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
cut_d1_samples_fna <- read.fasta(
  "genbank_submission/Upload Genbank_Cut/DENV-1.fas"
)
cut_d2_samples_fna <- read.fasta(
  "genbank_submission/Upload Genbank_Cut/DENV-1.fas"
)

used_samples_fna <- list_c(list(cut_d1_samples_fna, cut_d2_samples_fna))
names(used_samples_fna) <- map(
  names(used_samples_fna),
  ~ str_split_i(.x, "\\|", 1)
)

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
