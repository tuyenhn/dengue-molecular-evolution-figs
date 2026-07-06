library(tidyverse)
library(readxl)

master_list_df <- read_excel(
  "genbank_submission/Master List GenBank and OUCRU Dengue Sequence Code.xlsx"
) %>%
  select(GenBankCode, OUCRUCode)

pipeline_d1_infotbl <- read_csv(
  "genbank_submission/subsampled_Dengue_1_infoTbl.csv"
) %>%
  select(GenBank_ID, genotype)
pipeline_d2_infotbl <- read_csv(
  "genbank_submission/subsampled_Dengue_2_infoTbl.csv"
) %>%
  select(GenBank_ID, genotype)
genotype_tbl <- bind_rows(pipeline_d1_infotbl, pipeline_d2_infotbl) %>%
  add_row(GenBank_ID = "61DX-3-307", genotype = "DENV1/I") %>%
  rename(serotype = genotype) %>%
  mutate(
    genotype = str_extract(serotype, "\\d") %>% as.numeric(),
    note = case_when(
      str_detect(serotype, "1/I") ~ "Genotype I",
      str_detect(serotype, "2/C") ~ "Genotype II",
      str_detect(serotype, "2/AI") ~ "Genotype V"
    ),
    serotype = paste0(str_extract(serotype, "DENV\\d"), "/", note)
  )

used_samples_metadata <- read_tsv("genbank_submission/test_dengue.tsv")

templated_samples_metadata <- used_samples_metadata %>%
  select(
    Accession,
    `Geographic Location`,
    `Host Name`,
    `Isolate Collection date`
  ) %>%
  rename(
    OUCRUCode = Accession,
    geo_loc_name = `Geographic Location`,
    host = `Host Name`,
    `collection-date` = `Isolate Collection date`,
  )

final_samples_metadata <- master_list_df %>%
  left_join(genotype_tbl, by = join_by("OUCRUCode" == "GenBank_ID")) %>%
  left_join(templated_samples_metadata, by = "OUCRUCode") %>%
  select(-OUCRUCode) %>%
  rename(Sequence_ID = GenBankCode) %>%
  mutate(
    `collection-date` = strptime(`collection-date`, "%d-%m-%Y") %>%
      strftime("%Y-%m-%d"),
    isolate = Sequence_ID,
    `isolation-source` = "Vietnam Southern"
  )
final_samples_metadata

final_samples_metadata %>%
  write_excel_csv("genbank_submission/renamed_dengue_metadata.csv")
