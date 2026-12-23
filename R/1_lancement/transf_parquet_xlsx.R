#########################################
# Extraction variable "descroptif_table #
#########################################

library(arrow)
library(openxlsx)

versionSL42 <- "26_1"

sorties <- "Z:/Automatisation portrait de territoire"

chem_fichier_parquet <- file.path(
  "P:/PSAR_SL/SL42",
  paste0("V", versionSL42),
  "data"
)

descriptif_tables <- read_parquet(
  file.path(chem_fichier_parquet, "descriptif_tables.parquet")
)

write.xlsx(
  descriptif_tables,
  file.path(sorties, "/calc/descriptif_tables.xlsx")
)
#descriptif_tables <- arrow::open_dataset(file.path(chem_fichier_parquet,"descriptif_tables.parquet")) %>%
#collect()



