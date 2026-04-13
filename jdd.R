library(readr)

# Adapte le chemin au fichier que tu as téléchargé
df_velo <- read_delim("244400404_comptages-velo-nantes-metropole (5).csv", delim = ";", escape_double = FALSE, trim_ws = TRUE)

head(df_velo)

library(usethis)
use_data(df_velo, overwrite = TRUE)

