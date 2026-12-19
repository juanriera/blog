library(readr)

df <- read_csv2("camembert.csv") # read_csv2 espera ';' y ',' decimal
write_csv(df, "camembert_us.csv")
