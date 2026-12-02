# 09_analisi_valoracions.R
# Primera anàlisi de les valoracions dels miralls (D27).
# Només llegeix: analysis/valoracions/valoracions.csv i DuckDB en mode lectura.

library(readr)
library(dplyr)
library(tidyr)
library(DBI)
library(duckdb)

vals <- read_csv("analysis/valoracions/valoracions.csv",
                 col_types = cols(.default = "c")) |>
  mutate(
    rang  = as.integer(rang),
    punts = recode(valoracio, "Bo" = 1, "Dubtós" = 0.5, "Dolent" = 0),
    valoracio = factor(valoracio, levels = c("Bo", "Dubtós", "Dolent"))
  )

resum <- function(df, ...) {
  df |>
    group_by(...) |>
    summarise(
      n        = n(),
      bo       = mean(valoracio == "Bo"),
      dubtos   = mean(valoracio == "Dubtós"),
      dolent   = mean(valoracio == "Dolent"),
      puntuacio = mean(punts),
      .groups = "drop"
    ) |>
    mutate(across(bo:puntuacio, ~ round(100 * .x)))
}

cat("\n== Duplicats (mateixa persona, jugador i mirall) ==\n")
dup <- vals |> count(valorador, jugador_id, mirall_id) |> filter(n > 1)
cat(nrow(dup), "duplicats\n")

cat("\n== Global (%) ==\n");            print(resum(vals))
cat("\n== Per lliga del jugador (%) ==\n"); print(resum(vals, lliga))
cat("\n== Per posició al top 3 (%) ==\n");  print(resum(vals, rang))
cat("\n== Per persona (%) ==\n");       print(resum(vals, valorador))

cat("\n== Prova: el rang 1 surt millor valorat que el 3? ==\n")
print(cor.test(vals$rang, vals$punts, method = "spearman", exact = FALSE))

cat("\n== Jugadors valorats ==\n")
cat(n_distinct(vals$jugador_id), "jugadors diferents\n")

cat("\n== Acord entre valoradors (miralls valorats per tots dos) ==\n")
comuns <- vals |>
  select(valorador, jugador_id, mirall_id, valoracio) |>
  pivot_wider(names_from = valorador, values_from = valoracio) |>
  drop_na()
cat(nrow(comuns), "miralls en comú\n")
if (nrow(comuns) > 0) print(table(comuns[[3]], comuns[[4]],
                                  dnn = names(comuns)[3:4]))

cat("\n== Comentaris ==\n")
cat(sum(!is.na(vals$comentari)), "comentaris;",
    sum(!is.na(vals$comentari) & vals$valoracio == "Dolent"),
    "en miralls dolents\n")

cat("\n== Columnes de DuckDB per a la part 2 ==\n")
con <- dbConnect(duckdb(), "data/miralls.duckdb", read_only = TRUE)
for (t in c("miralls", "dimensions")) {
  cat("\n", t, ":\n", sep = "")
  print(dbGetQuery(con, paste("DESCRIBE", t))$column_name)
}
dbDisconnect(con, shutdown = TRUE)
