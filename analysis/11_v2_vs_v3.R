# 11_v2_vs_v3.R
# Què passa amb els miralls valorats (v2) al motor v3 (D28)? Només llegeix.
library(readr); library(dplyr); library(DBI); library(duckdb)

vals <- read_csv("analysis/valoracions/valoracions.csv", col_types = cols(.default = "c"))
con <- dbConnect(duckdb(), "data/miralls.duckdb", read_only = TRUE)
v3 <- dbGetQuery(con, "SELECT jugador_id, mirall_id, rang AS rang_v3, mirall_nom FROM miralls")
v2 <- dbGetQuery(con, "SELECT jugador_id, mirall_id FROM miralls_v2")
dbDisconnect(con, shutdown = TRUE)

cat("\n== Miralls del top 3 que canvien del v2 al v3 ==\n")
cat(round(100 * nrow(anti_join(v3, v2, by = c("jugador_id", "mirall_id"))) / nrow(v3)), "%\n")

df <- vals |>
  left_join(select(v3, -mirall_nom), by = c("jugador_id", "mirall_id")) |>
  mutate(es_mante = !is.na(rang_v3))

cat("\n== Miralls valorats que es mantenen al top 3 del v3 ==\n")
print(df |> group_by(valoracio) |>
  summarise(n = n(), es_mantenen = sum(es_mante), pct = round(100 * mean(es_mante))))

cat("\n== Dolents que desapareixen ==\n")
d <- df |> filter(valoracio == "Dolent", !es_mante)
writeLines(paste0("- ", d$nom, " -> ", d$mirall_nom))

cat("\n== Dolents que es mantenen ==\n")
d <- df |> filter(valoracio == "Dolent", es_mante)
writeLines(paste0("- ", d$nom, " -> ", d$mirall_nom))

cat("\n== Bons que desapareixen ==\n")
d <- df |> filter(valoracio == "Bo", !es_mante)
writeLines(paste0("- ", d$nom, " -> ", d$mirall_nom))

cat("\n== Miralls nous per valorar (dels 96 jugadors ja valorats) ==\n")
nous <- v3 |> filter(jugador_id %in% vals$jugador_id) |>
  anti_join(vals, by = c("jugador_id", "mirall_id"))
cat(nrow(nous), "miralls nous\n")
