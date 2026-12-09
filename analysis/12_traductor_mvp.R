# analysis/12_traductor_mvp.R
# PT4 · Traductor MVP ACB <-> Euroliga, temporada 2025-26 (D29, D30)
# Mostra aparellada: jugadors que juguen totes dues competicions i superen el llindar.
# Per a cada estadística i direcció es comparen tres maneres de traduir, amb validació
# deixant fora un jugador cada vegada (LOO):
#   - zero: no canvia res (referència)
#   - factor: multiplica per mitjana destí / mitjana origen (percentatges: suma la diferència)
#   - regressio: recta destí = a + b · origen (recull la regressió a la mitjana)
# L'interval surt dels errors LOO (percentils 10 i 90: interval del 80%).
# Només llegeix.

library(DBI)
library(dplyr)
library(tidyr)
library(purrr)

con <- dbConnect(duckdb::duckdb(), "data/miralls.duckdb", read_only = TRUE)
p100    <- dbGetQuery(con, "SELECT * FROM per100")
vz      <- dbGetQuery(con, "SELECT jugador_id, t2_pct_eb, t3_pct_eb, tl_pct_eb FROM variables_z")
parells <- dbGetQuery(con, "SELECT acb_id, eur_id, nom_acb FROM parells")
dbDisconnect(con, shutdown = TRUE)

stats <- tibble::tribble(
  ~stat,           ~tipus,
  "punts_100",     "taxa",
  "reb_100",       "taxa",
  "assist_100",    "taxa",
  "robatoris_100", "taxa",
  "taps_100",      "taxa",
  "perdues_100",   "taxa",
  "faltes_100",    "taxa",
  "t3_int_100",    "taxa",
  "t2_pct_eb",     "pct",
  "t3_pct_eb",     "pct",
  "tl_pct_eb",     "pct")

jug <- p100 |>
  mutate(reb_100 = reb_of_100 + reb_def_100, min_partit = minuts / partits) |>
  left_join(vz, by = "jugador_id") |>
  filter(supera_llindar) |>
  select(jugador_id, nom, lliga, min_partit, all_of(stats$stat))

# --- 1. Mostra aparellada (format llarg: una fila per jugador i estadística) ---
amb_sufix <- function(df, s) rename_with(select(df, jugador_id, all_of(stats$stat)),
                                         ~ paste0(.x, s), -jugador_id)
mostra <- parells |>
  inner_join(amb_sufix(jug, "_ACB"), by = c("acb_id" = "jugador_id")) |>
  inner_join(amb_sufix(jug, "_EUR"), by = c("eur_id" = "jugador_id"))
cat("\n== Mostra aparellada:", nrow(mostra), "jugadors ==\n")

llarg <- mostra |>
  pivot_longer(-c(acb_id, eur_id, nom_acb),
               names_to = c("stat", ".value"), names_pattern = "(.*)_(ACB|EUR)$") |>
  left_join(stats, by = "stat")

# --- 2. Mètodes i validació LOO ---
prediu <- function(metode, x, y, x_nou, tipus) {
  switch(metode,
    zero      = x_nou,
    factor    = if (tipus == "pct") x_nou + mean(y - x) else x_nou * mean(y) / mean(x),
    regressio = { b <- coef(lm(y ~ x)); unname(b[1] + b[2] * x_nou) })
}
avalua <- function(x, y, tipus) {
  map_dfr(c("zero", "factor", "regressio"), function(m) {
    err <- map_dbl(seq_along(x), ~ y[.x] - prediu(m, x[-.x], y[-.x], x[.x], tipus))
    tibble(metode = m, rmse = sqrt(mean(err^2)),
           q10 = unname(quantile(err, 0.1)), q90 = unname(quantile(err, 0.9)))
  })
}

res <- llarg |>
  group_by(stat, tipus) |>
  group_modify(function(d, k) bind_rows(
    avalua(d$ACB, d$EUR, k$tipus) |> mutate(direccio = "ACB -> Euroliga",
                                                         mitj_origen = mean(d$ACB), mitj_desti = mean(d$EUR)),
    avalua(d$EUR, d$ACB, k$tipus) |> mutate(direccio = "Euroliga -> ACB",
                                           mitj_origen = mean(d$EUR), mitj_desti = mean(d$ACB)))) |>
  ungroup()

taula <- res |>
  select(stat, direccio, mitj_origen, mitj_desti, metode, rmse) |>
  pivot_wider(names_from = metode, values_from = rmse, names_prefix = "rmse_") |>
  mutate(millor = c("zero", "factor", "regressio")[
           max.col(-cbind(rmse_zero, rmse_factor, rmse_regressio), ties.method = "first")],
         across(where(is.double), ~ round(.x, 2))) |>
  arrange(direccio, stat)

cat("\n== Error de predicció (RMSE, validació LOO) per mètode ==\n")
cat("(mitjanes: valor mitjà de la mostra a la lliga d'origen i a la de destí)\n")
print(as.data.frame(taula))

# --- 3. Exemple: traduir jugadors de l'ACB que no juguen l'Euroliga ---
# Mètode triat per estadística = el de menys error LOO en direcció ACB -> Euroliga
tria <- taula |> filter(direccio == "ACB -> Euroliga") |> select(stat, millor)
int  <- res |> filter(direccio == "ACB -> Euroliga") |> select(stat, metode, q10, q90)

exemples <- jug |>
  filter(lliga == "ACB", !jugador_id %in% parells$acb_id) |>
  slice_max(punts_100, n = 3)

tradueix <- function(fila) {
  map_dfr(seq_len(nrow(stats)), function(j) {
    s <- stats$stat[j]; tp <- stats$tipus[j]
    m <- tria$millor[tria$stat == s]
    d <- llarg |> filter(stat == s)
    v <- prediu(m, d$ACB, d$EUR, fila[[s]], tp)
    q <- int |> filter(stat == s, metode == m)
    tibble(stat = s, metode = m, acb = fila[[s]], euroliga = v,
           de = max(v + q$q10, 0), fins = v + q$q90)
  })
}
cat("\n== Exemples: jugadors de l'ACB traduïts a l'Euroliga (interval del 80%) ==\n")
walk(seq_len(nrow(exemples)), function(i) {
  cat("\n", exemples$nom[i], sprintf("(%.1f minuts per partit)\n", exemples$min_partit[i]))
  print(as.data.frame(tradueix(exemples[i, ]) |> mutate(across(where(is.double), ~ round(.x, 1)))))
})
