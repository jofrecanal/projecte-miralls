# analysis/12_traductor_mvp.R
# PT4 · Traductor MVP ACB <-> Euroliga, temporada 2025-26 (D29, D30)
# Mostra aparellada: jugadors que juguen totes dues competicions i superen el llindar.
# Per a cada estadística i direcció es comparen tres maneres de traduir, amb validació
# deixant fora un jugador cada vegada (LOO):
#   - zero: no canvia res (referència)
#   - factor: multiplica per mitjana destí / mitjana origen (percentatges: suma la diferència)
#   - regressio: recta destí = a + b · origen (recull la regressió a la mitjana)
# Traductor (D31): regressió per a totes les estadístiques, amb interval de predicció del 80%
# (s'eixampla per als jugadors fora del rang de la mostra). Passa a estadístiques per partit
# amb els minuts per partit de la lliga d'origen i el ritme de la lliga de destí.
# Escriu la taula `traduccions` a DuckDB.

library(DBI)
library(dplyr)
library(tidyr)
library(purrr)

con <- dbConnect(duckdb::duckdb(), "data/miralls.duckdb")
p100    <- dbGetQuery(con, "SELECT * FROM per100")
vz      <- dbGetQuery(con, "SELECT jugador_id, t2_pct_eb, t3_pct_eb, tl_pct_eb FROM variables_z")
parells <- dbGetQuery(con, "SELECT acb_id, eur_id, nom_acb FROM parells")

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

# --- 3. Traductor (D31): regressió + interval de predicció del 80% ---
ritme <- p100 |> group_by(lliga) |> summarise(ritme = 40 * sum(poss_pista) / sum(minuts))
cat("\n== Ritme de cada lliga (possessions per 40 minuts) ==\n"); print(ritme)

rang <- llarg |> group_by(stat) |>
  summarise(min_acb = min(ACB), max_acb = max(ACB), min_eur = min(EUR), max_eur = max(EUR))

tradueix_lliga <- function(orig) {
  desti   <- setdiff(c("ACB", "EUROLIGA"), orig)
  origen  <- jug |> filter(lliga == orig)
  r_desti <- ritme$ritme[ritme$lliga == desti]
  map_dfr(stats$stat, function(s) {
    x  <- origen[[s]]
    d  <- llarg |> filter(stat == s)
    m  <- if (orig == "ACB") lm(EUR ~ ACB, data = d) else lm(ACB ~ EUR, data = d)
    nd <- if (orig == "ACB") data.frame(ACB = x) else data.frame(EUR = x)
    p  <- predict(m, nd, interval = "prediction", level = 0.8)
    r  <- rang |> filter(stat == s)
    lim <- if (orig == "ACB") c(r$min_acb, r$max_acb) else c(r$min_eur, r$max_eur)
    tibble(jugador_id = origen$jugador_id, nom = origen$nom,
           lliga_origen = orig, lliga_desti = desti, stat = s,
           valor_origen = x, valor = p[, "fit"], de = pmax(p[, "lwr"], 0), fins = p[, "upr"],
           fora_de_rang = x < lim[1] | x > lim[2],
           min_partit = origen$min_partit, ritme_desti = r_desti)
  })
}

traduccions <- bind_rows(tradueix_lliga("ACB"), tradueix_lliga("EUROLIGA")) |>
  left_join(stats, by = "stat") |>
  mutate(
    # Per partit: valor per 100 × possessions a pista (minuts × ritme de destí / 40) / 100
    poss_partit = min_partit * ritme_desti / 40,
    across(c(valor, de, fins), ~ if_else(tipus == "taxa", .x * poss_partit / 100, NA_real_),
           .names = "{.col}_partit"),
    temporada = "2025-26", metode = "regressio_pi80")

dbWriteTable(con, "traduccions", traduccions, overwrite = TRUE)
dbDisconnect(con, shutdown = TRUE)
cat("\n== Taula traduccions:", nrow(traduccions), "files (",
    n_distinct(traduccions$jugador_id), "jugadors ) ==\n")
cat("Traduccions fora del rang de la mostra:",
    round(100 * mean(traduccions$fora_de_rang)), "%\n")

# --- 4. Exemples ---
cat("\n== Comprovació: punts per 100 de Forrest i Huertas ==\n")
print(jug |> filter(grepl("Forrest|Huertas", nom)) |> select(nom, punts_100) |>
        mutate(punts_100 = round(punts_100, 3)))

mostra_jugador <- function(patro) {
  d <- traduccions |> filter(grepl(patro, nom))
  cat("\n", d$nom[1], ":", d$lliga_origen[1], "->", d$lliga_desti[1],
      sprintf("(%.1f minuts per partit)\n", d$min_partit[1]))
  print(as.data.frame(d |> select(stat, valor_origen, valor, de, fins, valor_partit, de_partit,
                                  fins_partit, fora_de_rang) |>
                        mutate(across(where(is.double), ~ round(.x, 1)))))
}
walk(c("Patty Mills", "Huertas", "HIFI"), mostra_jugador)
