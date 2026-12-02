# 10_valoracions_dimensions.R
# Part 2 de l'anàlisi de les valoracions (D27): quines diferències entre
# jugador i mirall van lligades a valoracions pitjors. Només llegeix.

library(readr); library(dplyr); library(tidyr); library(DBI); library(duckdb)

vals <- read_csv("analysis/valoracions/valoracions.csv",
                 col_types = cols(.default = "c")) |>
  mutate(punts  = recode(valoracio, "Bo" = 1, "Dubtós" = 0.5, "Dolent" = 0),
         ordre  = factor(valoracio, levels = c("Dolent", "Dubtós", "Bo"), ordered = TRUE),
         dolent = as.integer(valoracio == "Dolent"))

con <- dbConnect(duckdb(), "data/miralls.duckdb", read_only = TRUE)
mir  <- dbGetQuery(con, "SELECT jugador_id, mirall_id, alcada_cm, mirall_alcada_cm,
                         d_total, d_estil, d_nivell FROM miralls")
vz   <- dbGetQuery(con, "SELECT * FROM variables_z")
dims <- dbGetQuery(con, "SELECT * FROM dimensions")
dbDisconnect(con, shutdown = TRUE)

zl <- vz |> select(jugador_id, starts_with("z_")) |>
  pivot_longer(-jugador_id, names_to = "variable", values_to = "z", names_prefix = "z_") |>
  filter(variable %in% dims$variable)

dif <- distinct(vals, jugador_id, mirall_id) |>
  inner_join(zl, by = "jugador_id", relationship = "many-to-many") |>
  inner_join(zl, by = c("mirall_id" = "jugador_id", "variable"), suffix = c("_j", "_m")) |>
  mutate(d2 = (z_j - z_m)^2) |>
  inner_join(dims, by = "variable")

noms_dim <- unique(dims$dimensio)
noms_dim <- setNames(paste0("dim_", janitor::make_clean_names(noms_dim)), noms_dim)

per_dim <- dif |> group_by(jugador_id, mirall_id, dimensio) |>
  summarise(d = sqrt(mean(d2)), .groups = "drop") |>
  mutate(dimensio = noms_dim[dimensio]) |>
  pivot_wider(names_from = dimensio, values_from = d)

per_var <- dif |>
  transmute(jugador_id, mirall_id, variable = paste0("v_", variable), d = abs(z_j - z_m)) |>
  pivot_wider(names_from = variable, values_from = d)

df <- vals |>
  left_join(mir,     by = c("jugador_id", "mirall_id")) |>
  left_join(per_dim, by = c("jugador_id", "mirall_id")) |>
  left_join(per_var, by = c("jugador_id", "mirall_id")) |>
  mutate(dif_alcada = abs(as.numeric(alcada_cm) - as.numeric(mirall_alcada_cm)))

cat("\n== Control d'unions ==\n")
cat("Valoracions:", nrow(df), "| sense distància:", sum(is.na(df$d_total)),
    "| sense dimensions:", sum(is.na(df$dim_creacio)), "\n")

feats <- c("d_total", "d_estil", "d_nivell", "dif_alcada",
           grep("^dim_", names(df), value = TRUE), grep("^v_", names(df), value = TRUE))
taula <- bind_rows(lapply(feats, function(f) {
  x  <- df[[f]]
  ct <- suppressWarnings(cor.test(x, df$punts, method = "spearman", exact = FALSE))
  tibble(variable = f,
         Bo = mean(x[df$valoracio == "Bo"], na.rm = TRUE),
         Dubtos = mean(x[df$valoracio == "Dubtós"], na.rm = TRUE),
         Dolent = mean(x[df$valoracio == "Dolent"], na.rm = TRUE),
         rho = unname(ct$estimate), p = ct$p.value)
})) |> mutate(across(Bo:rho, ~ round(.x, 2)), p = signif(p, 2)) |> arrange(rho)

cat("\n== Diferència mitjana per valoració i correlació amb la puntuació ==\n")
cat("(rho negativa: com més diferents, pitjor valorat)\n")
print(taula, n = Inf)

dim_cols <- grep("^dim_", names(df), value = TRUE)
dfm <- df |> mutate(across(all_of(dim_cols), ~ as.numeric(scale(.x))))

cat("\n== Model ordinal (coeficient negatiu: més diferència, pitjor) ==\n")
m_ord <- try(MASS::polr(reformulate(dim_cols, response = "ordre"),
                        data = dfm, Hess = TRUE), silent = TRUE)
if (!inherits(m_ord, "try-error")) {
  co <- coef(summary(m_ord))[dim_cols, , drop = FALSE]
  print(round(cbind(co[, 1:2], z = co[, 3], p = 2 * pnorm(-abs(co[, 3]))), 3))
} else cat("El model ordinal no ha convergit\n")

cat("\n== Model binari Dolent (coeficient positiu: més diferència, més Dolent) ==\n")
m_bin <- glm(reformulate(dim_cols, response = "dolent"), data = dfm, family = binomial)
print(round(coef(summary(m_bin)), 3))

cat("\n== Puntuació (%) per persona i lliga del jugador ==\n")
print(df |> group_by(valorador, lliga) |>
  summarise(n = n(), puntuacio = round(100 * mean(punts)),
            dolent = round(100 * mean(dolent)), .groups = "drop"))

cat("\n== Comentaris dels miralls dolents ==\n")
com <- df |> filter(valoracio == "Dolent", !is.na(comentari))
writeLines(paste0("- ", com$nom, " -> ", com$mirall_nom, ": ", com$comentari))
