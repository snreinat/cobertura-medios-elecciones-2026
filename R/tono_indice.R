# =============================================================================
# Capas de tono e índice de favorabilidad por medio (Fase B6)
# -----------------------------------------------------------------------------
# Puntaje de cada par título–actor: POS = +1, NEU = 0, NEG = -1.
#
# Índice ajustado por actor
#   1. Tono neto del medio m hacia el actor a: promedio del puntaje de sus títulos.
#   2. Línea base del actor: tono neto que el actor recibió en los DEMÁS medios,
#      ponderado por títulos: (suma de puntajes del actor - suma en m) /
#      (títulos del actor - títulos en m).
#   3. Desviación d_ma = tono del medio - línea base. Lo que afecta a todos los
#      medios por igual (un escándalo, la victoria del ganador, e incluso un sesgo
#      del clasificador hacia un actor) se cancela.
#   4. Desviación por bloque: promedio de d_ma sobre los actores del bloque,
#      ponderado por el número de títulos del medio sobre cada actor.
#   5. F_m = desviación hacia el bloque De la Espriella - desviación hacia el
#      bloque Cepeda. F_m > 0: el medio trató al bloque De la Espriella mejor (o al
#      de Cepeda peor) que los demás medios.
#
# Incertidumbre (en cada réplica se remuestrean los 28 medios a la vez y se
# recalculan las líneas base y los 28 índices):
#   a. Artículos: se remuestrean artículos dentro de cada medio; un artículo entra
#      con todos sus actores.
#   b. Artículos + error de clasificación (incertidumbre principal): además, la
#      etiqueta de Sonnet de cada par se reemplaza por una etiqueta "verdadera"
#      sorteada según la matriz de confusión de Sonnet frente a las etiquetas
#      humanas en los 100 pares de la ronda 2 (con incertidumbre Dirichlet sobre
#      esa matriz). Supone que el error no depende del medio.
#   c. Días: se remuestrean días completos dentro de cada medio, para tener en
#      cuenta que los títulos de un mismo día responden a los mismos hechos.
# Intervalos: percentiles bootstrap (2.5 % y 97.5 %). Valores p: bootstrap de dos
# colas, 2 * min(P(F* <= 0), P(F* >= 0)) con corrección de +1; con 2000 réplicas
# el mínimo es 2/2001, por debajo del primer umbral de Holm (0.05/28). Se corrigen
# con Holm.
#
# Estimando principal: el índice según las etiquetas de Sonnet (incertidumbre de
# artículos). El índice corregido por la matriz de confusión es un análisis de
# sensibilidad con su propio punto (promedio de las réplicas), intervalo y valor p.
# La matriz de confusión se pondera por el volumen de cada actor, porque la
# muestra de validación tiene el mismo número de pares por actor.
#
# Sensibilidad del índice: pesos comunes a todos los medios, solo títulos no
# neutros, solo los dos finalistas, y sin Petro, sin Cepeda o sin De la Espriella.
# Fases: primera vuelta (hasta el 31 de mayo), segunda vuelta (1–21 de junio) y
# semana posterior (22–28 de junio).
#
# Método principal: Sonnet. Sensibilidad: Haiku.
#
# Resultados
#   datos/tono/indice_favorabilidad.csv  -> índice por medio
#   datos/tono/indice_sensibilidad.csv   -> variantes del índice
#   datos/tono/indice_fases.csv          -> índice por fase electoral
#   datos/tono/indice_bootstrap.rds      -> réplicas de F (para el espacio latente)
#   datos/tono/capas_tono.rds            -> matrices medio x actor POS, NEG, NEU
# =============================================================================

library(dplyr)
library(tidyr)
library(readr)

set.seed(2026)
n_boot      <- 2000
n_boot_fase <- 1000

tono <- read_csv("datos/tono/tono_pares.csv", show_col_types = FALSE)
actores_clasificacion <- read_csv("datos/actores_clasificacion.csv", show_col_types = FALSE)
medios_propiedad      <- read_csv("datos/medios_propiedad.csv",      show_col_types = FALSE)
validacion_2          <- read_csv("datos/tono/validacion_2_predicciones.csv", show_col_types = FALSE)

puntaje <- c(NEG = -1, NEU = 0, POS = 1)
bloques <- c("Cepeda", "De la Espriella")
cepeda    <- "Iván Cepeda"
espriella <- "Abelardo de la Espriella"
petro     <- "Gustavo Petro"

pares <- tono |>
  left_join(actores_clasificacion |> select(actor, apoyo_2v), by = "actor") |>
  mutate(fecha = as.Date(fecha),
         s_sonnet = puntaje[sonnet], s_haiku = puntaje[haiku],
         fase = case_when(fecha <= as.Date("2026-05-31") ~ "1. Primera vuelta",
                          fecha <= as.Date("2026-06-21") ~ "2. Segunda vuelta",
                          TRUE                            ~ "3. Semana posterior"))

stopifnot(!anyNA(pares$s_sonnet), !anyNA(pares$s_haiku), !anyNA(pares$fecha),
          all(c(cepeda, espriella, petro) %in% pares$actor))

# -----------------------------------------------------------------------------
# 1. Capas de tono (matrices medio x actor)
# -----------------------------------------------------------------------------
matriz <- function(datos, valor) {
  datos |>
    select(medio, actor, v = {{ valor }}) |>
    pivot_wider(names_from = actor, values_from = v, values_fill = 0) |>
    tibble::column_to_rownames("medio") |>
    as.matrix()
}

conteos <- pares |>
  group_by(medio, actor) |>
  summarise(n   = n(),
            pos = sum(sonnet == "POS"),
            neg = sum(sonnet == "NEG"),
            neu = sum(sonnet == "NEU"),
            neto = mean(s_sonnet),
            .groups = "drop")

capas <- list(Y_total = matriz(conteos, n),
              Y_pos   = matriz(conteos, pos),
              Y_neg   = matriz(conteos, neg),
              Y_neu   = matriz(conteos, neu),
              tono_neto = matriz(conteos, neto))

dir.create("datos/tono", showWarnings = FALSE, recursive = TRUE)
saveRDS(capas, "datos/tono/capas_tono.rds")

# -----------------------------------------------------------------------------
# 2. Índice ajustado por actor
# -----------------------------------------------------------------------------
# datos: pares con columna s (puntaje). Devuelve una fila por medio.
# pesos = "propios": cada actor pesa según los títulos que el medio le dedicó.
# pesos = "comunes": cada actor pesa según sus títulos en todos los medios, igual
#                    para todos los medios (separa el tono de la agenda propia).
indice <- function(datos, pesos = "propios") {
  ma <- datos |>
    group_by(medio, actor, apoyo_2v) |>
    summarise(n = n(), suma = sum(s), .groups = "drop") |>
    group_by(actor) |>
    mutate(base = (sum(suma) - suma) / (sum(n) - n),
           n_actor = sum(n)) |>
    ungroup() |>
    filter(is.finite(base)) |>
    mutate(d = suma / n - base,
           w = if (pesos == "propios") n else n_actor)

  ma |>
    filter(apoyo_2v %in% bloques) |>
    group_by(medio, apoyo_2v) |>
    summarise(desv = weighted.mean(d, w), n = sum(n), .groups = "drop") |>
    pivot_wider(names_from = apoyo_2v, values_from = c(desv, n)) |>
    transmute(medio,
              n_cepeda    = `n_Cepeda`,
              n_espriella = `n_De la Espriella`,
              desv_cepeda    = `desv_Cepeda`,
              desv_espriella = `desv_De la Espriella`,
              F = desv_espriella - desv_cepeda)
}

# Variantes del índice para el análisis de sensibilidad
variantes <- list(
  principal       = function(d) indice(d),
  pesos_comunes   = function(d) indice(d, pesos = "comunes"),
  sin_neutros     = function(d) indice(filter(d, s != 0)),
  solo_finalistas = function(d) indice(filter(d, actor %in% c(cepeda, espriella))),
  sin_petro       = function(d) indice(filter(d, actor != petro)),
  sin_cepeda      = function(d) indice(filter(d, actor != cepeda)),
  sin_espriella   = function(d) indice(filter(d, actor != espriella))
)
calc_variantes <- function(d) {
  bind_rows(lapply(names(variantes), function(v) {
    variantes[[v]](d) |> transmute(medio, variante = v, F)
  }))
}

indice_sonnet <- pares |> mutate(s = s_sonnet) |> indice()
indice_haiku  <- pares |> mutate(s = s_haiku)  |> indice()
sens_puntual  <- pares |> mutate(s = s_sonnet) |> calc_variantes()

# -----------------------------------------------------------------------------
# 3. Remuestreo y error de clasificación
# -----------------------------------------------------------------------------
# Unidades de remuestreo dentro de cada medio: artículos o días
remuestrear <- function(datos, unidad) {
  datos |>
    distinct(across(all_of(unidad))) |>
    group_by(medio) |>
    slice_sample(prop = 1, replace = TRUE) |>
    ungroup() |>
    inner_join(datos, by = unidad, relationship = "many-to-many")
}

# Matriz de confusión de Sonnet: filas = etiqueta de Sonnet, columnas = etiqueta humana
etiquetas <- names(puntaje)
# Peso de cada par de validación: menciones del actor en el corpus / pares del actor en la muestra
volumen_actor <- pares |> count(actor, name = "N_actor")
confusion <- validacion_2 |>
  filter(metodo == "sonnet") |>
  add_count(actor, name = "n_muestra") |>
  left_join(volumen_actor, by = "actor") |>
  filter(!is.na(N_actor)) |>
  mutate(peso = N_actor / n_muestra,
         prediccion = factor(prediccion, etiquetas), humano = factor(humano, etiquetas)) |>
  with(xtabs(peso ~ prediccion + humano))
# Se reescala para que cada fila sume lo mismo que en la muestra sin ponderar
# (la incertidumbre Dirichlet debe reflejar el tamaño real de la muestra)
n_filas <- validacion_2 |> filter(metodo == "sonnet", actor %in% volumen_actor$actor) |>
  mutate(prediccion = factor(prediccion, etiquetas)) |> count(prediccion, .drop = FALSE) |> pull(n)
confusion <- sweep(confusion, 1, rowSums(confusion), "/") * n_filas
cat("== Matriz de confusión de Sonnet ponderada por volumen de actor (filas: Sonnet; columnas: humano) ==\n")
print(round(confusion, 1))

# Sortea una etiqueta "verdadera" para cada par según P(humano | Sonnet). Las
# probabilidades se sortean de una Dirichlet(conteos + 1/2) en cada réplica, para
# incluir también la incertidumbre de haberlas estimado con 100 pares.
imputar <- function(datos) {
  P <- t(apply(unclass(confusion) + 0.5, 1, function(x) { g <- rgamma(length(x), x); g / sum(g) }))
  acum <- t(apply(P, 1, cumsum))
  k <- match(datos$sonnet, rownames(P))
  u <- runif(nrow(datos))
  datos$s <- ifelse(u < acum[k, 1], -1, ifelse(u < acum[k, 2], 0, 1))
  datos
}

boot_art <- boot_err <- boot_dia <- vector("list", n_boot)
inicio <- Sys.time()
for (b in seq_len(n_boot)) {
  d_art <- remuestrear(pares, c("medio", "id")) |> mutate(s = s_sonnet)
  boot_art[[b]] <- calc_variantes(d_art)
  boot_err[[b]] <- indice(imputar(d_art)) |> select(medio, F)
  boot_dia[[b]] <- remuestrear(pares, c("medio", "fecha")) |> mutate(s = s_sonnet) |>
    indice() |> select(medio, F)
  if (b %% 50 == 0) cat("  bootstrap", b, "de", n_boot, "-",
                        format(round(Sys.time() - inicio, 1)), "\n")
}

# Resumen de las réplicas: error estándar, media, percentiles y valor p bootstrap de dos colas
p_boot <- function(r) {
  r <- r[!is.na(r)]; B <- length(r)
  min(1, 2 * min((1 + sum(r <= 0)) / (B + 1), (1 + sum(r >= 0)) / (B + 1)))
}
resumir <- function(lista, sufijo) {
  bind_rows(lista, .id = "replica") |>
    group_by(medio) |>
    summarise(ee = sd(F, na.rm = TRUE), media = mean(F, na.rm = TRUE),
              inf = quantile(F, 0.025, na.rm = TRUE), sup = quantile(F, 0.975, na.rm = TRUE),
              p = p_boot(F), .groups = "drop") |>
    rename_with(~ paste0(.x, "_", sufijo), -medio)
}
ee_art <- resumir(lapply(boot_art, \(x) filter(x, variante == "principal")), "art")
ee_err <- resumir(boot_err, "err")
ee_dia <- resumir(boot_dia, "dia")

# Réplicas de F (para el espacio latente y las pruebas que usan F)
a_matriz <- function(lista) {
  bind_rows(lista, .id = "replica") |>
    pivot_wider(names_from = medio, values_from = F) |>
    select(-replica) |>
    as.matrix()
}
saveRDS(list(articulos = a_matriz(lapply(boot_art, \(x) filter(x, variante == "principal") |> select(medio, F))),
             corregido = a_matriz(boot_err)),
        "datos/tono/indice_bootstrap.rds")

# -----------------------------------------------------------------------------
# 4. Tabla final
# -----------------------------------------------------------------------------

prop_neutros <- pares |>
  group_by(medio) |>
  summarise(prop_neu = mean(sonnet == "NEU"), .groups = "drop")

sbm <- if (file.exists("datos/modelos/sbm_bipartito.rds")) {
  readRDS("datos/modelos/sbm_bipartito.rds")$bloques_medios |>
    select(medio, bloque_perfiles = perfiles)
} else {
  tibble(medio = character(), bloque_perfiles = integer())
}

resultado <- indice_sonnet |>
  left_join(ee_art, by = "medio") |>
  left_join(ee_err, by = "medio") |>
  left_join(ee_dia, by = "medio") |>
  mutate(
    # Estimando principal: F según Sonnet; incertidumbre de artículos
    F_ee     = ee_art,
    F_ic_inf = inf_art,
    F_ic_sup = sup_art,
    p_valor  = p_art,
    p_holm   = p.adjust(p_valor, method = "holm"),
    # Sensibilidad 1: índice corregido por la matriz de confusión (su propio punto e intervalo)
    F_corregido = media_err, Fc_ic_inf = inf_err, Fc_ic_sup = sup_err,
    p_holm_corr = p.adjust(p_err, method = "holm"),
    # Sensibilidad 2: remuestreo de días completos
    Fd_ic_inf = inf_dia, Fd_ic_sup = sup_dia,
    p_holm_dia = p.adjust(p_dia, method = "holm")
  ) |>
  left_join(indice_haiku |> select(medio, F_haiku = F), by = "medio") |>
  left_join(prop_neutros, by = "medio") |>
  left_join(medios_propiedad |> select(medio, tipo_propietario, region), by = "medio") |>
  left_join(sbm, by = "medio") |>
  mutate(signo = case_when(F_ic_inf > 0 ~ "favorece De la Espriella",
                           F_ic_sup < 0 ~ "favorece Cepeda",
                           TRUE         ~ "no distinguible de 0"),
         signo_holm = if_else(p_holm < 0.05, signo, "no distinguible de 0"),
         signo_holm_corr = case_when(p_holm_corr >= 0.05 ~ "no distinguible de 0",
                                     F_corregido > 0 ~ "favorece De la Espriella",
                                     TRUE ~ "favorece Cepeda"),
         signo_holm_dia = if_else(p_holm_dia < 0.05, signo, "no distinguible de 0")) |>
  arrange(F)

write_csv(resultado, "datos/tono/indice_favorabilidad.csv")

# Sensibilidad: valor puntual y error estándar (artículos) de cada variante
sensibilidad <- sens_puntual |>
  left_join(bind_rows(boot_art, .id = "replica") |>
              group_by(medio, variante) |>
              summarise(F_ee = sd(F, na.rm = TRUE), p_valor = p_boot(F), .groups = "drop"),
            by = c("medio", "variante")) |>
  group_by(variante) |>
  mutate(p_holm = p.adjust(p_valor, method = "holm")) |>
  ungroup()
write_csv(sensibilidad, "datos/tono/indice_sensibilidad.csv")

# -----------------------------------------------------------------------------
# 5. Índice por fase electoral
# -----------------------------------------------------------------------------
fases <- bind_rows(lapply(sort(unique(pares$fase)), function(f) {
  datos_f <- filter(pares, fase == f)
  puntual <- datos_f |> mutate(s = s_sonnet) |> indice()
  reps <- bind_rows(lapply(seq_len(n_boot_fase), function(b) {
    remuestrear(datos_f, c("medio", "id")) |> mutate(s = s_sonnet) |> indice() |> select(medio, F)
  }))
  puntual |>
    left_join(reps |> group_by(medio) |>
                summarise(F_ee = sd(F, na.rm = TRUE),
                          F_ic_inf = quantile(F, 0.025, na.rm = TRUE),
                          F_ic_sup = quantile(F, 0.975, na.rm = TRUE)), by = "medio") |>
    mutate(fase = f, pares = n_cepeda + n_espriella, .before = 1)
}))
write_csv(fases, "datos/tono/indice_fases.csv")

# -----------------------------------------------------------------------------
# 6. Resumen en consola
# -----------------------------------------------------------------------------
options(pillar.sigfig = 3)
cat("\n== Índice de favorabilidad por medio (Sonnet) ==\n")
cat("F > 0: más favorable al bloque De la Espriella que el promedio de los demás medios\n")
resultado |>
  select(medio, n_cepeda, n_espriella, F, F_ic_inf, F_ic_sup, p_holm,
         F_corregido, p_holm_corr, p_holm_dia, F_haiku, prop_neu) |>
  print(n = Inf, width = Inf)

cat("\nMedios distinguibles de 0 tras Holm — principal (artículos):", sum(resultado$signo_holm != "no distinguible de 0"),
    "| corregido por la matriz de confusión:", sum(resultado$signo_holm_corr != "no distinguible de 0"),
    "| días:", sum(resultado$signo_holm_dia != "no distinguible de 0"), "\n")
cat("Correlación F Sonnet vs Haiku:", round(cor(resultado$F, resultado$F_haiku), 3), "\n")
cat("Correlación F vs F corregido por la matriz de confusión:",
    round(cor(resultado$F, resultado$F_corregido), 3), "\n")
cat("Correlación de Spearman F vs proporción de títulos neutros:",
    round(cor(resultado$F, resultado$prop_neu, method = "spearman"), 3), "\n")

cat("\n== Sensibilidad: correlación de Spearman de cada variante con el índice principal ==\n")
sensibilidad |>
  select(medio, variante, F) |>
  pivot_wider(names_from = variante, values_from = F) |>
  summarise(across(-c(medio, principal), ~ cor(.x, principal, method = "spearman", use = "complete.obs"))) |>
  print(width = Inf)

cat("\n== Índice por fase: correlación de Spearman entre fases ==\n")
fases |>
  select(fase, medio, F) |>
  pivot_wider(names_from = fase, values_from = F) |>
  select(-medio) |>
  cor(method = "spearman", use = "pairwise.complete.obs") |>
  round(3) |>
  print()
