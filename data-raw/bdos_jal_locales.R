## code to prepare `bdos_jal_locales` dataset goes here
library(tidyverse)
# Funciones ---------------------------------------------------------------

homologar_bd <- function(bd, estado, nombre_estado){
  bd |>
    mutate(estado = !!estado,
           nombre_estado = nombre_estado,
           casilla = case_when(casilla == "B"~ "B01",
                               grepl("MEC", casilla) ~ gsub("MEC", "M", casilla),
                               grepl("VA", casilla) ~ gsub("VA", "V", casilla),
                               grepl("VPPP", casilla) ~ gsub("VPPP", "P", casilla),
                               T ~casilla),
           id_casilla = case_when(nchar(casilla) >= 4 ~ stringr::str_extract_all(casilla,"(?<=E)[^C]*?(\\d+)(?=C)"),
                                  T ~ stringr::str_extract_all(casilla,"(?<=[a-zA-Z])(\\d+)")),
           tipo_casilla = substr(casilla, 1, 1),
           ext_contigua = if_else(nchar(casilla) >= 4, stringr::str_extract_all(casilla,"(?<=C)(\\d+)"), list("0")),
           clave_casilla = glue::glue("{estado}{stringr::str_pad(seccion,pad = '0', width = 4)}{tipo_casilla}{stringr::str_pad(id_casilla,pad = '0', width = 2)}{stringr::str_pad(ext_contigua,pad = '0', width = 2)}")
    ) |>
    tidyr::unnest(cols = c(casilla:ext_contigua))
}


# pm 18 -------------------------------------------------------------------
path <- "~/Google Drive/Unidades compartidas/2_Recursos/Externas/Limpieza/Resultados definitivos/Local/2018/Distrito local/jalisco_normal_casilla.csv"

dl_18 <- read_csv(path) |>
  janitor::clean_names() |>
  filter(is.na(tribunal)) |>
  rename(estado = id_estado,
         distritol_18 = id_distrito_local,
         nombre_distrio = cabecera_distrital_local,
         municipio_18 = id_municipio,
         nombre_municipio = municipio,
         pes = es,
         noreg = num_votos_can_nreg,
         validos = num_votos_validos,
         nulos = num_votos_nulos,
         total = total_votos,
         nominal = lista_nominal,
         panal = na
  ) |>
  rename_with(~gsub("cand_", "", .x), .cols = contains("cand")) |>
  mutate(distritol_18 = sprintf("%03d", distritol_18),
         municipio_18 = sprintf("%03d", municipio_18),
         seccion = sprintf("%04d", seccion)) |>
  select(-c(estatus_acta:last_col(), circunscripcion)) |>
  mutate_all(~replace_na(., 0)) |>
  mutate_if(is.logical, as.integer) |>
  homologar_bd(estado = "14",
               nombre_estado = "JALISCO") |>
  relocate(clave_casilla, .after = seccion) |>
  rename_with(~paste("ele", .x, "dl_18", sep = "_"), pan:last_col()) |>
  rename_with(~gsub("_es_", "_pes_", .x), contains("_es_"))

glimpse(dl_18)

dl_18 |>
  count(nchar(clave_casilla))

write_rds(dl_18, "inst/electoral/jal/dl_18.rda")
# gb_18 -------------------------------------------------------------------
path <- "~/Google Drive/Unidades compartidas/2_Recursos/Externas/Limpieza/Resultados definitivos/Local/2018/Gobernador/jalisco_normal_casilla.csv"

gb_18 <- read_csv(path) |>
  janitor::clean_names() |>
  filter(is.na(tribunal)) |>
  rename(estado = id_estado,
         distritol_18 = id_distrito_local,
         nombre_distrio = cabecera_distrital_local,
         municipio_18 = id_municipio,
         nombre_municipio = municipio,
         pes = es,
         noreg = num_votos_can_nreg,
         validos = num_votos_validos,
         nulos = num_votos_nulos,
         total = total_votos,
         nominal = lista_nominal,
         panal = na
  ) |>
  rename_with(~gsub("cand_", "", .x), .cols = contains("cand")) |>
  mutate(distritol_18 = sprintf("%03d", distritol_18),
         municipio_18 = sprintf("%03d", municipio_18),
         seccion = sprintf("%04d", seccion),
         casilla = if_else(grepl("MEC", casilla), gsub("MEC", "M", casilla), casilla)) |>
  select(-c(estatus_acta:last_col(), circunscripcion)) |>
  mutate_all(~replace_na(., 0)) |>
  mutate_if(is.logical, as.integer) |>
  homologar_bd(estado = "14",
               nombre_estado = "JALISCO") |>
  relocate(clave_casilla, .after = seccion) |>
  rename_with(~paste("ele", .x, "gb_18", sep = "_"), pan:last_col()) |>
  rename_with(~gsub("_es_", "_pes_", .x), contains("_es_"))

glimpse(gb_18)

gb_18 |>
  filter(is.na(distritol_18))

gb_18 |>
  count(nchar(clave_casilla))

write_rds(gb_18, "inst/electoral/jal/gb_18.rda")
# pm_18 -------------------------------------------------------------------
path <- "~/Google Drive/Unidades compartidas/2_Recursos/Externas/Limpieza/Resultados definitivos/Local/2018/Municipio/jalisco_normal_casilla.csv"

pm_18 <- read_csv(path) |>
  janitor::clean_names() |>
  filter(is.na(tribunal)) |>
  rename(estado = id_estado,
         distritol_18 = id_distrito_local,
         nombre_distrio = cabecera_distrital_local,
         municipio_18 = id_municipio,
         nombre_municipio = municipio,
         pes = es,
         noreg = num_votos_can_nreg,
         validos = num_votos_validos,
         nulos = num_votos_nulos,
         total = total_votos,
         nominal = lista_nominal,
         panal = na
  ) |>
  rename_with(~gsub("cand_", "", .x), .cols = contains("cand")) |>
  mutate(distritol_18 = sprintf("%03d", distritol_18),
         municipio_18 = sprintf("%03d", municipio_18),
         seccion = sprintf("%04d", seccion),
         casilla = if_else(grepl("MEC", casilla), gsub("MEC", "M", casilla), casilla)) |>
  select(-c(estatus_acta:last_col(), circunscripcion)) |>
  mutate_all(~replace_na(., 0)) |>
  mutate_if(is.logical, as.integer) |>
  homologar_bd(estado = "14",
               nombre_estado = "JALISCO") |>
  relocate(clave_casilla, .after = seccion) |>
  rename_with(~paste("ele", .x, "pm_18", sep = "_"), pan:last_col()) |>
  rename_with(~gsub("_es_", "_pes_", .x), contains("_es_"))

glimpse(pm_18)

pm_18 |>
  count(nchar(clave_casilla))

write_rds(pm_18, "inst/electoral/jal/pm_18.rda")
# dl_21 -------------------------------------------------------------------
path <- "~/Google Drive/Unidades compartidas/2_Recursos/Externas/Limpieza/Resultados definitivos/Local/2021/Distrito local/jalisco_normal_casilla.csv"
dl_21 <- read_csv(path) |>
  janitor::clean_names() |>
  filter(is.na(tribunal)) |>
  rename(estado = id_estado,
         distritol_21 = id_distrito_local,
         nombre_distrio = cabecera_distrital_local,
         municipio_21 = id_municipio,
         nombre_municipio = municipio,
         noreg = num_votos_can_nreg,
         validos = num_votos_validos,
         nulos = num_votos_nulos,
         total = total_votos,
         nominal = lista_nominal
  ) |>
  rename_with(~gsub("cand_", "", .x), .cols = contains("cand")) |>
  mutate(distritol_21 = sprintf("%03d", distritol_21),
         municipio_21 = sprintf("%03d", municipio_21),
         seccion = sprintf("%04d", seccion),
         casilla = if_else(grepl("MEC", casilla), gsub("MEC", "M", casilla), casilla)) |>
  select(-c(estatus_acta:last_col(), circunscripcion)) |>
  mutate_all(~replace_na(., 0)) |>
  mutate_if(is.logical, as.integer) |>
  homologar_bd(estado = "14",
               nombre_estado = "JALISCO") |>
  relocate(clave_casilla, .after = seccion) |>
  rename_with(~paste("ele", .x, "dl_21", sep = "_"), pan:last_col()) |>
  rename_with(~gsub("_es_", "_pes_", .x), contains("_es_"))

glimpse(dl_21)

dl_21 |>
  count(nchar(clave_casilla))

write_rds(dl_21, "inst/electoral/jal/dl_21.rda")
# pm_21 -------------------------------------------------------------------

path <- "~/Google Drive/Unidades compartidas/2_Recursos/Externas/Limpieza/Resultados definitivos/Local/2021/Municipio/jalisco_normal_casilla.csv"
pm_21 <- read_csv(path) |>
  janitor::clean_names() |>
  filter(is.na(tribunal)) |>
  rename(estado = id_estado,
         distritol_21 = id_distrito_local,
         nombre_distrio = cabecera_distrital_local,
         municipio_21 = id_municipio,
         nombre_municipio = municipio,
         noreg = num_votos_can_nreg,
         validos = num_votos_validos,
         nulos = num_votos_nulos,
         total = total_votos,
         nominal = lista_nominal
  ) |>
  rename_with(~gsub("cand_", "", .x), .cols = contains("cand")) |>
  mutate(distritol_21 = sprintf("%03d", distritol_21),
         municipio_21 = sprintf("%03d", municipio_21),
         seccion = sprintf("%04d", seccion),
         casilla = if_else(grepl("MEC", casilla), gsub("MEC", "M", casilla), casilla)) |>
  select(-c(estatus_acta:last_col(), circunscripcion)) |>
  mutate_all(~replace_na(., 0)) |>
  mutate_if(is.logical, as.integer) |>
  homologar_bd(estado = "14",
               nombre_estado = "JALISCO") |>
  relocate(clave_casilla, .after = seccion) |>
  rename_with(~paste("ele", .x, "pm_21", sep = "_"), pan:last_col()) |>
  rename_with(~gsub("_es_", "_pes_", .x), contains("_es_"))

glimpse(pm_21)

pm_21 |>
  count(nchar(clave_casilla))

write_rds(pm_21, "inst/electoral/jal/pm_21.rda")
# Elecciones 2015 ---------------------------------------------------------
# pm 15 -------------------------------------------------------------------
path_15 <- "~/Google Drive/Unidades compartidas/Morant Consultores/Insumos/INE/computos/JALISCO/JAL_PEL_2015/AYUNTAMIENTOS_csv/2015_SEE_AYUN_JAL_CAS.csv"
estado <- "jal"
nombre_estado <- "JALISCO"
id_estado <- "14"
eleccion <- "pm_15"

aux <- readr::read_csv(path_15) |>
  janitor::clean_names() |>
  rename_with(~gsub("num_votos_", "", .x), contains("num_votos_")) |>
  rename_with(~gsub("cand_|can_", "", .x), contains(c("cand_", "can_"))) |>
  rename(
    panal = nva_alianza,
    # pes = es,
    noreg = nreg,
    total = total_votos,
    nominal = lista_nominal,
    !!glue::glue("distritol_{readr::parse_number(eleccion)}") := id_distrito,
    !!glue::glue("nombre_distritol_{readr::parse_number(eleccion)}") := cabecera_distrital,
    !!glue::glue("nombre_municipio_{readr::parse_number(eleccion)}") := municipio,
    !!glue::glue("municipio_{readr::parse_number(eleccion)}") := id_municipio
  ) |>
  rename_with(~paste("ele", .x, eleccion, sep = "_"), .cols = c(pan:nominal)) |>
  # rename_with(~gsub("_es_", "_pes_", .x), contains("_es_")) |>
  rename_with(~gsub("_nva_alianza_", "_panal_", .x), contains("_nva_alianza_")) |>
  homologar_bd(estado = id_estado, nombre_estado = nombre_estado) |>
  mutate(distritol_15 = sprintf("%02s", distritol_15),
         municipio_15 = sprintf("%03s", municipio_15),
         seccion = sprintf("%04s", seccion)) |>
  select(estado, nombre_estado, distritol_15:clave_casilla, -c(circunscripcion, estatus_acta:ruta_acta)) |>
  relocate(clave_casilla, .after = seccion)

aux |>
  count(nchar(clave_casilla))

glimpse(aux)
write_rds(aux, file = glue::glue("inst/electoral/{estado}/{eleccion}.rda"))

# pm 15 -------------------------------------------------------------------
path_15 <- "~/Google Drive/Unidades compartidas/Morant Consultores/Insumos/INE/computos/JALISCO/JAL_PEL_2015/DIPUTACIONES_LOC_MR_csv/2015_SEE_DIP_LOC_MR_JAL_CAS.csv"
eleccion <- "dl_15"

aux <- readr::read_csv(path_15) |>
  janitor::clean_names() |>
  rename_with(~gsub("num_votos_", "", .x), contains("num_votos_")) |>
  rename_with(~gsub("cand_|can_", "", .x), contains(c("cand_", "can_"))) |>
  rename(
    panal = nva_alianza,
    # pes = es,
    noreg = nreg,
    total = total_votos,
    nominal = lista_nominal,
    !!glue::glue("distritol_{readr::parse_number(eleccion)}") := id_distrito,
    !!glue::glue("nombre_distritol_{readr::parse_number(eleccion)}") := cabecera_distrital,
    !!glue::glue("nombre_municipio_{readr::parse_number(eleccion)}") := municipio,
    !!glue::glue("municipio_{readr::parse_number(eleccion)}") := id_municipio
  ) |>
  rename_with(~paste("ele", .x, eleccion, sep = "_"), .cols = c(pan:nominal)) |>
  rename_with(~gsub("_es_", "_pes_", .x), contains("_es_")) |>
  rename_with(~gsub("_nva_alianza_", "_panal_", .x), contains("_nva_alianza_")) |>
  homologar_bd(estado = id_estado, nombre_estado = nombre_estado) |>
  mutate(distritol_15 = sprintf("%02s", distritol_15),
         municipio_15 = sprintf("%03s", municipio_15),
         seccion = sprintf("%04s", seccion)) |>
  select(estado, nombre_estado, distritol_15:clave_casilla, -c(circunscripcion, estatus_acta:ruta_acta)) |>
  relocate(clave_casilla, .after = seccion)

aux |>
  count(nchar(clave_casilla))

glimpse(aux)
write_rds(aux, file = glue::glue("inst/electoral/{estado}/{eleccion}.rda"))

# pm_24 -------------------------------------------------------------------
# Cómputos del INE (SEE) de ayuntamientos 2024. Las claves de municipio son las del INE (Guadalajara 041), como en
# las demás elecciones de jal y en shp/mun_24. Se quitan las casillas anuladas por el tribunal, como en pm_21.
# Casillas que fueron a recuento y en el SEE quedaron en cero (215 en 14 municipios). En 13 municipios el cómputo
# municipal (_MUN.csv) es igual a la suma de casillas: el cero es el dato oficial y se quitan. En Guadalajara el cómputo
# trae 21,689 votos más que sus casillas: es la recomposición del TEEJ (JIN-180/2024 y acumulado JIN-181/2024, 12 de
# agosto de 2024, tabla en pp. 421-423), que da por casilla los votos de MC y de cada coalición, no por partido ni nulos.
# Recomposicion_casillas_Guadalajara_2024.xlsx la transcribe: 61 casillas que suman exacto lo que falta del cómputo en
# MC (9,041), Fuerza y Corazón por Jalisco (3,811) y Sigamos Haciendo Historia en Jalisco (8,131). Columna origen:
# - "recompuesta" (61: 59 en cero, más 973B y 1082B, a las que la sentencia suma la recomposición): votos de MC y de cada
#   coalición de la sentencia. El reparto dentro de cada coalición (partidos y combinaciones) y los nulos y no
#   registrados (706) se estiman con IPF: semilla de su sección, márgenes de lo que falta del cómputo.
# - "estimada" (45: 26 que el TEEJ no pudo recomponer y 19 que la sentencia no identifica): oficialmente en cero, pero
#   hubo votación. Participación y reparto de su sección en 2024; si la sección no tiene otra casilla con datos (o tiene
#   menos de 10% de participación), la de la sección en pm_21 por el cambio del municipio entre 2021 y 2024, con el
#   reparto del municipio ajustado por cuánto se aparta la sección del municipio en pm_21. Por estas Guadalajara queda
#   arriba de su cómputo.
# - "computo": el resto. Las 6 de "votación irregular" que el TEEJ no recompuso (5 a 16 votos) quedan como en el SEE.
# ponytail: en los municipios 005, 023, 099 y 118 el cómputo queda por debajo de la suma de casillas (recuentos o
# anulaciones que el SEE no marca); no se corrige aquí.
estado <- "jal"
eleccion <- "pm_24"
dir_24 <- "~/Google Drive/Unidades compartidas/Morant Consultores/Insumos/INE/computos/Locales/JALISCO/JAL_PEL_2024"
path <- file.path(dir_24, "AYUNTAMIENTOS_csv/2024_SEE_AYUN_JAL_CAS.csv")
lee_see <- \(f) read_csv(f, locale = locale(encoding = "latin1"), col_types = cols(.default = "c")) |>
  janitor::clean_names() |>
  rename_with(~ gsub("num_votos_|cand_", "", .x), contains(c("num_votos_", "cand_"))) |>
  rename(municipio_24 = id_municipio, noreg = can_nreg, total = total_votos, nominal = lista_nominal) |>
  mutate(municipio_24 = sprintf("%03d", as.integer(municipio_24)), across(pan:nominal, ~ as.numeric(replace_na(.x, "0"))))
rec <- readxl::read_excel(file.path(dir_24, "Recomposicion_casillas_Guadalajara_2024.xlsx"), "recompuestas")
aux <- lee_see(path) |> filter(is.na(tribunal)) |>
  mutate(cas = paste0(as.integer(seccion), ifelse(tipo_casilla == "B", "B", paste0(tipo_casilla, id_casilla))),
         cero = estatus_acta == "Grupo de recuento" & total == 0,
         origen = case_when(municipio_24 == "041" & cas %in% rec$casilla ~ "recompuesta",
                            municipio_24 == "041" & cero ~ "estimada", TRUE ~ "computo")) |>
  filter(!(origen == "computo" & cero))
stopifnot(sum(aux$origen == "recompuesta") == nrow(rec), sum(aux$origen == "estimada") == 45)
partidos <- names(aux)[which(names(aux) == "pan"):(which(names(aux) == "validos") - 1)]
vv <- c(partidos, "noreg", "nulos")
de <- \(pp) partidos[sapply(strsplit(partidos, "_"), \(t) all(t %in% pp))]
bloques <- list(MC = "mc", FCxJ = de(c("pan", "pri", "prd")), SHHJ = de(c("pvem", "pt", "morena", "hagamos", "futuro")))

gdl <- aux$municipio_24 == "041"
falta <- unlist(filter(lee_see(sub("_CAS.csv$", "_MUN.csv", path)), municipio_24 == "041")[vv]) - colSums(aux[gdl, vv])
stopifnot("la recomposición no cuadra con lo que falta del cómputo" =
            sapply(names(bloques), \(b) sum(falta[bloques[[b]]]) == sum(rec[[b]])), falta >= 0)
redondea <- \(x, n) { f <- floor(x); i <- order(x - f, decreasing = TRUE)[seq_len(n - sum(f))]; f[i] <- f[i] + 1; f }
semilla <- \(o) aux |> filter(gdl, origen %in% o) |> group_by(seccion) |> summarise(across(all_of(c(vv, "total", "nominal")), sum)) |>
  filter(total / nominal >= 0.1)   # 1404: su casilla del cómputo trae 4 votos de 527; no sirve de semilla
ipf <- \(X, filas, cols) { for (k in 1:100) { X <- sweep(X, 2, ifelse(colSums(X) > 0, cols / colSums(X), 0), `*`)
                                             X <- sweep(X, 1, ifelse(rowSums(X) > 0, filas / rowSums(X), 0), `*`) }; X }

# Recompuestas: votos de la sentencia; reparto interno con semilla de su sección (o lo que falta del cómputo)
r <- which(aux$origen == "recompuesta")
rr <- rec[match(aux$cas[r], rec$casilla), ]
s24 <- semilla("computo")
S <- t(sapply(aux$seccion[r], \(s) { x <- s24[s24$seccion == s, ]; if (nrow(x)) unlist(x[vv]) + 1e-6 else falta[vv] + 1e-6 }))
X <- matrix(0, length(r), length(vv), dimnames = list(NULL, vv))
for (b in names(bloques)) {
  k <- bloques[[b]]
  X[, k] <- t(apply(ipf(S[, k, drop = FALSE], rr[[b]], falta[k]), 1, \(x) redondea(x, round(sum(x)))))
}
for (k in c("noreg", "nulos"))   # nulos y no registrados: tasa de su sección sobre los válidos de la sentencia
  X[, k] <- redondea(S[, k] / rowSums(S[, partidos]) * rr$total_coaliciones / sum(S[, k] / rowSums(S[, partidos]) * rr$total_coaliciones) * falta[k], falta[k])
aux[r, vv] <- aux[r, vv] + X

# Estimadas: participación y reparto de su sección (recompuestas incluidas) o de pm_21
e <- which(aux$origen == "estimada")
s24 <- semilla(c("computo", "recompuesta"))
pm21 <- read_rds("inst/electoral/jal/pm_21.rda") |> rename_with(~ sub("^ele_(.*)_pm_21$", "\\1", .x)) |>
  mutate(seccion = as.integer(seccion))
pm21_partidos <- intersect(c(partidos, "nulos"), names(pm21))
sm <- \(d) summarise(d, across(all_of(c(pm21_partidos, "total", "nominal")), sum))
p21 <- pm21 |> filter(municipio_21 == "041") |> sm()
m24 <- colSums(aux[gdl & aux$origen != "estimada", c(vv, "total", "nominal")])
cambio <- (m24["total"] / m24["nominal"]) / (p21$total / p21$nominal)
X <- t(sapply(e, function(i) {
  s <- aux$seccion[i]; x <- s24[s24$seccion == s, ]
  if (nrow(x)) return(unlist(x[vv]) / x$nominal * aux$nominal[i])
  s21 <- pm21 |> filter(seccion == as.integer(s)) |> sm()
  stopifnot("sección sin datos en 2024 ni en pm_21" = s21$total > 0)
  w <- m24[vv] / m24["total"]
  ajuste <- (unlist(s21[pm21_partidos]) / s21$total) / (unlist(p21[pm21_partidos]) / p21$total)
  w[pm21_partidos] <- w[pm21_partidos] * ifelse(is.finite(ajuste), ajuste, 1)   # partido sin votos en 2021: sin ajuste
  w / sum(w) * s21$total / s21$nominal * cambio * aux$nominal[i]
}))
aux[e, vv] <- as_tibble(t(apply(X, 1, \(x) redondea(x, round(sum(x))))))

aux <- aux |> mutate(validos = rowSums(across(all_of(partidos))),
                     total = if_else(origen == "computo", total, validos + noreg + nulos))

aux <- aux |>
  rename(distritol_24 = id_distrito_local, nombre_distritol_24 = cabecera_distrital_local,
         nombre_municipio_24 = municipio) |>
  mutate(estado = "14", nombre_estado = "JALISCO",
         distritol_24 = sprintf("%02d", as.integer(distritol_24)),
         seccion = sprintf("%04d", as.integer(seccion)),
         casilla = ifelse(tipo_casilla == "B", "B", paste0(tipo_casilla, id_casilla)),
         clave_casilla = sprintf("14%s%s%02d%02d", seccion, tipo_casilla, as.integer(id_casilla), as.integer(ext_contigua))) |>
  select(estado, nombre_estado, distritol_24, nombre_distritol_24, municipio_24, nombre_municipio_24, seccion,
         clave_casilla, tipo_casilla, id_casilla, ext_contigua, casilla, pan:nominal, origen) |>
  rename_with(~ paste("ele", .x, eleccion, sep = "_"), .cols = pan:nominal)

aux |> count(nchar(clave_casilla))
# Control contra el cómputo: computo + recompuesta = cómputo municipal; las estimadas quedan arriba
aux |> filter(municipio_24 == "041") |> group_by(origen) |>
  summarise(casillas = n(), across(c(ele_mc_pm_24, ele_morena_pm_24, ele_total_pm_24, ele_nominal_pm_24), sum))
stopifnot(!anyDuplicated(aux$clave_casilla))
glimpse(aux)
write_rds(aux, file = glue::glue("inst/electoral/{estado}/{eleccion}.rda"))

# Alianzas pm_24: en Jalisco 2024 las dos fueron coaliciones ("Sigamos Haciendo Historia en Jalisco" y "Fuerza y
# Corazón por Jalisco"), no candidaturas comunes. Por municipio, la coalición registró candidatura donde
# _MUNCAND.csv trae votos en su columna.
path_cand <- sub("_CAS.csv$", "_MUNCAND.csv", path)
al_pm_24 <- read_csv(path_cand, locale = locale(encoding = "latin1")) |>
  select(municipio = ID_MUNICIPIO, pan_pri_prd = PAN_PRI_PRD, pvem_pt_morena_hagamos_futuro = PVEM_PT_MORENA_HAGAMOS_FUTURO) |>
  pivot_longer(-municipio, names_to = "coaliciones", values_drop_na = TRUE) |>
  transmute(eleccion = "pm_24", estado = "14", municipio = sprintf("%03d", municipio), coaliciones,
            candidatura_comun = FALSE, nombre_estado = "JALISCO")
count(al_pm_24, coaliciones)
dir.create("inst/alianzas/jal", recursive = TRUE, showWarnings = FALSE)
write_rds(al_pm_24, "inst/alianzas/jal/pm_24.rda")

# Alianzas 2015 y 2018 ---------------------------------------------------------
# Del SEE del INE: el _MUNCAND trae una columna por coalición con votos solo donde registró candidatura. El catálogo de
# participantes las identifica como coaliciones (2015: PAN-PRD y PRI-PVEM; 2018: PAN-PRD-MC "Por Jalisco al Frente" y
# PT-Morena-ES "Juntos Haremos Historia"). En 2021 no hubo coaliciones en Jalisco: no hay archivo.
# Las siglas siguen a las bases: ES de 2018 es "pes" en pm_18 y gb_18.
dir_jal <- "~/Google Drive/Unidades compartidas/Morant Consultores/Insumos/INE/computos/Locales/JALISCO"
al_mun <- function(anio, cols) {
  read_csv(glue::glue("{dir_jal}/JAL_PEL_{anio}/AYUNTAMIENTOS_csv/{anio}_SEE_AYUN_JAL_MUNCAND.csv"),
           locale = locale(encoding = "latin1"), show_col_types = FALSE) |>
    rename_with(~ sub("^﻿", "", .x)) |>
    select(municipio = ID_MUNICIPIO, all_of(cols)) |>
    pivot_longer(-municipio, names_to = "coaliciones", values_drop_na = TRUE) |>
    transmute(eleccion = paste0("pm_", substr(anio, 3, 4)), estado = "14", municipio = sprintf("%03d", municipio),
              coaliciones, candidatura_comun = FALSE, nombre_estado = "JALISCO")
}
al_pm_15 <- al_mun(2015, c(pan_prd = "PAN_PRD", pri_pvem = "PRI_PVEM"))
al_pm_18 <- al_mun(2018, c(pan_prd_mc = "PAN_PRD_MC", pt_morena_pes = "PT_MORENA_ES"))
# Gubernatura 2018: solo coalicionó Juntos Haremos Historia (2018_SEE_GOB_JAL_DISCAND.csv trae PT_MORENA_ES y a los
# demás por separado). Contienda estatal: sin municipio.
al_gb_18 <- tibble(eleccion = "gb_18", estado = "14", coaliciones = "pt_morena_pes", candidatura_comun = FALSE,
                   nombre_estado = "JALISCO")
count(al_pm_15, coaliciones); count(al_pm_18, coaliciones)
write_rds(al_pm_15, "inst/alianzas/jal/pm_15.rda")
write_rds(al_pm_18, "inst/alianzas/jal/pm_18.rda")
write_rds(al_gb_18, "inst/alianzas/jal/gb_18.rda")
