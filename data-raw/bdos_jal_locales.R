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
# Las casillas que fueron a recuento y en el SEE quedaron en cero (104 en Guadalajara) también se quitan: su resultado
# solo está en el cómputo municipal (_MUN.csv) y dejarlas daría participación cero. Por eso Guadalajara suma aquí
# 739,723 votos contra 761,412 del cómputo (MC 308,021 contra 317,062; Morena 208,389 contra 214,419): el margen es el
# mismo. El JAL_AYUN_LOC_2024.csv del Drive es el PREP (64% de actas), no sirve para llenarlas.
# ponytail: en los municipios 005, 023, 099 y 118 el cómputo queda por debajo de la suma de casillas (recuentos o
# anulaciones que el SEE no marca); no se corrige aquí.
estado <- "jal"
eleccion <- "pm_24"
path <- "~/Google Drive/Unidades compartidas/Morant Consultores/Insumos/INE/computos/Locales/JALISCO/JAL_PEL_2024/AYUNTAMIENTOS_csv/2024_SEE_AYUN_JAL_CAS.csv"
aux <- read_csv(path, locale = locale(encoding = "latin1"), col_types = cols(.default = "c")) |>
  janitor::clean_names() |>
  filter(is.na(tribunal), !(estatus_acta == "Grupo de recuento" & total_votos == "0")) |>
  rename_with(~ gsub("num_votos_|cand_", "", .x), contains(c("num_votos_", "cand_"))) |>
  rename(distritol_24 = id_distrito_local, nombre_distritol_24 = cabecera_distrital_local,
         municipio_24 = id_municipio, nombre_municipio_24 = municipio,
         noreg = can_nreg, total = total_votos, nominal = lista_nominal) |>
  mutate(estado = "14", nombre_estado = "JALISCO",
         distritol_24 = sprintf("%02d", as.integer(distritol_24)),
         municipio_24 = sprintf("%03d", as.integer(municipio_24)),
         seccion = sprintf("%04d", as.integer(seccion)),
         casilla = ifelse(tipo_casilla == "B", "B", paste0(tipo_casilla, id_casilla)),
         clave_casilla = sprintf("14%s%s%02d%02d", seccion, tipo_casilla, as.integer(id_casilla), as.integer(ext_contigua)),
         across(pan:nominal, ~ as.numeric(replace_na(.x, "0")))) |>
  select(estado, nombre_estado, distritol_24, nombre_distritol_24, municipio_24, nombre_municipio_24, seccion,
         clave_casilla, tipo_casilla, id_casilla, ext_contigua, casilla, pan:nominal) |>
  rename_with(~ paste("ele", .x, eleccion, sep = "_"), .cols = pan:nominal)

aux |> count(nchar(clave_casilla))
aux |> filter(municipio_24 == "041") |> summarise(across(c(ele_mc_pm_24, ele_morena_pm_24), sum))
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
