## code to prepare `nombres_mun` dataset goes here
# Nombre oficial de cada municipio, con acentos, para la clave municipal del INE que usan las bases electorales y
# shp/mun_24 (p. ej. Sonora: Hermosillo es 26_049 en el INE y 26_030 en el INEGI).
# - Nombres: Catálogo Único de Claves Geoestadísticas del INEGI (servicio wscatgeo, una llamada por entidad).
# - Cruce: dentro de cada entidad, por nombre normalizado (sin acentos, mayúsculas, sin signos); lo que no cruza
#   exacto se resuelve con distancia de edición y se reporta para revisarlo. Lo que el INE tiene y el INEGI no (o al
#   revés) se reporta; si hace falta, se corrige en MANUAL.
library(dplyr)
devtools::load_all()

inegi <- purrr::map_dfr(sprintf("%02d", 1:32), \(e) {
  h <- curl::new_handle(httpheader = "Accept: application/json")
  r <- curl::curl_fetch_memory(paste0("https://gaia.inegi.org.mx/wscatgeo/v2/mgem/", e), handle = h)
  stopifnot(r$status_code == 200)
  jsonlite::fromJSON(rawToChar(r$content))$datos |> transmute(estado = cve_ent, clave_inegi = cvegeo, nombre = nomgeo)
})

# Algunos nombres de la cartografía vienen en UTF-8 leído como latin1 ("PEÃ\u0091ON"): se reparan
repara <- \(x) { m <- grepl("Ã", x); y <- x; y[m] <- iconv(x[m], "UTF-8", "latin1"); Encoding(y[m]) <- "UTF-8"; y }
ine <- purrr::map_dfr(diccionario$abreviatura, \(e) leer_shp("mun_24", e) |> sf::st_drop_geometry()) |>
  transmute(estado = substr(municipio_24, 1, 2), municipio = municipio_24, nombre_ine = repara(nombre_municipio_24)) |>
  distinct() |> as_tibble()

norm <- \(x) x |> stringi::stri_trans_general("Latin-ASCII") |> toupper() |>
  gsub("\\bDR\\.? ", "DOCTOR ", x = _) |> gsub("\\bGRAL\\.? ", "GENERAL ", x = _) |> gsub("^H\\.? ", "HEROICA ", x = _) |>
  gsub("[^A-Z ]", " ", x = _) |> gsub(" +", " ", x = _) |> trimws()

# Correcciones a mano: clave INE -> clave INEGI, para los que no cruzan por nombre (ver la salida de abajo)
# (Villa de Pozos, SLP 24059, es municipio nuevo y aún no está en shp/mun_24.)
# ponytail: los homónimos de Oaxaca (San Juan y San Pedro Mixtepec) se asignan en el orden de sus claves; el nombre es el
# mismo, así que solo la clave INEGI podría quedar cruzada. Verificar con población si algún día se usa esa clave.
MANUAL <- c(`08_056` = "08056",   # Rosario -> Valle del Rosario
            `10_006` = "10006",   # Simón Bolívar -> General Simón Bolívar
            `20_059` = "20059",   # Heroica Ciudad de Miahuatlán de Porfirio Díaz
            `20_208` = "20208", `20_209` = "20209", `20_316` = "20318", `20_317` = "20319",
            `20_459` = "20459",   # Villa de Santiago Chazumba
            `20_549` = "20549",   # Heroica Villa Tezoatlán de Segura y Luna...
            `23_008` = "23008")   # Solidaridad: el INEGI ya la registra como Playa del Carmen

ig <- inegi |> mutate(k = norm(nombre)) |> add_count(estado, k, name = "rep")
cruce <- ine |> mutate(k = norm(nombre_ine)) |> add_count(estado, k, name = "rep_ine") |>
  left_join(ig |> filter(rep == 1) |> select(estado, k, clave_inegi), by = c("estado", "k")) |>
  mutate(clave_inegi = ifelse(rep_ine == 1, clave_inegi, NA))
libres <- \(e) ig |> filter(estado == e, !clave_inegi %in% na.omit(cruce$clave_inegi))
# 1) el nombre INE es el inicio del INEGI ("CINTALAPA" -> "Cintalapa de Figueroa") o al revés, sin ambigüedad
# 2) distancia de edición de hasta 35% del largo
busca <- function(e, k) {
  c <- libres(e); if (!nrow(c)) return(NA_character_)
  pre <- c$clave_inegi[startsWith(c$k, paste0(k, " ")) | startsWith(k, paste0(c$k, " ")) | c$k == paste("EL", k) | k == paste("EL", c$k)]
  if (length(pre) == 1) return(pre)
  d <- adist(k, c$k)[1, ]
  if (min(d) <= 0.35 * nchar(k) && sum(d == min(d)) == 1) c$clave_inegi[which.min(d)] else NA_character_
}
aprox <- cruce |> filter(is.na(clave_inegi), !municipio %in% names(MANUAL)) |> rowwise() |>
  mutate(clave_inegi = busca(estado, k)) |> ungroup()
cruce <- cruce |> rows_update(aprox |> select(municipio, clave_inegi), by = "municipio") |>
  mutate(clave_inegi = coalesce(unname(MANUAL[municipio]), clave_inegi))

cat("Cruzados por distancia de edición (revisar):\n")
print(aprox |> left_join(inegi |> select(clave_inegi, nombre), by = "clave_inegi") |> select(municipio, nombre_ine, nombre), n = Inf, width = 200)
cat("Sin cruce:\n"); print(cruce |> filter(is.na(clave_inegi)) |> select(municipio, nombre_ine), n = Inf)
cat("INEGI sin clave INE:\n"); print(as_tibble(inegi) |> filter(!clave_inegi %in% cruce$clave_inegi), n = Inf)
stopifnot(!anyDuplicated(na.omit(cruce$clave_inegi)), !anyDuplicated(cruce$municipio), !anyNA(cruce$clave_inegi))

nombres_mun <- cruce |> left_join(inegi |> select(clave_inegi, nombre), by = "clave_inegi") |>
  transmute(municipio, clave_inegi, nombre_municipio = coalesce(nombre, tools::toTitleCase(tolower(nombre_ine)))) |>
  arrange(municipio)
usethis::use_data(nombres_mun, overwrite = TRUE)
