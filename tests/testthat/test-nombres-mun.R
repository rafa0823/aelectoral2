test_that("nombres_mun covers every municipality once, with accents and the INE key", {
  expect_equal(nrow(nombres_mun), nrow(claves_mun))
  expect_false(anyDuplicated(nombres_mun$municipio) > 0)
  expect_false(anyNA(nombres_mun$nombre_municipio))
  n <- setNames(nombres_mun$nombre_municipio, nombres_mun$municipio)
  expect_equal(unname(n[c("26_049", "26_055", "26_062")]), c("Hermosillo", "San Luis Río Colorado", "Álamos"))
  expect_equal(nombres_mun$clave_inegi[nombres_mun$municipio == "26_049"], "26030")
})
