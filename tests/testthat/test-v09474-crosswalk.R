test_that("the USDA to WRB lookup gives only groups of WRB 2022", {
  groups <- c("Histosol", "Anthrosol", "Technosol", "Cryosol", "Leptosol", "Solonetz", "Vertisol",
              "Solonchak", "Gleysol", "Andosol", "Podzol", "Plinthosol", "Planosol", "Stagnosol",
              "Nitisol", "Ferralsol", "Chernozem", "Kastanozem", "Phaeozem", "Umbrisol", "Durisol",
              "Gypsisol", "Calcisol", "Retisol", "Acrisol", "Lixisol", "Alisol", "Luvisol",
              "Cambisol", "Fluvisol", "Arenosol", "Regosol")
  orders <- c("Histosols", "Andisols", "Gelisols", "Spodosols", "Oxisols", "Vertisols", "Aridisols",
              "Ultisols", "Mollisols", "Alfisols", "Inceptisols", "Entisols")
  expect_true(all(usda_to_wrb_rsg(orders) %in% groups))
  expect_identical(usda_to_wrb_rsg("Mollisols", "Albolls"), "Planosol")
})
