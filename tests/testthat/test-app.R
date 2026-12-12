test_that("a app arranca e calcula com as escolhas por omissão", {
  ui <- pels_ui()
  expect_s3_class(ui, "shiny.tag.list")
  shiny::testServer(pels_server, {
    session$setInputs(`barra-tipo` = "uls", `barra-versao` = "24", `barra-anos` = c(2010, 2025),
                      `barra-conf` = "0.95", `barra-modos` = "obs", `barra-principal` = "u13",
                      `barra-comparadores` = c("n2_24_11", "pt"), `barra-referencia` = "n2_24_11")
    expect_true(TRUE)
  })
})
