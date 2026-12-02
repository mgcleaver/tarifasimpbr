testthat::test_that("unit: listas convertem somente a coluna de data da fonte", {
  anexos <- c("iv", "v", "vi", "viii", "ix", "x", "xi")
  tem_coluna <- TRUE
  datas <- c("06/11/2026", "2026-11-06", "46332", "-", NA, "31/02/2026",
             "25/02/2025 e 06/11/2026")
  testthat::local_mocked_bindings(
    excel_sheets = function(...) paste("Anexo", toupper(anexos)),
    read_excel = function(...) {
      dados <- tibble::tibble(
        ncm = rep("2922.50.99", length(datas)), no_ex = "-", aliquota = "10.8",
        inicio_de_vigencia = "01/03/2025", termino_de_vigencia = "-"
      )
      if (tem_coluna) dados$data_do_ato_de_inclusao <- datas
      dados
    },
    .package = "readxl"
  )
  testthat::local_mocked_bindings(obter_linha_cabecalho = function(...) 0L, .package = "tarifasimpbr")
  for (anexo in anexos) {
    testthat::expect_no_warning(resultado <- tarifasimpbr:::ler_anexo_sem_cache("mock", anexo))
    testthat::expect_identical(
      resultado$data_do_ato_de_inclusao,
      as.Date(c(rep("2026-11-06", 3), rep(NA_character_, 4))),
      info = anexo
    )
    testthat::expect_identical(tail(names(resultado), 2), c("data_do_ato_de_inclusao", "lista"))
    testthat::expect_false(any(c("data_mais_recente_dos_atos", "datas_dos_atos_texto") %in% names(resultado)))
  }
  tem_coluna <- FALSE
  for (anexo in anexos) {
    resultado <- tarifasimpbr:::ler_anexo_sem_cache("mock", anexo)
    testthat::expect_false("data_do_ato_de_inclusao" %in% names(resultado))
    testthat::expect_identical(tail(names(resultado), 1), "lista")
  }
})

testthat::test_that("unit: data multipla do XI fica ausente nas buscas sem perder o registro", {
  x <- testthat::test_path("fixtures", "anexos-xi.xlsx")
  ncm <- buscar_ncm(x, "01012900") |> dplyr::filter(.data$anexo == "xi", .data$no_ex == "002")
  ato <- buscar_ato(x, 705)
  ex <- ex_tarifarios(x) |> dplyr::filter(.data$lista == "Letec+", .data$no_ex == "002")
  testthat::expect_identical(ncm$data_do_ato, as.Date(NA_character_))
  testthat::expect_identical(ato$data_do_ato, as.Date(NA_character_))
  testthat::expect_identical(ex$data_do_ato_de_inclusao, as.Date(NA_character_))
})
