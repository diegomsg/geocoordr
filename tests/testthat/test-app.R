# =============================================================================
# Teste de integração: o app completo (app.R) monta e converte
# =============================================================================

test_that("o app completo monta e devolve resultado", {
  skip_if_not(requireNamespace("DT", quietly = TRUE))

  pasta <- getwd()
  setwd(GC_ROOT)
  on.exit(setwd(pasta), add = TRUE)

  env <- new.env(parent = globalenv())
  suppressWarnings(suppressMessages(
    sys.source(file.path(GC_ROOT, "app.R"), envir = env)
  ))
  expect_s3_class(env$ui, "bslib_page")
  expect_true(is.function(env$server))
  expect_match(as.character(env$ui), "Informe as coordenadas")

  shiny::testServer(env$server, {
    session$setInputs(
      `input-tipo` = "utm",
      `input-coords` = paste(
        "P1 24S 713110.66 8793023.16",
        "P2 24S 713550.20 8793023.16",
        "P3 24S 713550.20 8793423.16",
        "P4 24S 713110.66 8793423.16",
        sep = "\n"
      ),
      `input-datum` = "SIRGAS2000",
      `input-zona` = "",
      `input-dec_sep` = "auto",
      `input-ordem_utm` = "auto",
      `input-ordem_geo` = "auto",
      `input-poligono` = TRUE
    )
    session$flushReact()

    tabela <- output$`resultados-tabela`
    expect_true(grepl("P1", tabela))
    expect_true(grepl("8793023", tabela))

    resumo <- paste(as.character(output$`resultados-resumo`), collapse = "")
    expect_match(resumo, "EPSG:31984")

    faixa <- paste(as.character(output$`resultados-faixa_resumo`), collapse = "")
    expect_match(faixa, "17,5816 ha|175.816")
  })
})

test_that("o app completo converte uma poligonal por distância e ângulo", {
  skip_if_not(requireNamespace("DT", quietly = TRUE))

  pasta <- getwd()
  setwd(GC_ROOT)
  on.exit(setwd(pasta), add = TRUE)

  env <- new.env(parent = globalenv())
  suppressWarnings(suppressMessages(
    sys.source(file.path(GC_ROOT, "app.R"), envir = env)
  ))

  shiny::testServer(env$server, {
    session$setInputs(
      `input-tipo` = "traverse",
      `input-coords` = gc_examples$poligonal,
      `input-datum` = "SIRGAS2000",
      `input-zona` = "",
      `input-dec_sep` = "auto",
      `input-ordem_utm` = "auto",
      `input-ordem_geo` = "auto",
      `input-angulo_ref` = "azimute",
      `input-poligono` = TRUE
    )
    session$flushReact()

    tabela <- output$`resultados-tabela`
    expect_true(grepl("Método", tabela))
    expect_true(grepl("Azimute", tabela))
    expect_true(grepl("713550", tabela))

    lados <- output$`resultados-lados`
    expect_true(grepl("Ângulo informado", lados))
    expect_true(grepl("Azimute calculado", lados))

    fechamento <- paste(as.character(output$`resultados-fechamento_lados`),
                        collapse = "")
    expect_match(fechamento, "Fechamento da poligonal")

    resumo <- paste(as.character(output$`resultados-resumo`), collapse = "")
    expect_match(resumo, "Poligonal com 4 lados")

    faixa <- paste(as.character(output$`resultados-faixa_resumo`), collapse = "")
    expect_match(faixa, "17,5816 ha|175.816")
  })
})

test_that("issue #3: poligonal copiada de planilha converte ao clicar em Converter", {
  skip_if_not(requireNamespace("DT", quietly = TRUE))

  pasta <- getwd()
  setwd(GC_ROOT)
  on.exit(setwd(pasta), add = TRUE)

  env <- new.env(parent = globalenv())
  suppressWarnings(suppressMessages(
    sys.source(file.path(GC_ROOT, "app.R"), envir = env)
  ))

  shiny::testServer(env$server, {
    session$setInputs(
      `input-tipo` = "traverse",
      `input-coords` = paste(
        "1\t705247,2814\t8796163,0564",
        "2\t355,920\t266° 18' 28\"",
        "3\t20,080\t351° 16' 46\"",
        "4\t355,930\t86° 17' 01\"",
        sep = "\n"
      ),
      `input-datum` = "SAD69",
      `input-zona` = "24S",
      `input-dec_sep` = ",",
      `input-ordem_utm` = "auto",
      `input-ordem_geo` = "auto",
      `input-angulo_ref` = "azimute",
      `input-poligono` = TRUE,
      `input-converter` = 0
    )
    session$flushReact()

    tabela <- output$`resultados-tabela`
    expect_true(grepl("705208", tabela))
    expect_true(grepl("Azimute", tabela))
    expect_true(grepl("355.92", tabela))

    # o botão força uma nova conversão e o resultado continua visível
    session$setInputs(`input-converter` = 1)
    session$flushReact()
    tabela <- output$`resultados-tabela`
    expect_true(grepl("705208", tabela))
    expect_true(grepl("355.92", tabela))

    resumo <- paste(as.character(output$`resultados-resumo`), collapse = "")
    expect_match(resumo, "Poligonal com 3 lados")

    expect_null(output$`resultados-alerta_erros`)
  })
})

test_that("erros de leitura aparecem no topo dos resultados, sem esconder a aba", {
  skip_if_not(requireNamespace("DT", quietly = TRUE))

  pasta <- getwd()
  setwd(GC_ROOT)
  on.exit(setwd(pasta), add = TRUE)

  env <- new.env(parent = globalenv())
  suppressWarnings(suppressMessages(
    sys.source(file.path(GC_ROOT, "app.R"), envir = env)
  ))

  shiny::testServer(env$server, {
    session$setInputs(
      `input-tipo` = "utm",
      # planilha com rótulo numérico e sem zona: a linha não pode ser lida
      `input-coords` = "1\t705247,2814\t8796163,0564",
      `input-datum` = "SAD69",
      `input-zona` = "",
      `input-dec_sep` = ",",
      `input-ordem_utm` = "auto",
      `input-ordem_geo` = "auto",
      `input-poligono` = TRUE
    )
    session$flushReact()

    alerta <- paste(as.character(output$`resultados-alerta_erros`), collapse = "")
    expect_match(alerta, "Não foi possível converter as coordenadas")
    expect_match(alerta, "zona UTM")
    expect_match(alerta, "Verificações")
  })
})

test_that("issue #4: planilha colada no campo de texto (sem tabulação) converte", {
  skip_if_not(requireNamespace("DT", quietly = TRUE))

  pasta <- getwd()
  setwd(GC_ROOT)
  on.exit(setwd(pasta), add = TRUE)

  env <- new.env(parent = globalenv())
  suppressWarnings(suppressMessages(
    sys.source(file.path(GC_ROOT, "app.R"), envir = env)
  ))

  shiny::testServer(env$server, {
    session$setInputs(
      `input-tipo` = "utm",
      # seleção do Excel que chegou ao campo de texto com espaços no lugar das
      # tabulações e com o cabeçalho da planilha na primeira linha
      `input-coords` = paste(
        "Ponto Zona E N",
        "1 24S 713110,66 8793023,16",
        "2 24S 713550,20 8793023,16",
        "3 24S 713550,20 8793423,16",
        "4 24S 713110,66 8793423,16",
        sep = "\n"
      ),
      `input-datum` = "SIRGAS2000",
      `input-zona` = "",
      `input-dec_sep` = ",",
      `input-ordem_utm` = "auto",
      `input-ordem_geo` = "auto",
      `input-poligono` = TRUE
    )
    session$flushReact()

    tabela <- output$`resultados-tabela`
    expect_match(tabela, "\\[\"1\",\"2\",\"3\",\"4\"\\]", perl = TRUE)
    expect_true(grepl("713110.66", tabela))
    expect_true(grepl("8793423.16", tabela))

    expect_null(output$`resultados-alerta_erros`)

    faixa <- paste(as.character(output$`resultados-faixa_resumo`), collapse = "")
    expect_match(faixa, "17,5816 ha|175.816")

    verificacoes <- paste(as.character(output$`resultados-verificacoes`),
                          collapse = "")
    expect_match(verificacoes, "planilha|r[oó]tulo")
  })
})
