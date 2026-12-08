# =============================================================================
# Testes ponta a ponta no navegador (shinytest2)
#
# Diferente dos testes de módulo com shiny::testServer (test-modules.R,
# test-app.R), aqui o app roda de verdade em um Chrome/Chromium: os campos são
# preenchidos, os botões são clicados, as abas trocam e os arquivos são
# baixados. Assim verificamos o que o usuário vê — JavaScript, DT, bslib,
# downloads e mensagens —, não apenas os reactives do servidor.
#
# Requisitos: shinytest2, chromote e Chrome/Chromium.
# Sem navegador, estes testes são pulados (ver helper-shinytest2.R).
# =============================================================================

gc_e2e_utm_coords <- function() {
  paste(
    "P1 24S 713110.66 8793023.16",
    "P2 24S 713550.20 8793023.16",
    "P3 24S 713550.20 8793423.16",
    "P4 24S 713110.66 8793423.16",
    sep = "\n"
  )
}

test_that("shinytest2: quadrilátero UTM converte e mostra área, EPSG e tabela", {
  skip_if_not_installed("DT")
  app <- local_gc_e2e_app("e2e-utm")

  gc_e2e_inputs(
    app,
    `input-tipo` = "utm",
    `input-coords` = gc_e2e_utm_coords(),
    `input-datum` = "SIRGAS2000",
    `input-zona` = "",
    `input-dec_sep` = "auto",
    `input-ordem_utm` = "auto",
    `input-ordem_geo` = "auto",
    `input-poligono` = TRUE
  )

  # a contagem é atualizada enquanto o usuário digita
  expect_match(app$get_text("#input-contador"),
               "4 linhas prontas para converter", fixed = TRUE)

  # faixa de resumo: área, perímetro e EPSG sem precisar abrir outra aba
  expect_true(gc_e2e_visible(app, "#resultados-faixa_resumo"))
  faixa <- gc_e2e_output(app, "resultados-faixa_resumo")
  expect_match(faixa, "17,5816 ha", fixed = TRUE)
  expect_match(faixa, "1.679,08 m", fixed = TRUE)
  expect_match(faixa, "EPSG:31984", fixed = TRUE)

  # resumo detalhado
  resumo <- gc_e2e_output(app, "resultados-resumo")
  expect_match(resumo, "SIRGAS 2000", fixed = TRUE)
  expect_match(resumo, "EPSG:31984", fixed = TRUE)

  # tabela DT realmente desenhada no navegador, com a formatação pt-BR
  tabela <- gc_e2e_table_text(app, 4)
  expect_match(tabela, "P1", fixed = TRUE)
  expect_match(tabela, "P4", fixed = TRUE)
  expect_match(tabela, "713.110,660", fixed = TRUE)
  expect_match(tabela, "8.793.423,160", fixed = TRUE)
  expect_match(tabela, "24S", fixed = TRUE)

  expect_false(gc_e2e_has_error_alert(app))
  expect_match(gc_e2e_output(app, "resultados-badge"),
               "sem problemas", fixed = TRUE)

  # nenhum input/output duplicado na página
  app$expect_unique_names()
})

test_that("shinytest2: issue #3, planilha com rótulo numérico e botão Converter", {
  skip_if_not_installed("DT")
  app <- local_gc_e2e_app("e2e-issue-3")

  gc_e2e_inputs(
    app,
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
    `input-poligono` = TRUE
  )

  resumo <- gc_e2e_output(app, "resultados-resumo")
  expect_match(resumo, "Poligonal com 3 lados", fixed = TRUE)

  tabela <- gc_e2e_table_text(app, 3)
  expect_match(tabela, "Azimute", fixed = TRUE)
  expect_match(tabela, "705.208,687", fixed = TRUE)
  expect_match(tabela, "355,920", fixed = TRUE)
  expect_false(gc_e2e_has_error_alert(app))

  # o botão força uma nova conversão com os mesmos dados
  app$click("input-converter")
  app$wait_for_idle()

  expect_match(gc_e2e_output(app, "resultados-resumo"),
               "Poligonal com 3 lados", fixed = TRUE)
  expect_match(gc_e2e_table_text(app, 3), "705.208,687", fixed = TRUE)
  expect_false(gc_e2e_has_error_alert(app))
})

test_that("shinytest2: issue #4, planilha colada sem tabulação e com cabeçalho", {
  skip_if_not_installed("DT")
  app <- local_gc_e2e_app("e2e-issue-4")

  gc_e2e_inputs(
    app,
    `input-tipo` = "utm",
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

  tabela <- gc_e2e_table_text(app, 4)
  expect_match(tabela, "713.110,660", fixed = TRUE)
  expect_match(tabela, "8.793.423,160", fixed = TRUE)
  expect_false(gc_e2e_has_error_alert(app))

  faixa <- gc_e2e_output(app, "resultados-faixa_resumo")
  expect_match(faixa, "17,5816 ha", fixed = TRUE)

  # o cabeçalho foi ignorado e isso é explicado nas verificações
  verificacoes <- gc_e2e_output(app, "resultados-verificacoes")
  expect_match(verificacoes, "Linha sem números ignorada", fixed = TRUE)
  expect_match(verificacoes, "planilha|r[oó]tulo")
})

test_that("shinytest2: erro de leitura aparece no topo do painel de resultados", {
  skip_if_not_installed("DT")
  app <- local_gc_e2e_app("e2e-erro")

  gc_e2e_inputs(
    app,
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

  expect_true(gc_e2e_has_error_alert(app))
  alerta <- gc_e2e_output(app, "resultados-alerta_erros")
  expect_match(alerta, "Não foi possível converter as coordenadas", fixed = TRUE)
  expect_match(alerta, "não diz a zona UTM", fixed = TRUE)
  expect_match(alerta, "Verificações", fixed = TRUE)

  # o alerta fica acima das abas, sem esconder o painel de resultados
  acima_das_abas <- app$get_js(
    "(function(){
       var a = document.querySelector('#resultados-alerta_erros');
       var t = document.querySelector('#resultados-abas');
       return !!(a && t && (a.compareDocumentPosition(t) &
         Node.DOCUMENT_POSITION_FOLLOWING));
     })()"
  )
  expect_true(acima_das_abas)
  expect_true(gc_e2e_visible(app, "#resultados-abas"))
})

test_that("shinytest2: exemplo de poligonal preenche o formulário, converte e limpa", {
  skip_if_not_installed("DT")
  app <- local_gc_e2e_app("e2e-exemplo")

  app$click("input-ex_poligonal")
  app$wait_for_idle()

  expect_equal(app$get_value(input = "input-tipo"), "traverse")
  expect_match(app$get_value(input = "input-coords"), "439,54 m", fixed = TRUE)
  expect_equal(app$get_value(input = "input-angulo_ref"), "azimute")

  resumo <- gc_e2e_output(app, "resultados-resumo")
  expect_match(resumo, "Poligonal com 4 lados", fixed = TRUE)
  expect_false(gc_e2e_has_error_alert(app))

  # aba Lados: distâncias e azimutes calculados
  gc_e2e_results_tab(app, "Lados")
  lados <- gc_e2e_output(app, "resultados-lados")
  expect_match(lados, "Azimute calculado", fixed = TRUE)
  expect_match(gc_e2e_dt_text(app, "#resultados-lados", 4), "439,540", fixed = TRUE)

  # aba Verificações: o painel continua acessível
  gc_e2e_results_tab(app, "Verificações")
  expect_match(gc_e2e_output(app, "resultados-verificacoes"),
               "O que foi conferido", fixed = TRUE)

  # Limpar zera a entrada e o resultado
  app$click("input-limpar")
  app$wait_for_idle()
  expect_equal(app$get_value(input = "input-coords"), "")
  expect_match(app$get_text("#input-contador"),
               "Nenhuma linha com coordenadas ainda.", fixed = TRUE)
  expect_match(gc_e2e_output(app, "resultados-resumo"),
               "Sem dados para resumir.", fixed = TRUE)
  expect_false(gc_e2e_has_error_alert(app))
})

test_that("shinytest2: aba Exportar entrega CSV, GeoJSON, KML e relatório", {
  skip_if_not_installed("DT")
  app <- local_gc_e2e_app("e2e-exportar")

  gc_e2e_inputs(
    app,
    `input-tipo` = "utm",
    `input-coords` = gc_e2e_utm_coords(),
    `input-datum` = "SIRGAS2000",
    `input-zona` = "",
    `input-dec_sep` = "auto",
    `input-poligono` = TRUE
  )

  # os downloads só são renderizados quando a aba fica visível
  gc_e2e_results_tab(app, "Exportar")
  expect_true(gc_e2e_visible(app, "#resultados-export-csv_br"))

  # CSV padrão brasileiro
  csv <- gc_e2e_download(app, "resultados-export-csv_br")
  expect_match(basename(csv), "^geocoordR-[0-9]{8}-[0-9]{6}[.]csv$")
  csv_txt <- paste(readLines(csv, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(csv_txt, "Ponto;Latitude;Longitude", fixed = TRUE)
  expect_match(csv_txt, "713110,66", fixed = TRUE)
  expect_match(csv_txt, "31984", fixed = TRUE)

  # GeoJSON válido, com pontos e o polígono
  geojson_arq <- gc_e2e_download(app, "resultados-export-geojson")
  geojson <- jsonlite::fromJSON(geojson_arq, simplifyVector = FALSE)
  expect_equal(geojson$type, "FeatureCollection")
  expect_gte(length(geojson$features), 5L)
  tipos <- vapply(
    geojson$features,
    function(f) f$geometry$type %||% "",
    character(1)
  )
  expect_true("Point" %in% tipos)
  expect_true("Polygon" %in% tipos)

  # KML abre no Google Earth
  kml_arq <- gc_e2e_download(app, "resultados-export-kml")
  kml_txt <- paste(readLines(kml_arq, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(kml_txt, "<kml", fixed = TRUE)
  expect_match(kml_txt, "<coordinates>", fixed = TRUE)

  # relatório técnico com datum, zona e EPSG
  meta_arq <- gc_e2e_download(app, "resultados-export-meta_txt")
  meta_txt <- paste(readLines(meta_arq, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(meta_txt, "EPSG", fixed = TRUE)
  expect_match(meta_txt, "31984", fixed = TRUE)
  expect_match(meta_txt, "SIRGAS 2000", fixed = TRUE)
})

test_that("shinytest2: páginas Ajuda e Sobre abrem na barra superior", {
  app <- local_gc_e2e_app("e2e-paginas")

  gc_e2e_nav(app, "Ajuda")
  ajuda <- gc_e2e_page_text(app)
  expect_match(ajuda, "Como usar o geocoordR", fixed = TRUE)
  expect_match(ajuda, "Em três passos", fixed = TRUE)

  gc_e2e_nav(app, "Sobre")
  sobre <- gc_e2e_page_text(app)
  expect_match(sobre, "Sobre o geocoordR", fixed = TRUE)
  expect_match(sobre, "Limitações conhecidas", fixed = TRUE)

  # voltar para a página de conversão mantém o app utilizável
  gc_e2e_nav(app, "Converter")
  expect_true(gc_e2e_visible(app, "#input-coords"))
})
