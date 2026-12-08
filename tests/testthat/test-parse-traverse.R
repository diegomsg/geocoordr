# =============================================================================
# Testes: poligonal por distância e ângulo
#
# Formato: primeiro vértice com coordenadas absolutas e os demais por
# distância + ângulo (azimute, rumo, ângulo da ré ou deflexão).
# =============================================================================

traverse_azimutes <- paste(
  "P1 24S 713110.66 8793023.16",
  "P2 439,54 m 90°00'00\"",
  "P3 400,00 m AZ 0°00'00\"",
  "P4 439,54 m 270°00'00\"",
  "P1 400,00 m 180°00'00\"",
  sep = "\n"
)

test_that("poligonal com azimutes reconstrói o quadrado conhecido", {
  r <- gc_convert(traverse_azimutes, type = "traverse", angle_ref = "azimute")
  expect_true(r$ok)
  expect_equal(nrow(r$points), 4L)
  expect_equal(r$points$e, c(713110.66, 713550.20, 713550.20, 713110.66),
               tolerance = 1e-6)
  expect_equal(r$points$n, c(8793023.16, 8793023.16, 8793423.16, 8793423.16),
               tolerance = 1e-6)
  expect_equal(r$summary$perimeter_m, 2 * (439.54 + 400), tolerance = 0.02)
  expect_equal(r$summary$area_m2, 439.54 * 400, tolerance = 0.5)
  expect_true(isTRUE(r$summary$poligonal))
  expect_equal(r$summary$poligonal_lados, 4L)
  expect_true(isTRUE(r$summary$poligonal_fechada))
  expect_equal(r$summary$fechamento_m, 0, tolerance = 1e-6)
  expect_equal(nrow(r$traverse$legs), 4L)
  expect_equal(r$traverse$legs$metodo, rep("azimute", 4))
  expect_equal(r$traverse$legs$azimute, c(90, 0, 270, 180), tolerance = 1e-9)
})

test_that("o fechamento usa o primeiro vértice, sem duplicá-lo", {
  p <- gc_parse_coordinates(traverse_azimutes, type = "traverse")
  expect_equal(nrow(p$points), 4L)
  expect_equal(p$points$ponto, c("P1", "P2", "P3", "P4"))
  expect_true(p$traverse$legs$fechamento[4])
  expect_equal(p$traverse$fechamento$calculado_e, 713110.66, tolerance = 1e-6)
  expect_equal(p$traverse$fechamento$calculado_n, 8793023.16, tolerance = 1e-6)
})

test_that("erro de fechamento é calculado e avisado", {
  # última distância 410 em vez de 400: sobram 10 m no fechamento
  txt <- paste(
    "P1 24S 713110.66 8793023.16",
    "P2 439,54 m 90°",
    "P3 400,00 m 0°",
    "P4 439,54 m 270°",
    "P1 410,00 m 180°",
    sep = "\n"
  )
  r <- gc_parse_coordinates(txt, type = "traverse")
  expect_equal(r$traverse$fechamento$linear, 10, tolerance = 1e-6)
  expect_true("poligonal_fechamento_grande" %in% gc_codes(r$issues))
  expect_match(gc_texts(r$issues), "fechamento")
})

test_that("sem o lado de fechamento não há erro de fechamento", {
  txt <- paste(
    "P1 24S 713110.66 8793023.16",
    "P2 439,54 m 90°",
    "P3 400,00 m 0°",
    "P4 439,54 m 270°",
    sep = "\n"
  )
  p <- gc_parse_coordinates(txt, type = "traverse")
  expect_null(p$traverse$fechamento)
  r <- gc_convert(txt, type = "traverse")
  expect_false(isTRUE(r$summary$poligonal_fechada))
  expect_true(is.na(r$summary$fechamento_m))
  expect_equal(r$summary$area_m2, 439.54 * 400, tolerance = 0.5)
})

test_that("rumos são convertidos nos quatro quadrantes", {
  txt <- paste(
    "P1 24S 713110.66 8793023.16",
    "P2 100 R 45° NE",
    "P3 100 R 45° SE",
    "P4 100 R 45° SO",
    "P5 100 R 45° NO",
    sep = "\n"
  )
  p <- gc_parse_coordinates(txt, type = "traverse")
  expect_false(gc_has_error(p$issues))
  expect_equal(p$points$metodo[-1], rep("rumo", 4))
  expect_equal(p$traverse$legs$azimute, c(45, 135, 225, 315), tolerance = 1e-9)
  expect_equal(gc_rumo_to_azimuth(45, "NE"), 45)
  expect_equal(gc_rumo_to_azimuth(45, "SE"), 135)
  expect_equal(gc_rumo_to_azimuth(45, "SW"), 225)
  expect_equal(gc_rumo_to_azimuth(45, "NW"), 315)
  # rumo escrito como "N 45° E"
  expect_equal(gc_extract_quadrant("P2 100 N 45° E")$quadrant, "NE")
})

test_that("rumo sem quadrante e acima de 90° geram erro", {
  sem_q <- gc_parse_coordinates(
    "P1 24S 713110.66 8793023.16\nP2 100 m 45°",
    type = "traverse", angle_ref = "rumo"
  )
  expect_equal(gc_codes(sem_q$issues)[1], "poligonal_rumo_sem_quadrante")
  expect_match(gc_texts(sem_q$issues), "NE")

  acima <- gc_parse_coordinates(
    "P1 24S 713110.66 8793023.16\nP2 100 m 145° NE",
    type = "traverse"
  )
  expect_true("poligonal_rumo_acima_de_90" %in% gc_codes(acima$issues))
})

test_that("ângulo horizontal com visada de ré (ré na primeira linha)", {
  txt <- paste(
    "P1 24S 713110.66 8793023.16 ré 270°",
    "P2 439,54 m 180°",
    "P3 400,00 m 90°",
    "P4 439,54 m 90°",
    "P1 400,00 m 90°",
    sep = "\n"
  )
  r <- gc_convert(txt, type = "traverse", angle_ref = "angulo_re")
  expect_true(r$ok)
  expect_equal(r$traverse$re_azimute, 270)
  expect_equal(r$traverse$legs$azimute, c(90, 0, 270, 180), tolerance = 1e-9)
  expect_equal(r$summary$area_m2, 439.54 * 400, tolerance = 0.5)
  expect_equal(r$summary$fechamento_m, 0, tolerance = 1e-6)
})

test_that("a ré pode vir em uma linha própria", {
  txt <- paste(
    "Ré 270°",
    "P1 24S 713110.66 8793023.16",
    "P2 439,54 m 180°",
    "P3 400,00 m 90°",
    sep = "\n"
  )
  p <- gc_parse_coordinates(txt, type = "traverse", angle_ref = "angulo_re")
  expect_false(gc_has_error(p$issues))
  expect_equal(p$traverse$re_azimute, 270)
  expect_equal(p$points$e[2], 713550.20, tolerance = 1e-6)
  expect_equal(p$points$n[3], 8793423.16, tolerance = 1e-6)
})

test_that("sem ré no primeiro lado o app explica o que fazer", {
  txt <- paste(
    "P1 24S 713110.66 8793023.16",
    "P2 100 m 180°",
    sep = "\n"
  )
  p <- gc_parse_coordinates(txt, type = "traverse", angle_ref = "angulo_re")
  expect_equal(gc_codes(p$issues)[1], "poligonal_sem_re")
  expect_match(gc_texts(p$issues), "ré")
})

test_that("deflexão usa o prolongamento do lado anterior", {
  txt <- paste(
    "P1 24S 713110.66 8793023.16",
    "P2 400 m 90° AZ",
    "P3 400 m 90° D",
    "P4 400 m 90° D",
    "P1 400 m 90° D",
    sep = "\n"
  )
  p <- gc_parse_coordinates(txt, type = "traverse", angle_ref = "deflexao")
  expect_false(gc_has_error(p$issues))
  expect_equal(p$traverse$legs$azimute, c(90, 180, 270, 0), tolerance = 1e-9)
  expect_equal(p$traverse$fechamento$linear, 0, tolerance = 1e-6)
})

test_that("primeiro vértice geográfico é projetado e os lados somados em UTM", {
  txt <- paste(
    "P1 15°47'38\"S 47°52'58\"O",
    "P2 100 m 90°",
    "P3 100 m 0°",
    "P4 100 m 270°",
    "P1 100 m 180°",
    sep = "\n"
  )
  r <- gc_convert(txt, type = "traverse")
  expect_true(r$ok)
  expect_equal(nrow(r$points), 4L)
  expect_equal(r$points$zona, rep(23L, 4))
  expect_equal(r$points$hemisferio, rep("S", 4))
  expect_equal(r$summary$area_m2, 10000, tolerance = 0.01)
  expect_equal(r$summary$fechamento_m, 0, tolerance = 1e-6)
  expect_equal(r$points$e[2] - r$points$e[1], 100, tolerance = 1e-6)
})

test_that("o modo automático reconhece a poligonal e não confunde com listas", {
  expect_true(gc_looks_like_traverse(traverse_azimutes))
  expect_true(gc_looks_like_traverse(paste(
    "Ré 270°", "P1 24S 713110.66 8793023.16", "P2 100 m 90°", sep = "\n"
  )))
  expect_false(gc_looks_like_traverse(paste(
    "P1 24S 713110.66 8793023.16",
    "P2 24S 713550.20 8793023.16",
    sep = "\n"
  )))
  expect_false(gc_looks_like_traverse(paste(
    "-15.793889, -47.882778",
    "-15.793889, -47.878333",
    sep = "\n"
  )))
  expect_false(gc_looks_like_traverse(paste(
    "15°47'38\"S 47°52'58\"O",
    "15°47'38\"S 47°52'42\"O",
    sep = "\n"
  )))
  # duas linhas com distância e ângulo decimal, sem símbolo: só no tipo explícito
  expect_false(gc_looks_like_traverse(paste(
    "P1 24S 713110.66 8793023.16",
    "P2 100 45",
    sep = "\n"
  )))

  auto <- gc_parse_coordinates(traverse_azimutes, type = "auto")
  expect_equal(nrow(auto$points), 4L)
  expect_false(is.null(auto$traverse))
})

test_that("ângulos decimais sem símbolo são aceitos no tipo explícito", {
  txt <- paste(
    "P1 24S 713110.66 8793023.16",
    "P2 100 45",
    "P3 100 0",
    "P4 100 315",
    sep = "\n"
  )
  p <- gc_parse_coordinates(txt, type = "traverse")
  expect_false(gc_has_error(p$issues))
  expect_equal(p$traverse$legs$distancia, c(100, 100, 100))
  expect_equal(p$traverse$legs$azimute, c(45, 0, 315))
  expect_true("poligonal_ordem_assumida" %in% gc_codes(p$issues))
})

test_that("distâncias com unidade, km e marcadores de distância", {
  expect_equal(gc_parse_traverse_leg("P2 dist 100,00 m; az 45°30'")$leg$distancia, 100)
  expect_equal(gc_parse_traverse_leg("P2 0,1 km 90°")$leg$distancia, 100)
  expect_equal(gc_parse_traverse_leg("P2 439,54m 90°")$leg$distancia, 439.54)
  leg <- gc_parse_traverse_leg("P2 100,00 m 45:30:00")$leg
  expect_equal(leg$angulo, 45.5, tolerance = 1e-9)
  leg2 <- gc_parse_traverse_leg("P2 100,00 m 45d30m00s")$leg
  expect_equal(leg2$angulo, 45.5, tolerance = 1e-9)
})

test_that("marcadores e quadrante prevalecem sobre o padrão do painel", {
  leg <- gc_parse_traverse_leg("P2 100 m RÉ 120°30'", angle_ref = "azimute")
  expect_equal(leg$leg$metodo, "angulo_re")
  expect_true("poligonal_marcador_prevalecente" %in% gc_codes(leg$issues))

  leg2 <- gc_parse_traverse_leg("P2 100 m 45° NE", angle_ref = "azimute")
  expect_equal(leg2$leg$metodo, "rumo")
  expect_equal(leg2$leg$azimute, 45)
  expect_true("poligonal_quadrante_prevalece" %in% gc_codes(leg2$issues))
})

test_that("tipo de ângulo assumido gera aviso", {
  p <- gc_parse_coordinates(
    "P1 24S 713110.66 8793023.16\nP2 100 m 45°",
    type = "traverse", angle_ref = "auto"
  )
  expect_true("poligonal_angulo_assumido" %in% gc_codes(p$issues))
  expect_equal(p$points$metodo[2], "azimute")
})

test_that("erros de leitura da poligonal trazem linha e sugestão", {
  poucas <- gc_parse_coordinates("P1 24S 713110.66 8793023.16", type = "traverse")
  expect_equal(gc_codes(poucas$issues)[1], "poligonal_poucas_linhas")

  sem_dist <- gc_parse_coordinates(
    "P1 24S 713110.66 8793023.16\nP2 45°",
    type = "traverse"
  )
  expect_true("poligonal_distancia_ausente" %in% gc_codes(sem_dist$issues))

  dist_zero <- gc_parse_coordinates(
    "P1 24S 713110.66 8793023.16\nP2 0 m 45°",
    type = "traverse"
  )
  expect_true("poligonal_distancia_invalida" %in% gc_codes(dist_zero$issues))

  sem_primeiro <- gc_parse_coordinates(
    "P1 coordenada qualquer\nP2 100 m 45°",
    type = "traverse"
  )
  expect_true(gc_has_error(sem_primeiro$issues))
})

test_that("a poligonal preenche as colunas extras só nos pontos lidos", {
  p <- gc_parse_coordinates(traverse_azimutes, type = "traverse")
  expect_true(all(c("metodo", "distancia", "angulo", "azimute") %in%
                    names(p$points)))
  expect_equal(p$points$metodo[1], "absoluto")
  expect_true(is.na(p$points$distancia[1]))

  comum <- gc_parse_coordinates(
    "P1 24S 713110.66 8793023.16\nP2 24S 713550.20 8793023.16",
    type = "utm"
  )
  expect_true(all(is.na(comum$points$metodo)))
  expect_null(comum$traverse)
})

test_that("resumo e texto de conferência citam a poligonal", {
  r <- gc_convert(traverse_azimutes, type = "traverse")
  texto <- gc_result_text(r)
  expect_match(texto, "Poligonal: 4 lados")
  expect_match(texto, "Fechamento: 0,000 m")
})

test_that("módulo de entrada expõe a poligonal e suas opções", {
  html <- as.character(mod_input_ui("teste"))
  expect_match(html, 'value="traverse"')
  expect_match(html, "teste-angulo_ref")
  expect_match(html, "Ângulos dos lados")

  shiny::testServer(mod_input_server, {
    session$setInputs(
      tipo = "traverse", coords = traverse_azimutes,
      datum = "SIRGAS2000", zona = "", dec_sep = "auto",
      ordem_utm = "auto", ordem_geo = "auto", poligono = TRUE,
      angulo_ref = "rumo", converter = 0
    )
    cfg <- settings()
    expect_equal(cfg$type, "traverse")
    expect_equal(cfg$angle_ref, "rumo")
    expect_equal(cfg$order, "auto")
  })
})

test_that("o exemplo de poligonal é coerente", {
  spec <- gc_example_spec("poligonal")
  expect_equal(spec$tipo, "traverse")
  r <- gc_convert(spec$texto, type = spec$tipo, datum = spec$datum,
                  angle_ref = spec$angle_ref)
  expect_true(r$ok)
  expect_equal(nrow(r$points), 4L)
  expect_equal(r$summary$area_m2, 175816, tolerance = 1)
  expect_equal(r$summary$fechamento_m, 0, tolerance = 1e-6)
})

test_that("a exportação de lados preserva o que foi informado na poligonal", {
  r <- gc_convert(traverse_azimutes, type = "traverse")
  df <- gc_export_sides(r)
  expect_true(all(c("Método", "Distância informada (m)", "Ângulo informado") %in%
                    names(df)))
  expect_equal(nrow(df), 4L)
  expect_equal(df$`Distância informada (m)`[1], 439.54)
  expect_equal(df$`Ângulo informado`[1], "90°00'00\"")
  expect_equal(df$`Método`[1], "Azimute")

  # fora da poligonal, a exportação continua com as colunas de sempre
  comum <- gc_convert(
    "P1 24S 713110.66 8793023.16\nP2 24S 713550.20 8793023.16\nP3 24S 713550.20 8793423.16",
    type = "utm"
  )
  expect_false("Método" %in% names(gc_export_sides(comum)))
})

test_that("graus com segundos e sem minutos são lidos corretamente", {
  leg <- gc_parse_traverse_leg("P2 100 m 90°30\"")$leg
  expect_equal(leg$angulo, 90 + 30 / 3600, tolerance = 1e-12)
  leg2 <- gc_parse_traverse_leg("P2 100 m 45d30s")$leg
  expect_equal(leg2$angulo, 45 + 30 / 3600, tolerance = 1e-12)
})

test_that("rumo no formato N 45° E é reconhecido", {
  leg <- gc_parse_traverse_leg("P2 100 m N 45° E")$leg
  expect_equal(leg$metodo, "rumo")
  expect_equal(leg$quadrante, "NE")
  expect_equal(leg$angulo, 45)
  expect_equal(leg$azimute, 45)
})

test_that("um lado inválido avisa que o caminhamento foi interrompido", {
  txt <- paste(
    "P1 24S 713110.66 8793023.16",
    "P2 100 m 90° NE",
    "P3 sem valores",
    "P4 100 m 90° SE",
    sep = "\n"
  )
  p <- gc_parse_coordinates(txt, type = "traverse")
  expect_true(gc_has_error(p$issues))
  expect_true("poligonal_cadeia_quebrada" %in% gc_codes(p$issues))
  expect_match(gc_texts(p$issues), "último vértice válido")
})

test_that("sentido por extenso indica ângulo medido a partir da ré", {
  leg <- gc_parse_traverse_leg("P2 100,00 m 45°30' ESQUERDA")$leg
  expect_equal(leg$metodo, "angulo_re")
  expect_equal(leg$sinal, -1)
  expect_equal(leg$angulo, 45.5)
  expect_equal(leg$azimute, NA_real_)
})

test_that("a visada de ré aceita as formas usuais de escrita", {
  for (txt in c("RÉ 270°", "Visada de ré: 270°", "V. ré 270°")) {
    b <- gc_extract_backsight(txt)
    expect_true(b$found, info = txt)
    expect_equal(b$azimute, 270, info = txt)
    expect_equal(gc_squish(b$text), "", info = txt)
  }
  b <- gc_extract_backsight("P1 24S 713110.66 8793023.16 RÉ 270°")
  expect_equal(b$text, "P1 24S 713110.66 8793023.16")
  expect_equal(b$azimute, 270)

  # rótulo de vértice começando com "RE" não é confundido com a ré
  expect_false(gc_extract_backsight("RE1 713110.66 8793023.16")$found)
})

# -----------------------------------------------------------------------------
# Dados copiados de planilha (issue #3): nome do vértice em coluna numérica
# -----------------------------------------------------------------------------

planilha_azimutes <- paste(
  "1\t705247,2814\t8796163,0564",
  "2\t355,920\t266° 18' 28\"",
  "3\t20,080\t351° 16' 46\"",
  "4\t355,930\t86° 17' 01\"",
  sep = "\n"
)

test_that("poligonal copiada de planilha com rótulos numéricos é lida", {
  r <- gc_convert(
    planilha_azimutes,
    type = "traverse", datum = "SAD69",
    zone = 24, hemisphere = "S",
    dec_sep = ",", angle_ref = "azimute"
  )
  expect_false(gc_has_error(r$issues))
  expect_true(r$ok)
  expect_equal(nrow(r$points), 4L)
  expect_equal(r$points$ponto, c("1", "2", "3", "4"))
  expect_equal(nrow(r$traverse$legs), 3L)
  expect_equal(r$traverse$legs$de, c("1", "2", "3"))
  expect_equal(r$traverse$legs$para, c("2", "3", "4"))
  expect_equal(r$traverse$legs$distancia, c(355.920, 20.080, 355.930))
  expect_equal(r$traverse$legs$azimute,
               c(266 + 18 / 60 + 28 / 3600, 351 + 16 / 60 + 46 / 3600,
                 86 + 17 / 60 + 1 / 3600),
               tolerance = 1e-9)
  expect_equal(r$points$e[1], 705247.2814, tolerance = 1e-4)
  expect_equal(r$points$n[1], 8796163.0564, tolerance = 1e-4)
  # o polígono é fechado automaticamente: 3 lados informados + o lado de volta
  expect_equal(r$summary$n_sides, 4L)
  expect_equal(r$summary$perimeter_m, sum(r$polygon$sides$distancia),
               tolerance = 1e-6)
})

test_that("o modo automático reconhece a poligonal de planilha", {
  expect_true(gc_looks_like_traverse(planilha_azimutes, dec_sep = ","))

  r <- gc_convert(
    planilha_azimutes,
    type = "auto", datum = "SAD69",
    zone = 24, hemisphere = "S",
    dec_sep = ",", angle_ref = "azimute"
  )
  expect_false(gc_has_error(r$issues))
  expect_true(isTRUE(r$summary$poligonal))
  expect_equal(nrow(r$points), 4L)
})

test_that("espaços extras não transformam a distância em rótulo", {
  leg <- gc_parse_traverse_leg("100  45°", angle_ref = "azimute")
  expect_true(leg$ok)
  expect_equal(leg$leg$distancia, 100)
  expect_equal(leg$leg$azimute, 45)
})

test_that("rótulo numérico do primeiro vértice não vira zona UTM", {
  # sem zona na linha e com a zona no painel: o \"1\" é o nome do ponto,
  # e não a zona 1 (que produziria coordenadas sem sentido)
  p <- gc_parse_coordinates(
    planilha_azimutes,
    type = "traverse", datum = "SAD69",
    zone = 24, hemisphere = "S", dec_sep = ",", angle_ref = "azimute"
  )
  expect_equal(p$points$ponto[1], "1")
  expect_equal(p$points$zona[1], 24L)
  expect_equal(p$points$e[1], 705247.2814, tolerance = 1e-4)
})

test_that("issue #4: poligonal colada de planilha sem tabulação é lida", {
  com_tab <- paste(
    "1\t705247,2814\t8796163,0564",
    "2\t355,920\t266° 18' 28\"",
    "3\t20,080\t351° 16' 46\"",
    "4\t355,930\t86° 17' 01\"",
    sep = "\n"
  )
  a <- gc_convert(com_tab, type = "traverse", datum = "SAD69", zone = 24,
                  hemisphere = "S", dec_sep = ",", output_zone = "auto")
  b <- gc_convert(gsub("\t", " ", com_tab), type = "traverse", datum = "SAD69",
                  zone = 24, hemisphere = "S", dec_sep = ",", output_zone = "auto")
  expect_true(b$ok)
  expect_equal(b$points$ponto, a$points$ponto)
  expect_equal(b$points$e, a$points$e, tolerance = 1e-6)
  expect_equal(b$points$n, a$points$n, tolerance = 1e-6)
  expect_equal(b$points$distancia, a$points$distancia, tolerance = 1e-9)
  expect_equal(b$points$azimute, a$points$azimute, tolerance = 1e-9)
  expect_true("planilha_coluna_rotulo" %in% gc_codes(b$issues))
})

test_that("issue #4: cabeçalho de planilha na poligonal não impede a leitura", {
  txt <- paste(
    "Vértice\tDistância\tÂngulo",
    "1\t705247,2814\t8796163,0564",
    "2\t355,920\t266° 18' 28\"",
    "3\t20,080\t351° 16' 46\"",
    sep = "\n"
  )
  r <- gc_convert(txt, type = "traverse", datum = "SAD69", zone = 24,
                  hemisphere = "S", dec_sep = ",", output_zone = "auto")
  expect_true(r$ok)
  expect_equal(nrow(r$points), 3L)
  expect_true("linha_cabecalho" %in% gc_codes(r$issues))
  expect_false(gc_has_error(r$issues))
})
