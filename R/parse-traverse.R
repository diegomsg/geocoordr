# =============================================================================
# geocoordR :: poligonal por distância e ângulo
#
# Neste formato o memorial não traz as coordenadas de todos os vértices: traz
#   * o PRIMEIRO vértice com coordenadas absolutas (UTM ou graus); e
#   * os demais vértices por distância + ângulo, sempre a partir do vértice
#     anterior (caminhamento).
#
# Ângulos aceitos, por linha:
#   azimute  -> medido do Norte, no sentido horário (0° a 360°);
#   rumo     -> 0° a 90° com quadrante NE/SE/SO/NO (ou N 45° E);
#   angulo_re-> ângulo horizontal medido a partir da VISADA DE RÉ
#               (a direção do vértice anterior), no sentido horário;
#   deflexao -> ângulo a partir do prolongamento do lado anterior
#               (positivo = direita, negativo/esquerda = esquerda).
#
# A primeira linha pode trazer a direção da ré, por exemplo:
#   P1 24S 713110.66 8793023.16 ré 270°
# ou uma linha própria:
#   Ré 270°
#
# Como no resto do app, toda decisão automática vira aviso: se o tipo de ângulo
# não estiver explícito no texto nem no painel, assumimos azimute e avisamos.
# =============================================================================

GC_TRAVERSE_METHODS <- c("absoluto", "azimute", "rumo", "angulo_re", "deflexao")

#' Nome do método em português, para exibição
gc_traverse_method_label <- function(x) {
  rotulos <- c(
    absoluto = "Coordenada",
    azimute = "Azimute",
    rumo = "Rumo",
    angulo_re = "Ângulo da ré",
    deflexao = "Deflexão"
  )
  out <- unname(rotulos[as.character(x)])
  out[is.na(out)] <- as.character(x)[is.na(out)]
  out
}

# -----------------------------------------------------------------------------
# Marcadores de tipo de ângulo
# -----------------------------------------------------------------------------

gc_traverse_marker_regex <- c(
  angulo_re = "(?i)(?<![A-Za-z])(?:[AÂ]NGULOS?|ANG|VISADAS?\\s+DE\\s+R[EÉ]|R[EÉ]|HD|PD)(?![A-Za-z])\\s*[:=]?\\s*",
  deflexao  = "(?i)(?<![A-Za-z])(?:DEFLEX[ÃA]O|DEFLEX|DEFL|DEF)(?![A-Za-z])\\s*[:=]?\\s*",
  rumo      = "(?i)\\b(?:RUMOS?|RB)\\b\\s*[:=]?\\s*",
  azimute   = "(?i)\\b(?:AZIMUTES?|AZIM|AZ)\\b\\s*[:=]?\\s*"
)

#' Separa da linha um marcador de tipo de ângulo (AZ, RUMO, RÉ, DEF...)
#' @return list(text, kinds)
gc_extract_traverse_markers <- function(text) {
  x <- gc_squish(text)
  kinds <- character(0)
  for (kind in names(gc_traverse_marker_regex)) {
    pat <- gc_traverse_marker_regex[[kind]]
    if (grepl(pat, x, perl = TRUE)) {
      kinds <- c(kinds, kind)
      x <- sub(pat, " ", x, perl = TRUE)
    }
  }
  # "R" sozinho é a abreviação mais comum de rumo
  pat_r <- "(?i)(?<![A-Za-z])R(?![A-Za-z])\\s*[:=]?\\s*(?=[-+]?[0-9])"
  if (!length(kinds) && grepl(pat_r, x, perl = TRUE)) {
    kinds <- c(kinds, "rumo")
    x <- sub(pat_r, " ", x, perl = TRUE)
  }
  list(text = gc_squish(x), kinds = unique(kinds))
}

# -----------------------------------------------------------------------------
# Quadrante do rumo (NE, SE, SO, NO / N 45° E)
# -----------------------------------------------------------------------------

#' Separa da linha o quadrante de um rumo
#' @return list(text, quadrant, issues)
gc_extract_quadrant <- function(text, line = NA_integer_, raw = NA_character_) {
  x <- gc_squish(text)
  issues <- gc_empty_issues()

  # palavras por extenso
  palavras <- c(
    "NORDESTE" = "NE", "NOROESTE" = "NW", "SUDESTE" = "SE", "SUDOESTE" = "SW",
    "NORTHEAST" = "NE", "NORTHWEST" = "NW", "SOUTHEAST" = "SE", "SOUTHWEST" = "SW"
  )
  for (w in names(palavras)) {
    pat <- paste0("(?i)(?<![A-Za-z])", w, "(?![A-Za-z])")
    if (grepl(pat, x, perl = TRUE)) {
      x <- sub(pat, " ", x, perl = TRUE)
      return(list(text = gc_squish(x), quadrant = unname(palavras[[w]]),
                  issues = issues))
    }
  }

  # siglas colada ou separada: NE, NW, NO, SE, SW, SO
  pat_sigla <- "(?i)(?<![A-Za-z])(NE|NW|NO|SE|SW|SO)(?![A-Za-z])"
  m <- regexpr(pat_sigla, x, perl = TRUE)
  if (m[1] != -1L) {
    sigla <- toupper(regmatches(x, m))
    x <- sub(pat_sigla, " ", x, perl = TRUE)
    quadrant <- if (sigla %in% c("NO")) "NW" else if (sigla %in% c("SO")) "SW" else sigla
    return(list(text = gc_squish(x), quadrant = quadrant, issues = issues))
  }

  # forma "N 45° E" / "S 30° W"
  pat_ns <- "(?i)(?<![A-Za-z])([NS])[\\s:]*([-+]?[0-9][0-9.,\u00b0\u00ba'\"\u2032\u2033dDgGmMsS ]*?)[\\s:]*([EWLO])(?![A-Za-z])"
  m <- regexpr(pat_ns, x, perl = TRUE)
  if (m[1] != -1L) {
    hit <- regmatches(x, m)
    ns <- toupper(sub(pat_ns, "\\1", hit, perl = TRUE))
    ew <- toupper(sub(pat_ns, "\\3", hit, perl = TRUE))
    ew <- if (ew %in% c("L")) "E" else if (ew %in% c("O")) "W" else ew
    dentro <- sub(pat_ns, "\\2", hit, perl = TRUE)
    quadrant <- paste0(ns, ew)
    x <- sub(pat_ns, paste0(" ", dentro, " "), x, perl = TRUE)
    return(list(text = gc_squish(x), quadrant = quadrant, issues = issues))
  }

  list(text = x, quadrant = NA_character_, issues = issues)
}

#' Converte um rumo (0-90°) com quadrante para azimute (0-360°)
gc_rumo_to_azimuth <- function(value, quadrant) {
  q <- toupper(quadrant %||% NA_character_)
  if (is.na(q) || !q %in% c("NE", "SE", "SW", "NW")) {
    return(NA_real_)
  }
  az <- switch(
    q,
    NE = value,
    SE = 180 - value,
    SW = 180 + value,
    NW = 360 - value,
    NA_real_
  )
  gc_wrap_azimuth(az)
}

#' Normaliza um azimute para 0-360°
gc_wrap_azimuth <- function(x) {
  out <- ((x %% 360) + 360) %% 360
  out[out >= 359.99999999] <- 0
  out
}

# -----------------------------------------------------------------------------
# Sentido do giro (direita/esquerda)
# -----------------------------------------------------------------------------

#' Separa da linha a indicação de sentido (D/DIREITA, E/ESQUERDA)
#'
#' `word` indica que o sentido veio por extenso (DIREITA/ESQUERDA): nesse caso
#' a linha é, quase sempre, um ângulo medido a partir da ré.
gc_extract_angle_side <- function(text) {
  x <- gc_squish(text)
  # letra solta não pode estar colada em dígitos (45d30m é graus/minutos)
  pat_dir_palavra <- "(?i)(?<![A-Za-z0-9])(DIREITA|DIR)(?![A-Za-z0-9])"
  pat_esq_palavra <- "(?i)(?<![A-Za-z0-9])(ESQUERDA|ESQ)(?![A-Za-z0-9])"
  pat_dir_letra <- "(?i)(?<![A-Za-z0-9])(D)(?![A-Za-z0-9])"
  pat_esq_letra <- "(?i)(?<![A-Za-z0-9])(E)(?![A-Za-z0-9])"

  if (grepl(pat_dir_palavra, x, perl = TRUE)) {
    return(list(text = gc_squish(sub(pat_dir_palavra, " ", x, perl = TRUE)),
                side = 1, found = TRUE, word = TRUE))
  }
  if (grepl(pat_esq_palavra, x, perl = TRUE)) {
    return(list(text = gc_squish(sub(pat_esq_palavra, " ", x, perl = TRUE)),
                side = -1, found = TRUE, word = TRUE))
  }
  if (grepl(pat_dir_letra, x, perl = TRUE)) {
    return(list(text = gc_squish(sub(pat_dir_letra, " ", x, perl = TRUE)),
                side = 1, found = TRUE, word = FALSE))
  }
  if (grepl(pat_esq_letra, x, perl = TRUE)) {
    return(list(text = gc_squish(sub(pat_esq_letra, " ", x, perl = TRUE)),
                side = -1, found = TRUE, word = FALSE))
  }
  list(text = x, side = NA_real_, found = FALSE, word = FALSE)
}

# -----------------------------------------------------------------------------
# Ângulo em graus (aceita DD, DM, DMS e 45:30:00)
# -----------------------------------------------------------------------------

#' Interpreta um ângulo de 0 a `max_deg` graus, sem hemisfério
#'
#' Diferente de gc_parse_angle(), aceita azimutes (até 360°) e não interpreta
#' letras N/S/L/O como hemisfério.
gc_parse_angle_degrees <- function(text, dec_sep = "auto", max_deg = 360,
                                   line = NA_integer_, raw = NA_character_,
                                   what = "ângulo") {
  issues <- gc_empty_issues()
  txt <- gc_normalize_angle_text(gc_squish(text))
  nums <- gc_extract_numbers(txt)

  if (!nrow(nums)) {
    return(list(
      ok = FALSE, value = NA_real_, negative = FALSE, format = NA_character_,
      issues = gc_error(
        code = "angulo_sem_numero",
        title = "Nenhum ângulo encontrado",
        message = paste0("Não encontramos um ", what, " em '", gc_squish(text), "'."),
        hint = "Exemplos aceitos: 45,5 | 45°30'00\" | 45d30m00s | 45:30:00",
        line = line, input = raw %||% text
      )
    ))
  }
  if (nrow(nums) > 3L) {
    return(list(
      ok = FALSE, value = NA_real_, negative = FALSE, format = NA_character_,
      issues = gc_error(
        code = "angulo_componentes_demais",
        title = "Ângulo com componentes demais",
        message = paste0("'", gc_squish(text), "' tem ", nrow(nums),
                         " números; um ângulo tem no máximo graus, minutos e segundos."),
        hint = "Confira se a distância e o ângulo não ficaram no mesmo campo.",
        line = line, input = raw %||% text
      )
    ))
  }

  parsed <- lapply(nums$token, gc_parse_number_angle, dec_sep = dec_sep,
                   line = line, raw = raw %||% text)
  issues <- gc_issues(issues, lapply(parsed, `[[`, "issues"))
  if (!all(vapply(parsed, `[[`, logical(1), "ok"))) {
    return(list(ok = FALSE, value = NA_real_, negative = FALSE,
                format = NA_character_, issues = issues))
  }

  values <- abs(vapply(parsed, `[[`, numeric(1), "value"))
  n <- length(values)
  negative <- parsed[[1]]$value < 0

  # 90°30" (graus e segundos, sem minutos) não pode virar 90°30'
  tem_segundo <- grepl("[\"\u2033]|(?<=[0-9])[sS](?![A-Za-z])", text, perl = TRUE)
  tem_minuto <- grepl("['\u2032]|(?<=[0-9])[mM](?![A-Za-z])", text, perl = TRUE)
  deg <- values[1]
  if (tem_segundo && !tem_minuto && n == 2L) {
    minutes <- 0
    seconds <- values[2]
    fmt <- "DMS"
  } else {
    minutes <- if (n >= 2L) values[2] else 0
    seconds <- if (n >= 3L) values[3] else 0
    fmt <- c("DD", "DM", "DMS")[n]
  }

  if (n >= 2L && abs(deg - round(deg)) > 1e-9) {
    return(list(
      ok = FALSE, value = NA_real_, negative = negative, format = fmt,
      issues = gc_issues(issues, gc_error(
        code = "angulo_grau_fracionado",
        title = "Graus com casas decimais e minutos",
        message = paste0("Em '", gc_squish(text), "' os graus aparecem com ",
                         "casas decimais e também há minutos/segundos."),
        hint = "Use só graus decimais (45,5) ou graus inteiros com minutos (45°30').",
        line = line, input = raw %||% text
      ))
    ))
  }
  if (minutes >= 60) {
    return(list(
      ok = FALSE, value = NA_real_, negative = negative, format = fmt,
      issues = gc_issues(issues, gc_error(
        code = "angulo_minuto_invalido",
        title = "Minuto inválido",
        message = paste0("Encontramos ", gc_fmt(minutes, 4),
                         " minutos no ângulo; o máximo é 59,9999."),
        hint = "Converta o excedente em graus (60 minutos = 1 grau).",
        line = line, input = raw %||% text
      ))
    ))
  }
  if (seconds >= 60) {
    return(list(
      ok = FALSE, value = NA_real_, negative = negative, format = fmt,
      issues = gc_issues(issues, gc_error(
        code = "angulo_segundo_invalido",
        title = "Segundo inválido",
        message = paste0("Encontramos ", gc_fmt(seconds, 4),
                         " segundos no ângulo; o máximo é 59,9999."),
        hint = "Converta o excedente em minutos (60 segundos = 1 minuto).",
        line = line, input = raw %||% text
      ))
    ))
  }

  value <- deg + minutes / 60 + seconds / 3600
  if (value > max_deg + 1e-9) {
    return(list(
      ok = FALSE, value = NA_real_, negative = negative, format = fmt,
      issues = gc_issues(issues, gc_error(
        code = "angulo_fora_do_limite",
        title = paste0("Ângulo acima de ", max_deg, "°"),
        message = paste0("O ", what, " calculado foi ", gc_fmt(value, 6),
                         "°, acima do máximo de ", max_deg, "°."),
        hint = "Confira o valor ou se ele é um rumo (máximo 90°) com quadrante.",
        line = line, input = raw %||% text
      ))
    ))
  }

  list(ok = TRUE, value = value, negative = negative, format = fmt,
       issues = issues)
}

# -----------------------------------------------------------------------------
# Rótulo do vértice (aceita "P2 AZ 45°", "Vértice 3 100 45°"...)
# -----------------------------------------------------------------------------

gc_traverse_keywords <- c(
  "AZ", "AZIM", "AZIMUTE", "R", "RB", "RUMO", "RE", "ANG", "ANGULO",
  "HD", "PD", "DEF", "DEFL", "DEFLEXAO", "DIST", "DISTANCIA", "LADO",
  "D", "E", "M", "KM", "N", "S", "W", "L", "O", "NE", "NW", "SE",
  "SW", "NO", "SO", "DIR", "DIREITA", "ESQ", "ESQUERDA"
)

gc_extract_traverse_label <- function(text) {
  x <- gc_squish(text)
  pats <- c(
    "(?i)^\\s*([A-Za-z\u00c0-\u00ff][A-Za-z0-9\u00c0-\u00ff _.\\-]{0,20}?)\\s*[:=]\\s*",
    "(?i)^\\s*((?:v[e\u00e9]rt(?:ice)?|ponto|pto|esta[c\u00e7][a\u00e3]o|est|p|v|m)\\s*[-_.:]?\\s*[0-9]{1,4})\\s+",
    "(?i)^\\s*([A-Za-z\u00c0-\u00ff]{1,8}[-_.]?[0-9]{1,4})\\s+"
  )
  for (pat in pats) {
    m <- regexpr(pat, x, perl = TRUE)
    if (m[1] != -1L) {
      hit <- regmatches(x, m)
      label <- gc_squish(sub("[:=]\\s*$", "", hit))
      if (nzchar(label) && !gc_norm(label) %in% gc_traverse_keywords) {
        return(list(label = label, rest = gc_squish(sub(pat, "", x, perl = TRUE))))
      }
    }
  }
  list(label = NA_character_, rest = x)
}

# -----------------------------------------------------------------------------
# Separação da distância e do ângulo na linha do lado
# -----------------------------------------------------------------------------

#' Remove da linha as unidades de distância (m, mts, metros, km)
gc_strip_distance_units <- function(x) {
  km <- grepl("(?i)(?<![A-Za-z])km(?![A-Za-z])", x, perl = TRUE)
  x <- gsub("(?i)(?<![A-Za-z])(km|mts?|metros?|m)(?![A-Za-z])", " ", x,
            perl = TRUE)
  list(text = gc_squish(x), km = km)
}

#' Padrões de um trecho de ângulo (na ordem em que devem ser testados)
gc_angle_segment_patterns <- function() {
  num <- "[-+]?[0-9]+(?:[.,][0-9]+)?"
  c(
    # 45:30:00  (dois-pontos como separador de componentes)
    paste0(num, "(?::", num, "){1,2}"),
    # 45°30'00"  /  45°30'  /  45°
    paste0(num, "\\s*[\u00b0\u00ba]\\s*(?:", num, "\\s*[\u2032']\\s*)?(?:",
           num, "\\s*[\u2033\"]\\s*)?"),
    # 30'45"
    paste0(num, "\\s*[\u2032']\\s*", num, "\\s*[\u2033\"]"),
    # 45d30m00s  /  45°30m  /  45g30m00s
    paste0(num, "\\s*[dDgG\u00b0\u00ba]\\s*(?:", num, "\\s*[mM]\\s*)?(?:",
           num, "\\s*[sS]\\s*)?")
  )
}

#' Encontra o trecho da linha que contém o ângulo
#'
#' Reconhece 45°30'00", 45°30', 45°, 45d30m00s, 30'45", 45:30:00.
#' @return list(found, start, end, text)
gc_extract_angle_segment <- function(x) {
  vazio <- list(found = FALSE, start = NA_integer_, end = NA_integer_,
                text = NA_character_)
  if (is.null(x) || is.na(x) || !nzchar(x)) {
    return(vazio)
  }
  for (pat in gc_angle_segment_patterns()) {
    m <- regexpr(pat, x, perl = TRUE)
    if (m[1] != -1L) {
      len <- attr(m, "match.length")
      return(list(
        found = TRUE,
        start = as.integer(m[1]),
        end = as.integer(m[1] + len - 1L),
        text = gc_squish(regmatches(x, m))
      ))
    }
  }
  vazio
}

#' Encontra todos os trechos de ângulo de uma linha (uma passada de regex)
gc_angle_segments <- function(x) {
  vazio <- list(start = integer(), end = integer(), text = character())
  if (is.null(x) || is.na(x) || !nzchar(x)) {
    return(vazio)
  }
  pat <- paste0("(?:", paste(gc_angle_segment_patterns(), collapse = ")|(?:"), ")")
  m <- gregexpr(pat, x, perl = TRUE)[[1]]
  if (length(m) == 1L && m[1] == -1L) {
    return(vazio)
  }
  list(
    start = as.integer(m),
    end = as.integer(m + attr(m, "match.length") - 1L),
    text = regmatches(x, list(m))[[1]]
  )
}

#' Remove todos os trechos de ângulo de uma linha
gc_remove_angle_segments <- function(x, segs = gc_angle_segments(x)) {
  if (!length(segs$start)) {
    return(x)
  }
  pedacos <- character(0)
  inicio <- 1L
  for (k in seq_along(segs$start)) {
    if (segs$start[k] > inicio) {
      pedacos <- c(pedacos, substr(x, inicio, segs$start[k] - 1L))
    }
    inicio <- segs$end[k] + 1L
  }
  if (inicio <= nchar(x)) {
    pedacos <- c(pedacos, substr(x, inicio, nchar(x)))
  }
  gc_squish(paste(pedacos, collapse = " "))
}

#' Remove um trecho de texto (usado para tirar o ângulo da linha)
gc_cut_segment <- function(x, start, end) {
  if (is.na(start) || is.na(end)) {
    return(x)
  }
  esquerda <- if (start > 1L) substr(x, 1L, start - 1L) else ""
  direita <- if (end < nchar(x)) substr(x, end + 1L, nchar(x)) else ""
  gc_squish(paste(esquerda, direita))
}

#' Lê uma linha de lado: rótulo, distância e ângulo
#'
#' @param angle_ref "auto", "azimute", "rumo", "angulo_re" ou "deflexao".
#' @return list(ok, leg, issues). `leg` traz distancia, angulo, metodo,
#'   quadrante, sinal e (quando já é absoluto) o azimute.
gc_parse_traverse_leg <- function(text, line = NA_integer_, dec_sep = "auto",
                                  angle_ref = "auto", raw = text) {
  issues <- gc_empty_issues()

  lab <- gc_split_line_label(text, gc_extract_traverse_label)
  x <- lab$rest

  q <- gc_extract_quadrant(x, line = line, raw = raw)
  x <- q$text
  issues <- gc_issues(issues, q$issues)

  mk <- gc_extract_traverse_markers(x)
  x <- mk$text

  # marcadores de distância ("dist 100,00") não fazem parte do ângulo
  x <- gc_squish(sub("(?i)\\b(?:DISTANCIA|DIST|LADO)\\b\\s*[:=]?\\s*", " ", x,
                     perl = TRUE))

  sd <- gc_extract_angle_side(x)
  x <- sd$text

  seg <- gc_extract_angle_segment(x)
  angle_text <- NA_character_
  assumiu_ordem <- FALSE

  if (seg$found) {
    angle_text <- seg$text
    dist_text <- gc_cut_segment(x, seg$start, seg$end)
    units <- gc_strip_distance_units(dist_text)
    dnums <- gc_extract_numbers(units$text)
    if (nrow(dnums) != 1L) {
      return(list(ok = FALSE, leg = NULL, issues = gc_issues(issues, gc_error(
        code = "poligonal_distancia_ausente",
        title = if (!nrow(dnums)) "Falta a distância do lado" else "Números demais no lado",
        message = paste0("Em '", gc_squish(raw), "' esperamos uma distância (em metros) ",
                         "e um ângulo, mas encontramos ",
                         if (!nrow(dnums)) "nenhum número de distância" else
                           paste0(nrow(dnums), " números de distância"),
                         " além do ângulo."),
        hint = "Use, por lado: P2 100,00 m 45°30'00\" (distância e depois ângulo).",
        line = line, input = raw
      ))))
    }
    dist_parsed <- gc_parse_number(dnums$token[1], dec_sep = dec_sep,
                                   line = line, raw = raw, what = "distância")
    issues <- gc_issues(issues, dist_parsed$issues)
    if (!isTRUE(dist_parsed$ok)) {
      return(list(ok = FALSE, leg = NULL, issues = issues))
    }
    distancia <- dist_parsed$value * if (units$km) 1000 else 1
  } else {
    # sem símbolos de ângulo: só aceita distância e ângulo decimais
    units <- gc_strip_distance_units(x)
    nums <- gc_extract_numbers(units$text)
    v <- suppressWarnings(vapply(nums$token, gc_parse_number_value, numeric(1),
                                 dec_sep = dec_sep))
    n <- length(v)
    if (n < 2L) {
      return(list(ok = FALSE, leg = NULL, issues = gc_issues(issues, gc_error(
        code = "poligonal_distancia_ausente",
        title = "Faltam distância e ângulo",
        message = paste0("Em '", gc_squish(raw), "' não encontramos os dois valores ",
                         "do lado (distância e ângulo)."),
        hint = "Use, por lado: P2 100,00 45,5 (distância em metros e azimute em graus).",
        line = line, input = raw
      ))))
    }
    if (n == 2L) {
      distance_index <- 1L
      angle_text <- nums$token[2]
      assumiu_ordem <- TRUE
    } else if (n == 3L && isTRUE(v[2] < 60) && isTRUE(v[3] < 60)) {
      distance_index <- 1L
      angle_text <- paste(nums$token[2], nums$token[3])
    } else if (n == 4L && isTRUE(v[2] < 90) && isTRUE(v[3] < 60) &&
               isTRUE(v[4] < 60)) {
      distance_index <- 1L
      angle_text <- paste(nums$token[2], nums$token[3], nums$token[4])
    } else {
      return(list(ok = FALSE, leg = NULL, issues = gc_issues(issues, gc_error(
        code = "poligonal_lado_ambiguo",
        title = "Não foi possível separar distância e ângulo",
        message = paste0("'", gc_squish(raw), "' tem ", n, " números e nenhum ",
                         "símbolo de ângulo (°, ', \")."),
        hint = paste0("Escreva o ângulo com símbolos (45°30'00\") ou deixe apenas ",
                      "dois números: distância e ângulo."),
        line = line, input = raw
      ))))
    }
    dist_parsed <- gc_parse_number(nums$token[distance_index], dec_sep = dec_sep,
                                   line = line, raw = raw, what = "distância")
    issues <- gc_issues(issues, dist_parsed$issues)
    if (!isTRUE(dist_parsed$ok)) {
      return(list(ok = FALSE, leg = NULL, issues = issues))
    }
    distancia <- dist_parsed$value * if (units$km) 1000 else 1
  }

  if (!is.finite(distancia) || distancia <= 0) {
    return(list(ok = FALSE, leg = NULL, issues = gc_issues(issues, gc_error(
      code = "poligonal_distancia_invalida",
      title = "Distância inválida",
      message = paste0("A distância do lado em '", gc_squish(raw),
                       "' resultou em ", gc_fmt(distancia, 3), " m."),
      hint = "A distância deve ser um número positivo, em metros.",
      line = line, input = raw
    ))))
  }
  if (distancia > 1e6) {
    return(list(ok = FALSE, leg = NULL, issues = gc_issues(issues, gc_error(
      code = "poligonal_distancia_grande",
      title = "Distância fora de escala",
      message = paste0("A distância do lado em '", gc_squish(raw),
                       "' resultou em ", gc_fmt(distancia, 2), " m."),
      hint = "Confira se a distância está em metros (não em outra unidade).",
      line = line, input = raw
    ))))
  }

  ang <- gc_parse_angle_degrees(angle_text, dec_sep = dec_sep, max_deg = 360,
                                line = line, raw = raw, what = "ângulo")
  issues <- gc_issues(issues, ang$issues)
  if (!isTRUE(ang$ok)) {
    return(list(ok = FALSE, leg = NULL, issues = issues))
  }

  # tipo de ângulo efetivamente usado nesta linha
  metodo <- angle_ref
  if (!metodo %in% GC_TRAVERSE_METHODS) {
    metodo <- "auto"
  }
  assumiu_tipo <- FALSE
  if (identical(metodo, "auto")) {
    if (length(mk$kinds)) {
      metodo <- mk$kinds[1]
    } else if (!is.na(q$quadrant)) {
      metodo <- "rumo"
    } else if (isTRUE(sd$word) && !is.na(sd$side)) {
      # "45°30' à esquerda/direita" é um giro a partir da ré
      metodo <- "angulo_re"
      issues <- gc_issues(issues, gc_tip(
        code = "poligonal_sentido_giro",
        title = "Sentido do giro reconhecido",
        message = paste0("'", gc_squish(raw), "' indica o sentido (",
                         if (sd$side > 0) "direita" else "esquerda",
                         "), então o ângulo foi lido a partir da visada de ré."),
        hint = "Se o ângulo for um azimute, remova a indicação de sentido.",
        line = line, input = raw
      ))
    } else {
      metodo <- "azimute"
      assumiu_tipo <- TRUE
    }
  } else if (length(mk$kinds) && !(metodo %in% mk$kinds)) {
    # o que está escrito na linha é evidência mais forte que o padrão do painel
    issues <- gc_issues(issues, gc_tip(
      code = "poligonal_marcador_prevalecente",
      title = "Tipo de ângulo da linha prevalece",
      message = paste0("'", gc_squish(raw), "' traz o marcador '",
                       paste(mk$kinds, collapse = "/"),
                       "', então a linha foi lida como '",
                       gc_traverse_method_label(mk$kinds[1]),
                       "' (e não como '", gc_traverse_method_label(metodo), "')."),
      hint = "Use o marcador ou o painel de forma consistente para todas as linhas.",
      line = line, input = raw
    ))
    metodo <- mk$kinds[1]
  } else if (!length(mk$kinds) && !is.na(q$quadrant) &&
             !identical(metodo, "rumo")) {
    issues <- gc_issues(issues, gc_warning(
      code = "poligonal_quadrante_prevalece",
      title = "Quadrante encontrado na linha",
      message = paste0("'", gc_squish(raw), "' traz o quadrante ", q$quadrant,
                       "; a linha foi lida como rumo (e não como '",
                       gc_traverse_method_label(metodo), "')."),
      hint = "Para tratar todas as linhas como azimute, remova o quadrante.",
      line = line, input = raw
    ))
    metodo <- "rumo"
  }

  if (identical(metodo, "rumo")) {
    if (is.na(q$quadrant)) {
      return(list(ok = FALSE, leg = NULL, issues = gc_issues(issues, gc_error(
        code = "poligonal_rumo_sem_quadrante",
        title = "Rumo sem quadrante",
        message = paste0("Em '", gc_squish(raw), "' o ângulo foi lido como rumo, ",
                         "mas não há quadrante (NE, SE, SO ou NO)."),
        hint = "Escreva o rumo com o quadrante: 45°30' NE, 30°15' SO ou N 45°30' E.",
        line = line, input = raw
      ))))
    }
    if (ang$value > 90 + 1e-9) {
      return(list(ok = FALSE, leg = NULL, issues = gc_issues(issues, gc_error(
        code = "poligonal_rumo_acima_de_90",
        title = "Rumo acima de 90°",
        message = paste0("O rumo em '", gc_squish(raw), "' é ", gc_fmt(ang$value, 6),
                         "°; um rumo vai de 0° a 90°."),
        hint = "Se o valor passar de 90°, o ângulo é um azimute (0° a 360°).",
        line = line, input = raw
      ))))
    }
  }

  sinal <- 1
  if (identical(metodo, "deflexao") || identical(metodo, "angulo_re")) {
    if (sd$found) {
      sinal <- sd$side
    } else if (isTRUE(ang$negative)) {
      sinal <- -1
    }
  }

  if (identical(metodo, "azimute") && isTRUE(ang$negative)) {
    issues <- gc_issues(issues, gc_warning(
      code = "poligonal_azimute_negativo",
      title = "Azimute negativo",
      message = paste0("O azimute em '", gc_squish(raw), "' é negativo (",
                       gc_fmt(ang$value, 6), "°). Somamos 360°."),
      hint = "Azimutes vão de 0° a 360°, no sentido horário a partir do Norte.",
      line = line, input = raw
    ))
  }

  azimute <- NA_real_
  if (identical(metodo, "azimute")) {
    azimute <- gc_wrap_azimuth(if (isTRUE(ang$negative)) -ang$value else ang$value)
  } else if (identical(metodo, "rumo")) {
    azimute <- gc_rumo_to_azimuth(ang$value, q$quadrant)
  }

  leg <- list(
    ponto = lab$label %||% NA_character_,
    metodo = metodo,
    distancia = distancia,
    angulo = ang$value,
    angulo_texto = gc_squish(angle_text),
    quadrante = q$quadrant,
    sinal = sinal,
    azimute = azimute,
    assumiu_tipo = assumiu_tipo,
    assumiu_ordem = assumiu_ordem
  )
  list(ok = TRUE, leg = leg, issues = issues)
}

# -----------------------------------------------------------------------------
# Visada de ré (backsight)
# -----------------------------------------------------------------------------

#' Extrai uma indicação de visada de ré de uma linha
#' @return list(text, azimute, found, issues)
gc_extract_backsight <- function(text, dec_sep = "auto", line = NA_integer_) {
  x <- gc_squish(text)
  pat <- "(?i)(?<![A-Za-z])(?:VISADAS?\\s+DE\\s+|V\\.\\s*)?R[E\u00c9](?![A-Za-z0-9])\\s*[:=]?\\s*"
  m <- regexpr(pat, x, perl = TRUE)
  if (m[1] == -1L) {
    return(list(text = x, azimute = NA_real_, found = FALSE,
                issues = gc_empty_issues()))
  }
  fim <- m[1] + attr(m, "match.length") - 1L
  cauda <- gc_squish(substr(x, fim + 1L, nchar(x)))
  cabeca <- if (m[1] > 1L) gc_squish(substr(x, 1L, m[1] - 1L)) else ""
  if (!nzchar(cauda)) {
    return(list(text = cabeca, azimute = NA_real_, found = TRUE,
                issues = gc_error(
                  code = "poligonal_re_sem_angulo",
                  title = "Visada de ré sem ângulo",
                  message = paste0("A linha '", gc_squish(text), "' indica a ré, ",
                                   "mas não traz o ângulo (azimute) da ré."),
                  hint = "Escreva, por exemplo: ré 270° — o azimute da direção de ré.",
                  line = line, input = text
                )))
  }
  ang <- gc_parse_angle_degrees(cauda, dec_sep = dec_sep, max_deg = 360,
                                line = line, raw = text, what = "azimute da ré")
  az <- NA_real_
  if (isTRUE(ang$ok)) {
    az <- gc_wrap_azimuth(if (isTRUE(ang$negative)) -ang$value else ang$value)
  }
  list(text = cabeca, azimute = az, found = TRUE, issues = ang$issues)
}

#' A linha é só uma indicação de ré (sem coordenada)?
gc_is_backsight_line <- function(text, dec_sep = "auto") {
  bs <- gc_extract_backsight(text, dec_sep = dec_sep)
  bs$found && !nzchar(gc_squish(bs$text))
}

# -----------------------------------------------------------------------------
# Detecção automática do formato de poligonal
# -----------------------------------------------------------------------------

#' A linha pode ser o primeiro vértice (coordenada absoluta)?
gc_line_looks_anchor <- function(text) {
  x <- gc_split_line_label(text, gc_extract_traverse_label)$rest
  nums <- gc_extract_numbers(x)
  if (!nrow(nums)) {
    return(FALSE)
  }
  vals <- suppressWarnings(vapply(nums$token, gc_parse_number_value, numeric(1),
                                  dec_sep = "auto"))
  # UTM: dois valores grandes, com ou sem a zona na frente
  if (sum(abs(vals) >= 1000, na.rm = TRUE) >= 2L) {
    return(TRUE)
  }
  if (grepl("(?i)\\b(ZONA|FUSO)\\b", x, perl = TRUE)) {
    return(TRUE)
  }
  # geográfica com letras de hemisfério
  grupos <- gc_split_by_hemisphere(x)
  if (length(grupos) == 2L) {
    return(TRUE)
  }
  # geográfica decimal: dois valores plausíveis e nenhum símbolo de ângulo
  sem_simbolo <- !grepl("[\u00b0\u00ba\u2032\u2033'\"]", x, perl = TRUE)
  nrow(nums) == 2L && sem_simbolo &&
    all(abs(vals) <= 180, na.rm = TRUE) &&
    any(abs(vals) <= 90, na.rm = TRUE)
}

#' A linha tem a forma de um lado (uma distância + um ângulo)?
gc_leg_shape <- function(text, dec_sep = "auto") {
  num_lab <- gc_extract_numeric_label(text)
  x <- gc_squish(if (is.na(num_lab$label)) text else num_lab$rest)
  segs <- gc_angle_segments(x)
  if (!length(segs$start)) {
    return(FALSE)
  }
  x <- gc_remove_angle_segments(x, segs)
  x <- if (is.na(num_lab$label)) gc_extract_traverse_label(x)$rest else x
  x <- gc_extract_quadrant(x)$text
  x <- gc_extract_traverse_markers(x)$text
  x <- gc_extract_angle_side(x)$text
  units <- gc_strip_distance_units(x)
  nums <- gc_extract_numbers(units$text)
  if (nrow(nums) != 1L) {
    return(FALSE)
  }
  d <- suppressWarnings(gc_parse_number_value(nums$token[1], dec_sep = dec_sep))
  is.finite(d) && d > 0
}

#' Teste rápido: a linha parece uma coordenada absoluta?
#'
#' Evita analisar números: em UTM há sempre dois valores com 4+ dígitos
#' inteiros (E e N); nenhuma distância/ângulo de um lado tem isso.
gc_line_looks_absolute <- function(text) {
  x <- text
  if (grepl("(?i)(?<![A-Za-z])(ZONA|FUSO|UTM)(?![A-Za-z])", x, perl = TRUE)) {
    return(TRUE)
  }
  m <- gregexpr("(?<![0-9.,])[0-9]{4,}", x, perl = TRUE)[[1]]
  if (length(m) == 1L && m[1] == -1L) {
    return(FALSE)
  }
  length(m) >= 2L
}

#' O texto parece uma poligonal (primeiro ponto absoluto + lados por ângulo)?
#'
#' É conservador de propósito: exige a primeira linha como coordenada absoluta,
#' nenhuma outra coordenada absoluta depois dela e pelo menos um lado com
#' ângulo explícito (°, ', ", d/m/s, : ou quadrante). Assim uma lista comum de
#' coordenadas nunca é confundida com poligonal.
gc_looks_like_traverse <- function(text, dec_sep = "auto") {
  # atalho: sem nenhum símbolo ou marcador de ângulo não há poligonal
  if (!grepl("[\u00b0\u00ba\u2032\u2033]|(?<![0-9])[0-9]+(?:[.,][0-9]+)?\\s*['\"]|(?i)(?<![A-Za-z])(AZ|AZIM|AZIMUTE|RUMO|R[E\u00c9]|DEF|DEFLEX|ANG|ANGULO)(?![A-Za-z])",
             text, perl = TRUE)) {
    return(FALSE)
  }

  lines <- gc_prepare_lines(text)$lines
  if (nrow(lines) < 2L) {
    return(FALSE)
  }
  talvez_re <- "(?i)(?<![A-Za-z])R[\u00c9E](?![A-Za-z0-9])"
  i <- 1L
  while (i <= nrow(lines) && grepl(talvez_re, lines$raw[i], perl = TRUE) &&
         gc_is_backsight_line(lines$raw[i], dec_sep)) {
    i <- i + 1L
  }
  # cabeçalho de planilha antes do primeiro vértice não impede a detecção
  while (i <= nrow(lines) && gc_is_header_line(lines$raw[i])) {
    i <- i + 1L
  }
  if (i >= nrow(lines)) {
    return(FALSE)
  }
  if (!gc_line_looks_anchor(lines$raw[i])) {
    return(FALSE)
  }

  # documentos são homogêneos: a forma do lado é conferida nas primeiras linhas
  # depois do primeiro vértice (mantém o modo "Não sei" barato em textos longos)
  tentativas <- 0L
  if (i < nrow(lines)) {
    for (j in seq.int(i + 1L, nrow(lines))) {
      raw <- lines$raw[j]
      if (gc_is_header_line(raw)) {
        next
      }
      if (grepl(talvez_re, raw, perl = TRUE) &&
          gc_is_backsight_line(raw, dec_sep)) {
        next
      }
      if (gc_line_looks_absolute(raw)) {
        return(FALSE)
      }
      if (gc_leg_shape(raw, dec_sep = dec_sep)) {
        return(TRUE)
      }
      tentativas <- tentativas + 1L
      if (tentativas >= 3L) {
        return(FALSE)
      }
    }
  }
  FALSE
}

# -----------------------------------------------------------------------------
# Parser principal da poligonal
# -----------------------------------------------------------------------------

#' Monta a tabela de lados da poligonal
gc_traverse_legs <- function(itens) {
  if (!length(itens)) {
    return(data.frame(
      linha = integer(), de = character(), para = character(),
      metodo = character(), distancia = numeric(), angulo = numeric(),
      angulo_texto = character(), azimute = numeric(), fechamento = logical(),
      de_e = numeric(), de_n = numeric(), para_e = numeric(), para_n = numeric(),
      stringsAsFactors = FALSE
    ))
  }
  campos <- c("linha", "de", "para", "metodo", "distancia", "angulo",
              "angulo_texto", "azimute", "fechamento", "de_e", "de_n",
              "para_e", "para_n")
  out <- lapply(campos, function(nm) {
    unlist(lapply(itens, function(it) it[[nm]] %||% NA), use.names = FALSE)
  })
  names(out) <- campos
  out$linha <- as.integer(out$linha)
  out$distancia <- as.numeric(out$distancia)
  out$angulo <- as.numeric(out$angulo)
  out$azimute <- as.numeric(out$azimute)
  out$fechamento <- as.logical(out$fechamento)
  out$de_e <- as.numeric(out$de_e)
  out$de_n <- as.numeric(out$de_n)
  out$para_e <- as.numeric(out$para_e)
  out$para_n <- as.numeric(out$para_n)
  class(out) <- "data.frame"
  attr(out, "row.names") <- .set_row_names(length(out$linha))
  out
}

#' Lê uma poligonal: primeiro vértice absoluto + lados por distância/ângulo
#'
#' @param text texto colado pelo usuário.
#' @param datum datum das coordenadas de entrada.
#' @param zone zona UTM padrão (quando o texto não traz).
#' @param hemisphere hemisfério padrão.
#' @param dec_sep separador decimal ("auto", "." ou ",").
#' @param order ordem dos eixos do primeiro ponto UTM ("auto", "EN", "NE").
#' @param angle_ref tipo de ângulo padrão ("auto", "azimute", "rumo",
#'   "angulo_re", "deflexao").
#' @return list(points, issues, traverse)
gc_parse_traverse <- function(text,
                              datum = "SIRGAS2000",
                              zone = NA_integer_,
                              hemisphere = NA_character_,
                              dec_sep = "auto",
                              order = "auto",
                              angle_ref = "auto") {
  lines <- gc_prepare_lines(text)
  issues <- lines$issues
  lines <- lines$lines
  if (nrow(lines) < 2L) {
    return(list(
      points = gc_points_template(),
      issues = gc_issues(issues, gc_error(
        code = "poligonal_poucas_linhas",
        title = "Poligonal incompleta",
        message = paste0("Para montar uma poligonal são necessárias pelo menos duas ",
                         "linhas: o primeiro vértice com coordenadas e um lado com ",
                         "distância e ângulo."),
        hint = paste0("Exemplo:\nP1 24S 713110.66 8793023.16\n",
                      "P2 439,54 m 90°00'00\""),
        line = 1L, input = lines$raw[1]
      )),
      traverse = NULL
    ))
  }

  angle_ref <- as.character(angle_ref)[1]
  if (!angle_ref %in% c("auto", GC_TRAVERSE_METHODS)) {
    angle_ref <- "auto"
  }

  # ------------------------------------------------- primeira linha / ré ----
  ref_az <- NA_real_
  ref_line <- NA_integer_
  inicio <- NA_integer_
  first_txt <- ""

  for (i in seq_len(nrow(lines))) {
    bs <- gc_extract_backsight(lines$raw[i], dec_sep = dec_sep,
                               line = lines$line[i])
    # cabeçalho de planilha ("Ponto\tDistância\tÂngulo") ou observação
    if (!bs$found && gc_is_header_line(lines$raw[i])) {
      issues <- gc_issues(issues, gc_header_issue(lines$raw[i], lines$line[i]))
      next
    }
    if (bs$found && !nzchar(gc_squish(bs$text))) {
      issues <- gc_issues(issues, bs$issues)
      if (!is.na(bs$azimute)) {
        if (!is.na(ref_az)) {
          issues <- gc_issues(issues, gc_warning(
            code = "poligonal_re_repetida",
            title = "Visada de ré informada mais de uma vez",
            message = "Mantivemos a primeira direção de ré encontrada.",
            hint = "Deixe apenas uma linha de ré antes do primeiro vértice.",
            line = lines$line[i], input = lines$raw[i]
          ))
        } else {
          ref_az <- bs$azimute
          ref_line <- lines$line[i]
        }
      }
      next
    }
    if (bs$found) {
      issues <- gc_issues(issues, bs$issues)
      if (!is.na(bs$azimute) && is.na(ref_az)) {
        ref_az <- bs$azimute
        ref_line <- lines$line[i]
      }
      first_txt <- bs$text
    } else {
      first_txt <- lines$raw[i]
    }
    inicio <- i
    break
  }

  if (is.na(inicio)) {
    return(list(
      points = gc_points_template(),
      issues = gc_issues(issues, gc_error(
        code = "poligonal_sem_primeiro_ponto",
        title = "Falta o primeiro vértice",
        message = "Não encontramos uma linha com as coordenadas do primeiro vértice.",
        hint = "A primeira linha deve trazer o primeiro vértice em UTM ou em graus.",
        line = 1L, input = lines$raw[1]
      )),
      traverse = NULL
    ))
  }

  # --------------------------------------- primeiro vértice absoluto -------
  order_geo <- if (order %in% c("latlon", "lonlat")) order else "auto"
  if (gc_line_looks_anchor(first_txt)) {
    if (gc_looks_like_utm(first_txt)) {
      res1 <- gc_parse_utm_line(first_txt, line = lines$line[inicio], datum = datum,
                                zone = zone, hemisphere = hemisphere,
                                dec_sep = dec_sep, order = order)
    } else {
      res1 <- gc_parse_geographic_line(first_txt, line = lines$line[inicio],
                                       datum = datum, dec_sep = dec_sep,
                                       order = order_geo)
    }
  } else {
    res1 <- gc_parse_geographic_line(first_txt, line = lines$line[inicio],
                                     datum = datum, dec_sep = dec_sep,
                                     order = order_geo)
  }
  issues <- gc_issues(issues, res1$issues)
  if (is.null(res1$row)) {
    return(list(
      points = gc_points_template(),
      issues = gc_issues(issues, gc_error(
        code = "poligonal_primeiro_ponto",
        title = "Não foi possível ler o primeiro vértice",
        message = paste0("A linha '", gc_squish(lines$raw[inicio]),
                         "' deveria trazer o primeiro vértice em UTM ou em graus."),
        hint = paste0("Exemplos: 'P1 24S 713110.66 8793023.16' ou ",
                      "'P1 15,793889 S 47,882778 O'."),
        line = lines$line[inicio], input = lines$raw[inicio]
      )),
      traverse = NULL
    ))
  }

  row1 <- res1$row
  primeiro_label <- row1$ponto
  if (is.na(primeiro_label) || !nzchar(primeiro_label)) {
    primeiro_label <- "P1"
    row1$ponto <- primeiro_label
  }

  if (identical(row1$tipo, "UTM")) {
    e0 <- row1$e
    n0 <- row1$n
    zona0 <- row1$zona
    hemi0 <- row1$hemisferio
  } else {
    lon0 <- row1$lon
    lat0 <- row1$lat
    zona0 <- if (is.na(zone)) gc_utm_zone_from_lon(lon0) else as.integer(zone)
    hemi0 <- if (is.na(hemisphere)) gc_hemisphere_from_lat(lat0) else
      gc_hemisphere(hemisphere)
    en <- gc_geographic_to_utm(lon0, lat0, zona0, hemi0, datum)
    e0 <- en$easting
    n0 <- en$northing
  }
  e_inicio <- e0
  n_inicio <- n0

  row1$metodo <- "absoluto"
  row1$distancia <- NA_real_
  row1$angulo <- NA_real_
  row1$azimute <- NA_real_

  rows <- list(row1)
  itens <- list()
  az_prev <- NA_real_
  prev_label <- primeiro_label
  assumiu_tipo <- FALSE
  assumiu_ordem <- FALSE
  linha_assumida <- NA_integer_
  cadeia_quebrada <- FALSE
  fechamento <- NULL

  restantes <- lines[seq.int(inicio + 1L, nrow(lines)), , drop = FALSE]

  for (i in seq_len(nrow(restantes))) {
    raw <- restantes$raw[i]
    ln <- restantes$line[i]

    # linha que só informa a ré (pode aparecer depois, antes do primeiro lado)
    if (gc_is_backsight_line(raw, dec_sep)) {
      bs <- gc_extract_backsight(raw, dec_sep = dec_sep, line = ln)
      issues <- gc_issues(issues, bs$issues)
      if (!is.na(bs$azimute) && is.na(ref_az)) {
        ref_az <- bs$azimute
        ref_line <- ln
      }
      next
    }

    leg <- gc_parse_traverse_leg(raw, line = ln, dec_sep = dec_sep,
                                 angle_ref = angle_ref, raw = raw)
    issues <- gc_issues(issues, leg$issues)
    if (!isTRUE(leg$ok)) {
      if (!cadeia_quebrada) {
        cadeia_quebrada <- TRUE
        issues <- gc_issues(issues, gc_warning(
          code = "poligonal_cadeia_quebrada",
          title = "Caminhamento interrompido neste lado",
          message = paste0("O lado da linha ", ln, " não pôde ser lido. Os lados ",
                           "seguintes, se houver, serão calculados a partir do ",
                           "último vértice válido — o que não corresponde ao ",
                           "caminhamento real."),
          hint = "Corrija a linha indicada e converta de novo para obter a poligonal completa.",
          line = ln, input = raw
        ))
      }
      next
    }
    leg <- leg$leg

    if (isTRUE(leg$assumiu_tipo) && !assumiu_tipo) {
      assumiu_tipo <- TRUE
      linha_assumida <- ln
    }
    if (isTRUE(leg$assumiu_ordem)) {
      assumiu_ordem <- TRUE
    }

    k <- length(rows)  # número de vértices já conhecidos
    az <- leg$azimute

    if (is.na(az)) {
      if (identical(leg$metodo, "angulo_re")) {
        re_base <- if (k == 1L) ref_az else gc_wrap_azimuth(az_prev + 180)
        if (is.na(re_base)) {
          issues <- gc_issues(issues, gc_error(
            code = "poligonal_sem_re",
            title = "Primeiro ângulo depende da visada de ré",
            message = paste0("O ângulo ", gc_fmt(leg$angulo, 6),
                             "° do primeiro lado é medido a partir da ré, mas ",
                             "não há direção de ré para o primeiro vértice."),
            hint = paste0("Escreva o azimute do primeiro lado (ex.: 90° AZ) ou informe ",
                          "a ré no primeiro vértice: '", primeiro_label, " ... ré 270°'."),
            line = ln, input = raw
          ))
          next
        }
        az <- gc_wrap_azimuth(re_base + leg$sinal * leg$angulo)
      } else if (identical(leg$metodo, "deflexao")) {
        base <- if (k == 1L) ref_az else az_prev
        if (is.na(base)) {
          issues <- gc_issues(issues, gc_error(
            code = "poligonal_sem_referencia",
            title = "Primeira deflexão sem referência",
            message = paste0("A deflexão de ", gc_fmt(leg$angulo, 6),
                             "° do primeiro lado precisa de uma direção anterior."),
            hint = paste0("Escreva o azimute do primeiro lado (ex.: 90° AZ) ou informe ",
                          "a direção de entrada: '", primeiro_label, " ... ré 270°'."),
            line = ln, input = raw
          ))
          next
        }
        az <- gc_wrap_azimuth(base + leg$sinal * leg$angulo)
      } else {
        issues <- gc_issues(issues, gc_error(
          code = "poligonal_angulo_indefinido",
          title = "Ângulo sem azimute",
          message = paste0("Não foi possível transformar o ângulo de '",
                           gc_squish(raw), "' em azimute."),
          hint = "Confira o tipo de ângulo escolhido nas opções da poligonal.",
          line = ln, input = raw
        ))
        next
      }
    }
    az <- gc_wrap_azimuth(az)

    rad <- az * pi / 180
    e1 <- e0
    n1 <- n0
    e2 <- e1 + leg$distancia * sin(rad)
    n2 <- n1 + leg$distancia * cos(rad)

    label <- leg$ponto
    if (is.na(label) || !nzchar(label)) {
      label <- paste0("P", k + 1L)
    }

    # fechamento: o lado volta ao primeiro vértice (rótulo repetido)
    fecha <- k >= 3L && identical(gc_norm(label), gc_norm(primeiro_label))
    if (fecha) {
      dx <- e2 - e_inicio
      dy <- n2 - n_inicio
      linear <- sqrt(dx^2 + dy^2)
      perimetro <- sum(vapply(itens, `[[`, numeric(1), "distancia")) + leg$distancia
      fechamento <- list(
        ponto = label,
        de_e = e1, de_n = n1,
        calculado_e = e2, calculado_n = n2,
        oficial_e = e_inicio, oficial_n = n_inicio,
        dx = dx, dy = dy,
        linear = linear,
        perimetro = perimetro,
        relativo = if (linear > 0) perimetro / linear else Inf
      )
    }

    itens[[length(itens) + 1L]] <- list(
      linha = ln,
      de = prev_label,
      para = label,
      metodo = leg$metodo,
      distancia = leg$distancia,
      angulo = leg$angulo,
      angulo_texto = leg$angulo_texto,
      azimute = az,
      fechamento = fecha,
      de_e = e1,
      de_n = n1,
      para_e = e2,
      para_n = n2
    )

    if (!fecha) {
      rows[[length(rows) + 1L]] <- list(
        ponto = label,
        tipo = "UTM",
        bruto = gc_squish(raw),
        linha = as.integer(ln),
        lon = NA_real_,
        lat = NA_real_,
        e = as.numeric(e2),
        n = as.numeric(n2),
        zona = as.integer(zona0),
        hemisferio = gc_hemisphere(hemi0),
        datum = datum,
        metodo = leg$metodo,
        distancia = leg$distancia,
        angulo = leg$angulo,
        azimute = az
      )
    }

    e0 <- e2
    n0 <- n2
    az_prev <- az
    prev_label <- label
  }

  if (!length(itens)) {
    issues <- gc_issues(issues, gc_error(
      code = "poligonal_sem_lados",
      title = "Nenhum lado foi lido",
      message = "Não foi possível ler nenhuma linha de distância e ângulo.",
      hint = paste0("Cada linha depois do primeiro vértice deve trazer a distância ",
                    "e o ângulo: 'P2 439,54 m 90°00'00\"'."),
      line = lines$line[inicio], input = lines$raw[inicio]
    ))
  }

  # ---------------------------------------------------------- avisos ------
  if (assumiu_tipo) {
    issues <- gc_issues(issues, gc_warning(
      code = "poligonal_angulo_assumido",
      title = "Tipo de ângulo assumido: azimute",
      message = paste0("Nem o texto nem o painel indicam o tipo de ângulo de todos ",
                       "os lados; lemos como azimute (a partir do Norte, sentido horário)."),
      hint = paste0("Se os ângulos foram medidos a partir da visada de ré, escolha ",
                    "'Ângulo horizontal com visada de ré' no painel da poligonal."),
      line = linha_assumida
    ))
  }
  if (assumiu_ordem) {
    issues <- gc_issues(issues, gc_tip(
      code = "poligonal_ordem_assumida",
      title = "Ordem considerada: distância e depois ângulo",
      message = paste0("Nas linhas sem símbolo de ângulo, o primeiro número foi lido ",
                       "como distância (metros) e o segundo como ângulo (graus)."),
      hint = "Se a ordem for outra, escreva o ângulo com símbolos (°, ', \")."
    ))
  }

  if (length(itens)) {
    issues <- gc_issues(issues, gc_tip(
      code = "poligonal_plano_utm",
      title = "Distâncias somadas no plano UTM",
      message = paste0("Os lados são somados no plano da projeção UTM, como nos ",
                       "memoriais. A distância de campo pode diferir alguns ",
                       "centímetros por causa do fator de escala da projeção (0,9996)."),
      hint = "Para pequenas propriedades a diferença é desprezível."
    ))
  }

  if (!is.null(fechamento)) {
    descricao <- if (fechamento$linear < 1e-9) {
      paste0("O último lado volta exatamente ao vértice ", primeiro_label,
             " (erro linear nulo).")
    } else {
      paste0("O último lado volta ao vértice ", primeiro_label,
             " com erro linear de ", gc_fmt(fechamento$linear, 3, dec = "."),
             " m (1:", gc_fmt(fechamento$relativo, 0, dec = "."), ").")
    }
    if (fechamento$linear > 1) {
      issues <- gc_issues(issues, gc_warning(
        code = "poligonal_fechamento_grande",
        title = "Erro de fechamento alto",
        message = descricao,
        hint = "Confira distâncias, ângulos e o tipo de ângulo (azimute, rumo ou ré).",
        line = lines$line[nrow(lines)], input = lines$raw[nrow(lines)]
      ))
    } else {
      issues <- gc_issues(issues, gc_tip(
        code = "poligonal_fechamento",
        title = "Fechamento da poligonal",
        message = descricao,
        hint = "Erro pequeno é esperado por causa de arredondamentos do memorial."
      ))
    }
  }

  points <- gc_rows_to_points(rows)
  if (nrow(points)) {
    labels <- points$ponto
    autos <- is.na(labels) | !nzchar(labels)
    labels[autos] <- paste0("P", seq_len(sum(autos)))
    points$ponto <- make.unique(labels)
  }

  legs <- gc_traverse_legs(itens)

  list(
    points = points,
    issues = issues,
    traverse = list(
      legs = legs,
      primeiro = list(
        ponto = primeiro_label,
        tipo = row1$tipo,
        e = as.numeric(row1$e %||% NA_real_),
        n = as.numeric(row1$n %||% NA_real_),
        lon = as.numeric(row1$lon %||% NA_real_),
        lat = as.numeric(row1$lat %||% NA_real_),
        zona = as.integer(zona0),
        hemisferio = gc_hemisphere(hemi0)
      ),
      zona = as.integer(zona0),
      hemisferio = gc_hemisphere(hemi0),
      re_azimute = ref_az,
      re_linha = ref_line,
      angle_ref = angle_ref,
      fechamento = fechamento,
      n_lados = length(itens)
    )
  )
}
