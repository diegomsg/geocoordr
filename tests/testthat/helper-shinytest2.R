# =============================================================================
# Apoio aos testes de navegador (shinytest2)
#
# Os testes de test-e2e-shinytest2.R abrem o app em um Chrome/Chromium real e
# interagem como um usuário: digitam coordenadas, clicam nos exemplos, trocam
# de aba e baixam arquivos.
#
# Eles são pulados automaticamente quando shinytest2 ou um navegador não estão
# disponíveis, para que `Rscript tests/testthat.R` continue funcionando em
# qualquer ambiente (a suíte de lógica em testthat roda normalmente).
#
# Para pular os testes de navegador mesmo com o shinytest2 instalado:
#   GC_SKIP_E2E=1 Rscript tests/testthat.R
# =============================================================================

gc_skip_if_no_browser <- function() {
  testthat::skip_if_not_installed("shinytest2")
  testthat::skip_if_not_installed("chromote")

  if (identical(Sys.getenv("GC_SKIP_E2E"), "1")) {
    testthat::skip("GC_SKIP_E2E=1: testes de navegador desativados.")
  }

  navegador <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  testthat::skip_if(
    is.null(navegador) || !nzchar(navegador),
    "Chrome/Chromium não encontrado; testes de navegador pulados."
  )

  invisible(navegador)
}

#' Abre o app em um navegador controlado pelo shinytest2
#'
#' @param name nome usado pelo shinytest2 nos logs (sem snapshots).
#' @return um objeto `shinytest2::AppDriver`.
gc_e2e_app <- function(name = "geocoordr-e2e") {
  gc_skip_if_no_browser()

  # O AppDriver recusa iniciar quando o testthat acha que está no CRAN
  # (NOT_CRAN não definido). O escopo local evita mexer no resto da sessão.
  withr::local_envvar(NOT_CRAN = "true")

  shinytest2::AppDriver$new(
    app_dir = GC_ROOT,
    name = name,
    load_timeout = 90 * 1000,
    timeout = 25 * 1000,
    view = FALSE
  )
}

#' Abre o app e o fecha ao fim do teste atual
local_gc_e2e_app <- function(name = "geocoordr-e2e", env = parent.frame()) {
  app <- gc_e2e_app(name)
  withr::defer(app$stop(), envir = env)
  app
}

# ----------------------------------------------------------------- helpers ---

#' Preenche campos e espera o Shiny ficar ocioso
gc_e2e_inputs <- function(app, ...) {
  app$set_inputs(..., wait_ = FALSE)
  app$wait_for_idle(timeout = 25 * 1000)
  invisible(app)
}

#' Troca a aba do painel de resultados (Tabela, Lados, Exportar, ...)
gc_e2e_results_tab <- function(app, aba) {
  js <- sprintf(
    "(function(){
       var el = document.querySelector('#resultados-abas a[data-value=%s]');
       if (!el) return false;
       if (window.bootstrap && bootstrap.Tab) {
         bootstrap.Tab.getOrCreateInstance(el).show();
       } else {
         el.click();
       }
       return true;
     })()",
    jsonlite::toJSON(aba, auto_unbox = TRUE)
  )
  testthat::expect_true(app$get_js(js))
  app$wait_for_idle(timeout = 25 * 1000)
  invisible(app)
}

#' Troca a página da barra superior (Converter, Ajuda, Sobre)
gc_e2e_nav <- function(app, pagina) {
  js <- sprintf(
    "(function(){
       var el = Array.from(document.querySelectorAll('.navbar a.nav-link'))
         .find(function(e) { return e.textContent.trim() === %s; });
       if (!el) return false;
       if (window.bootstrap && bootstrap.Tab) {
         bootstrap.Tab.getOrCreateInstance(el).show();
       } else {
         el.click();
       }
       return true;
     })()",
    jsonlite::toJSON(pagina, auto_unbox = TRUE)
  )
  testthat::expect_true(app$get_js(js))
  app$wait_for_idle(timeout = 25 * 1000)
  invisible(app)
}

#' Texto visível de uma página estática (Ajuda/Sobre)
gc_e2e_page_text <- function(app) {
  app$get_js(
    "(function(){
       var el = Array.from(document.querySelectorAll('.gc-help-page'))
         .find(function(e) { return e.offsetParent !== null; });
       return el ? el.innerText : '';
     })()"
  )
}

#' Espera uma tabela DT desenhar as linhas e devolve o texto do corpo
gc_e2e_dt_text <- function(app, seletor, linhas = 1L) {
  js <- sprintf(
    "document.querySelectorAll(%s).length >= %d",
    jsonlite::toJSON(paste0(seletor, " tbody tr"), auto_unbox = TRUE),
    as.integer(linhas)
  )
  app$wait_for_js(js, timeout = 25 * 1000)
  app$get_text(paste(seletor, "tbody"))
}

#' Texto da tabela principal de resultados
#'
#' @param linhas número mínimo de linhas que precisa aparecer.
gc_e2e_table_text <- function(app, linhas = 1L) {
  gc_e2e_dt_text(app, "#resultados-tabela", linhas)
}

#' Valor de uma saída renderizada (HTML/texto), sempre como string
gc_e2e_output <- function(app, id) {
  valor <- app$get_value(output = id)
  if (is.null(valor) || !length(valor)) {
    return("")
  }
  paste(as.character(valor), collapse = "\n")
}

#' O painel de resultados está mostrando algum erro no topo?
gc_e2e_has_error_alert <- function(app) {
  isTRUE(app$get_js(
    "document.querySelectorAll('#resultados-alerta_erros .gc-alerta').length > 0"
  ))
}

#' Um elemento está visível na página?
#'
#' Não basta olhar `offsetParent`: várias saídas do bslib usam
#' `display: contents` (sem caixa própria), mas o conteúdo continua visível.
gc_e2e_visible <- function(app, seletor) {
  js <- sprintf(
    "(function(){
       var el = document.querySelector(%s);
       if (!el) return false;
       var p = el;
       while (p && p !== document.documentElement) {
         var s = getComputedStyle(p);
         if (s.display === 'none' || s.visibility === 'hidden') return false;
         p = p.parentElement;
       }
       function temCaixa(node) {
         var r = node.getBoundingClientRect();
         return r.width > 0 && r.height > 0;
       }
       if (temCaixa(el)) return true;
       return Array.from(el.querySelectorAll('*')).some(temCaixa);
     })()",
    jsonlite::toJSON(seletor, auto_unbox = TRUE)
  )
  isTRUE(app$get_js(js))
}

#' Conteúdo de um arquivo baixado pelo app
gc_e2e_download <- function(app, output) {
  arquivo <- app$get_download(output)
  testthat::expect_true(file.exists(arquivo))
  arquivo
}
