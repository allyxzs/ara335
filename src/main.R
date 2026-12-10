# main.R — CLI do ARA 335.
# ARA 335 — Análise Real, por allyxzs.
# Uso: bin/ara335 <comando> [argumentos]
# Comandos: demo, --version, limite, serie, derivada, integral, taylor, serve.
# Uso inválido sai com código diferente de zero e mensagem em português.

# Localiza os módulos a partir do caminho deste script.
args_completos <- commandArgs(trailingOnly = FALSE)
arquivo <- grep("--file=", args_completos, value = TRUE)
if (length(arquivo) > 0) {
  dir_script <- dirname(normalizePath(sub("--file=", "", arquivo[1])))
} else {
  dir_script <- getwd()
}
dir_src <- file.path(dir_script, "ara335")
if (!file.exists(file.path(dir_src, "sequencias.R"))) {
  dir_src <- file.path(getwd(), "src", "ara335")
}
source(file.path(dir_src, "sequencias.R"))
source(file.path(dir_src, "series.R"))
source(file.path(dir_src, "analise.R"))
source(file.path(dir_src, "json.R"))
source(file.path(dir_src, "web.R"))
source(file.path(dir_src, "demo.R"))

versao <- "ARA 335 1.0.0"

uso <- function() {
  message("Uso: bin/ara335 <comando> [argumentos]")
  message("")
  message("Comandos:")
  message("  demo                        mostra a demonstração do ARA 335")
  message("  --version                   mostra a versão")
  message("  limite <sequência>          limite de uma sequência em n")
  message("  serie <tipo>                série: harmonica, alternada,")
  message("                              geometrica, p2, p3, exp")
  message("  derivada <função> <ponto>   derivada pela definição")
  message("  integral <função> <a> <b>   integral de Riemann (Simpson)")
  message("  taylor <função> <ordem>     série de Taylor em 0")
  message("                              (exp, sin, cos, log1p, inv)")
  message("  serve [--port 3350]         sobe o servidor web local")
  message("")
  message("Exemplos: bin/ara335 limite \"(1+1/n)^n\"")
  message("          bin/ara335 derivada \"x^2\" 2")
  message("          bin/ara335 integral \"sin(x)\" 0 3.141592653589793")
}

erro <- function(msg) {
  message(paste0("erro: ", msg))
  1L
}

sequencia_por_nome <- function(nome) {
  switch(nome,
         "euler" = seq_euler,
         "1/n" = seq_um_sobre_n,
         "alternada" = seq_alternada,
         "razao" = seq_razao,
         "geom" = seq_geom_meio,
         NULL)
}

cmd_limite <- function(expr) {
  f <- sequencia_por_nome(expr)
  if (is.null(f)) {
    f <- tryCatch(sequencia_de_expr(expr),
                  error = function(e) NULL)
  }
  if (is.null(f)) return(erro(paste0("limite: sequência inválida: ", expr)))
  r <- tryCatch(limite_sequencia(f), error = function(e) NULL)
  if (is.null(r) || !is.finite(r$valor)) {
    return(erro("limite: não foi possível estimar o limite"))
  }
  cat(sprintf("%s → %s\n", expr, fmt6(r$valor)))
  cat(sprintf("estimado com n = %d (diferença entre n e 2n: %.2e)\n",
              r$n, r$diferenca))
  if (r$convergente) cat("a sequência converge\n")
  else cat("a sequência não parece convergir\n")
  0L
}

cmd_serie <- function(tipo) {
  s <- tryCatch(serie_por_tipo(tipo), error = function(e) NULL)
  if (is.null(s)) {
    return(erro(paste0("serie: tipo desconhecido: ", tipo,
                       " (use harmonica, alternada, geometrica, p2, p3, exp)")))
  }
  n <- 10000L
  soma <- soma_parcial(s$termo, n)
  cat(sprintf("Série %s: %s\n", s$nome, s$descricao))
  cat(sprintf("soma parcial com %d termos: %s\n", n, fmt6(soma)))
  if (!is.na(s$limite)) {
    cat(sprintf("limite teórico: %s\n", fmt6(s$limite)))
  }
  rz <- teste_razao(s$termo)
  cat(sprintf("teste da razão (L ≈ %.6f): %s\n", rz$limite, rz$conclusao))
  if (tipo == "alternada") {
    lb <- leibniz(termo_harmonica)
    cat(sprintf("critério de Leibniz: termos decrescentes: %s, tendem a 0: %s\n",
                if (lb$decrescente) "sim" else "não",
                if (lb$vai_a_zero) "sim" else "não"))
  }
  0L
}

cmd_derivada <- function(expr, ponto_txt) {
  x0 <- suppressWarnings(as.numeric(ponto_txt))
  if (is.na(x0)) return(erro("derivada: o ponto deve ser um número"))
  f <- tryCatch(funcao_de_expr(expr), error = function(e) NULL)
  if (is.null(f)) return(erro(paste0("derivada: função inválida: ", expr)))
  r <- tryCatch(derivada_def(f, x0), error = function(e) NULL)
  if (is.null(r) || !is.finite(r$valor)) {
    return(erro("derivada: não foi possível derivar"))
  }
  cat(sprintf("(%s)' em x=%s é %s\n", expr, format_num(x0), fmt6(r$valor)))
  cat("quocientes de Newton (h -> valor):\n")
  for (i in seq_along(r$hs)) {
    cat(sprintf("  h = %.0e -> %s\n", r$hs[i], fmt6(r$quocientes[i])))
  }
  0L
}

cmd_integral <- function(expr, a_txt, b_txt) {
  a <- suppressWarnings(as.numeric(a_txt))
  b <- suppressWarnings(as.numeric(b_txt))
  if (is.na(a) || is.na(b) || b <= a) {
    return(erro("integral: intervalo inválido, use a < b"))
  }
  f <- tryCatch(funcao_de_expr(expr), error = function(e) NULL)
  if (is.null(f)) return(erro(paste0("integral: função inválida: ", expr)))
  v_simpson <- tryCatch(simpson(f, a, b), error = function(e) NULL)
  if (is.null(v_simpson) || !is.finite(v_simpson)) {
    return(erro("integral: não foi possível integrar"))
  }
  v_trap <- trapezio(f, a, b)
  sr <- somas_riemann(f, a, b, 100)
  cat(sprintf("∫ %s dx de %s a %s (Simpson): %s\n",
              expr, format_num(a), format_num(b), fmt6(v_simpson)))
  cat(sprintf("trapézio: %s\n", fmt6(v_trap)))
  cat(sprintf("somas de Riemann (n=100): inferior %s, superior %s\n",
              fmt6(sr$inferior), fmt6(sr$superior)))
  0L
}

cmd_taylor <- function(nome, ordem_txt) {
  ordem <- suppressWarnings(as.integer(ordem_txt))
  if (is.na(ordem) || ordem < 0 || ordem > 12) {
    return(erro("taylor: a ordem deve ser um inteiro entre 0 e 12"))
  }
  t <- tryCatch(taylor(nome, ordem), error = function(e) NULL)
  if (is.null(t)) {
    return(erro(paste0("taylor: função desconhecida: ", nome,
                       " (use exp, sin, cos, log1p, inv)")))
  }
  cat(sprintf("Taylor de %s em 0, ordem %d:\n", t$nome, ordem))
  cat(paste0("  ", taylor_texto(t$coeficientes), "\n"))
  cat("coeficientes:")
  for (k in seq_along(t$coeficientes) - 1) {
    cat(sprintf("  a_%d = %s", k, fmt6(t$coeficientes[k + 1])))
  }
  cat("\n")
  x <- 0.5
  resto <- resto_lagrange(nome, ordem, x)
  cat(sprintf("resto de Lagrange em x=%.1f: |R_%d| <= %.2e\n",
              x, ordem, resto))
  0L
}

main <- function(args) {
  if (length(args) == 0) {
    uso()
    return(1L)
  }
  if (identical(args, "--version")) {
    cat(versao, "\n", sep = "")
    return(0L)
  }
  if (identical(args, "demo")) {
    mostra_demo()
    return(0L)
  }
  if (length(args) == 2 && args[1] == "limite") return(cmd_limite(args[2]))
  if (length(args) == 2 && args[1] == "serie") return(cmd_serie(args[2]))
  if (length(args) == 3 && args[1] == "derivada") {
    return(cmd_derivada(args[2], args[3]))
  }
  if (length(args) == 4 && args[1] == "integral") {
    return(cmd_integral(args[2], args[3], args[4]))
  }
  if (length(args) == 3 && args[1] == "taylor") {
    return(cmd_taylor(args[2], args[3]))
  }
  if (length(args) >= 1 && args[1] == "serve") {
    resto <- args[-1]
    if (length(resto) == 0) {
      serve(3350L)
      return(0L)
    }
    if (length(resto) == 2 && resto[1] == "--port") {
      porta <- suppressWarnings(as.integer(resto[2]))
      if (!is.na(porta) && porta > 0 && porta < 65536) {
        serve(porta)
        return(0L)
      }
      return(erro("porta inválida"))
    }
    return(erro("uso: bin/ara335 serve [--port 3350]"))
  }
  if (length(args) == 1) {
    return(erro(paste0("comando desconhecido: ", args[1])))
  }
  uso()
  1L
}

args <- commandArgs(trailingOnly = TRUE)
quit(status = main(args))
