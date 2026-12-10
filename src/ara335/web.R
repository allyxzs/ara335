# web.R — API HTTP do ARA 335 e servidor com socketConnection (R base).
# ARA 335 — Análise Real, por allyxzs.
# Limitação conhecida do R base: socketConnection com server=TRUE ignora
# o host e escuta em todas as interfaces (0.0.0.0); não há como restringir
# a 127.0.0.1 só com R base. O despachante responder() é puro e testável
# sem socket. Use o servidor só em rede local confiável.
#
# Rotas: / /api/serie /api/limite /api/derivada /api/integral /api/grafico.svg
# Contrato: 400 sem parâmetro ou com parâmetro inválido, 404 rota
# desconhecida, 405 não-GET.

# ---------- Query string ----------

decodifica_url <- function(s) {
  s <- gsub("+", " ", s, fixed = TRUE)
  bytes <- raw(0)
  i <- 1L
  n <- nchar(s)
  while (i <= n) {
    ch <- substr(s, i, i)
    if (ch == "%" && i + 2L <= n) {
      hex <- substr(s, i + 1L, i + 2L)
      if (grepl("^[0-9A-Fa-f]{2}$", hex)) {
        bytes <- c(bytes, as.raw(strtoi(hex, 16L)))
        i <- i + 3L
        next
      }
    }
    bytes <- c(bytes, charToRaw(ch))
    i <- i + 1L
  }
  rawToChar(bytes)
}

parametros <- function(query) {
  params <- list()
  if (nzchar(query)) {
    for (par in strsplit(query, "&", fixed = TRUE)[[1]]) {
      idx <- regexpr("=", par, fixed = TRUE)
      if (idx > 0) {
        k <- decodifica_url(substr(par, 1, idx - 1))
        v <- decodifica_url(substr(par, idx + 1, nchar(par)))
        params[[k]] <- v
      } else {
        params[[decodifica_url(par)]] <- ""
      }
    }
  }
  params
}

busca_param <- function(params, nome) {
  if (!is.null(params[[nome]])) params[[nome]] else NULL
}

# ---------- Respostas ----------

json_ok <- function(dados) list(status = 200L,
                                tipo = "application/json; charset=utf-8",
                                corpo = dados)

json_erro <- function(status, mensagem) {
  list(status = status, tipo = "application/json; charset=utf-8",
       corpo = json_obj(json_par("erro", json_str(mensagem))))
}

pagina_inicial <- function() {
  paste(
    "<!DOCTYPE html>",
    "<html lang=\"pt-BR\">",
    "<head>",
    "<meta charset=\"utf-8\">",
    "<title>ARA 335 — Análise Real</title>",
    "</head>",
    "<body>",
    "<h1>ARA 335 — Análise Real</h1>",
    "<p><em>O infinito, um limite de cada vez.</em></p>",
    "<p>Agente de análise real em R, por allyxzs. Sequências e séries,",
    "continuidade, derivadas, Taylor e integral de Riemann.</p>",
    "<h2>API</h2>",
    "<ul>",
    "<li><code>/api/serie?tipo=alternada</code> — série e limite</li>",
    "<li><code>/api/limite?seq=(1%2B1%2Fn)%5En</code> — limite de sequência</li>",
    "<li><code>/api/derivada?f=x%5E2&amp;x=2</code> — derivada pela definição</li>",
    "<li><code>/api/integral?f=x%5E2&amp;a=0&amp;b=1</code> — integral de Riemann</li>",
    "<li><code>/api/grafico.svg</code> — gráfico em SVG</li>",
    "</ul>",
    "<p>Exemplos: Σ (-1)^(n+1)/n = ln 2; (x²)' em x=2 é 4;",
    "∫₀¹ x² dx = 1/3.</p>",
    "</body>",
    "</html>",
    "",
    sep = "\n")
}

# ---------- Gráfico SVG (gerado pelo próprio código) ----------

grafico_svg_texto <- function() {
  # Somas parciais da série harmônica alternada convergindo para ln 2.
  n <- 200
  s <- somas_parciais(termo_alternada, n)
  arquivo <- tempfile(fileext = ".svg")
  svg(arquivo, width = 8, height = 5)
  tryCatch({
    plot(seq_len(n), s, type = "l", col = "#1a5276", lwd = 2,
         xlab = "n (termos)", ylab = "S_n",
         main = "Série harmônica alternada → ln 2")
    abline(h = log(2), col = "#27ae60", lty = 2, lwd = 2)
    legend("bottomright", legend = c("S_n", "ln 2 ≈ 0,693147"),
           col = c("#1a5276", "#27ae60"), lty = c(1, 2), lwd = 2)
  }, finally = dev.off())
  txt <- paste(readLines(arquivo, warn = FALSE), collapse = "\n")
  unlink(arquivo)
  # O arquivo termina com quebra de linha (convenção POSIX): o editor
  # web do GitHub sempre salva assim, então o gerador emite igual.
  paste0(txt, "\n")
  }

# ---------- Despachante ----------

responder <- function(metodo, caminho, query) {
  if (metodo != "GET") {
    return(json_erro(405L, "método não permitido, use GET"))
  }
  if (caminho == "/") {
    return(list(status = 200L, tipo = "text/html; charset=utf-8",
                corpo = pagina_inicial()))
  }
  if (caminho == "/api/serie") {
    params <- parametros(query)
    tipo <- busca_param(params, "tipo")
    if (is.null(tipo) || tipo == "") {
      return(json_erro(400L, "parâmetro tipo é obrigatório"))
    }
    s <- tryCatch(serie_por_tipo(tipo),
                  error = function(e) NULL)
    if (is.null(s)) {
      return(json_erro(400L, paste0("tipo de série desconhecido: ", tipo)))
    }
    n <- 10000L
    inicio <- if (is.null(s$inicio)) 1L else s$inicio
    soma <- soma_parcial(s$termo, n, inicio = inicio)
    corpo <- json_obj(c(
      json_par("tipo", json_str(tipo)),
      json_par("nome", json_str(s$nome)),
      json_par("soma_parcial", json_num(soma)),
      json_par("termos", json_num(n, 0)),
      json_par("limite", if (is.na(s$limite)) json_null() else json_num(s$limite)),
      json_par("descricao", json_str(s$descricao))))
    return(json_ok(corpo))
  }
  if (caminho == "/api/limite") {
    params <- parametros(query)
    expr <- busca_param(params, "seq")
    if (is.null(expr) || expr == "") {
      return(json_erro(400L, "parâmetro seq é obrigatório"))
    }
    f <- tryCatch(sequencia_de_expr(expr), error = function(e) NULL)
    if (is.null(f)) {
      return(json_erro(400L, paste0("sequência inválida: ", expr)))
    }
    r <- tryCatch(limite_sequencia(f), error = function(e) NULL)
    if (is.null(r) || !is.finite(r$valor)) {
      return(json_erro(400L, "não foi possível estimar o limite"))
    }
    corpo <- json_obj(c(
      json_par("seq", json_str(expr)),
      json_par("valor", json_num(r$valor)),
      json_par("n", json_num(r$n, 0)),
      json_par("convergente", json_bool(r$convergente))))
    return(json_ok(corpo))
  }
  if (caminho == "/api/derivada") {
    params <- parametros(query)
    expr <- busca_param(params, "f")
    x_txt <- busca_param(params, "x")
    if (is.null(expr) || expr == "" || is.null(x_txt) || x_txt == "") {
      return(json_erro(400L, "parâmetros f e x são obrigatórios"))
    }
    x0 <- suppressWarnings(as.numeric(x_txt))
    if (is.na(x0)) {
      return(json_erro(400L, "x deve ser um número"))
    }
    f <- tryCatch(funcao_de_expr(expr), error = function(e) NULL)
    if (is.null(f)) {
      return(json_erro(400L, paste0("função inválida: ", expr)))
    }
    r <- tryCatch(derivada_def(f, x0), error = function(e) NULL)
    if (is.null(r) || !is.finite(r$valor)) {
      return(json_erro(400L, "não foi possível derivar"))
    }
    corpo <- json_obj(c(
      json_par("f", json_str(expr)),
      json_par("x", json_num(x0)),
      json_par("derivada", json_num(r$valor))))
    return(json_ok(corpo))
  }
  if (caminho == "/api/integral") {
    params <- parametros(query)
    expr <- busca_param(params, "f")
    a_txt <- busca_param(params, "a")
    b_txt <- busca_param(params, "b")
    if (is.null(expr) || expr == "" || is.null(a_txt) || a_txt == "" ||
        is.null(b_txt) || b_txt == "") {
      return(json_erro(400L, "parâmetros f, a e b são obrigatórios"))
    }
    a <- suppressWarnings(as.numeric(a_txt))
    b <- suppressWarnings(as.numeric(b_txt))
    if (is.na(a) || is.na(b) || b <= a) {
      return(json_erro(400L, "intervalo inválido: use a < b"))
    }
    f <- tryCatch(funcao_de_expr(expr), error = function(e) NULL)
    if (is.null(f)) {
      return(json_erro(400L, paste0("função inválida: ", expr)))
    }
    valor <- tryCatch(simpson(f, a, b), error = function(e) NULL)
    if (is.null(valor) || !is.finite(valor)) {
      return(json_erro(400L, "não foi possível integrar"))
    }
    corpo <- json_obj(c(
      json_par("f", json_str(expr)),
      json_par("a", json_num(a)),
      json_par("b", json_num(b)),
      json_par("integral", json_num(valor)),
      json_par("metodo", json_str("Simpson"))))
    return(json_ok(corpo))
  }
  if (caminho == "/api/grafico.svg") {
    svg_txt <- tryCatch(grafico_svg_texto(), error = function(e) NULL)
    if (is.null(svg_txt)) {
      return(json_erro(400L, "não foi possível gerar o gráfico"))
    }
    return(list(status = 200L, tipo = "image/svg+xml; charset=utf-8",
                corpo = svg_txt))
  }
  json_erro(404L, "rota desconhecida")
}

# ---------- Servidor HTTP ----------

status_texto <- function(status) {
  switch(as.character(status),
         "200" = "OK",
         "400" = "Bad Request",
         "404" = "Not Found",
         "405" = "Method Not Allowed",
         "OK")
}

resposta_http <- function(status, tipo, corpo) {
  paste0("HTTP/1.1 ", status, " ", status_texto(status), "\r\n",
         "Content-Type: ", tipo, "\r\n",
         "Content-Length: ", nchar(corpo, type = "bytes"), "\r\n",
         "Connection: close\r\n\r\n", corpo)
}

serve <- function(porta) {
  cat(sprintf("ARA 335 servindo em http://127.0.0.1:%d\n", porta))
  cat("Atenção: o socket do R base escuta em todas as interfaces;\n")
  cat("use só em rede local confiável. Pressione Ctrl+C para parar.\n")
  repeat {
    con <- socketConnection(host = "127.0.0.1", port = porta, server = TRUE,
                            blocking = TRUE, open = "a+b")
    linha <- tryCatch(readLines(con, n = 1, warn = FALSE),
                      error = function(e) character(0))
    # Lê os cabeçalhos até a linha vazia.
    repeat {
      h <- tryCatch(readLines(con, n = 1, warn = FALSE),
                    error = function(e) character(0))
      if (length(h) == 0 || h == "") break
    }
    metodo <- ""
    alvo <- ""
    if (length(linha) > 0 && nzchar(linha)) {
      partes <- strsplit(linha, " ", fixed = TRUE)[[1]]
      if (length(partes) >= 2) {
        metodo <- partes[1]
        alvo <- partes[2]
      }
    }
    caminho <- alvo
    query <- ""
    idx <- regexpr("?", alvo, fixed = TRUE)
    if (idx > 0) {
      caminho <- substr(alvo, 1, idx - 1)
      query <- substr(alvo, idx + 1, nchar(alvo))
    }
    r <- tryCatch(responder(metodo, caminho, query),
                  error = function(e) json_erro(400L, "requisição inválida"))
    resp <- resposta_http(r$status, r$tipo, r$corpo)
    tryCatch(writeBin(charToRaw(resp), con), error = function(e) NULL)
    tryCatch(close(con), error = function(e) NULL)
  }
}
