# test_ara335.R — testes do ARA 335.
# Rode na raiz do projeto: make test
# Sai com código 1 se algum teste falhar.

# Localiza a raiz do projeto a partir deste arquivo.
args_completos <- commandArgs(trailingOnly = FALSE)
arquivo <- grep("--file=", args_completos, value = TRUE)
if (length(arquivo) > 0) {
  dir_teste <- dirname(normalizePath(sub("--file=", "", arquivo[1])))
  raiz <- dirname(dir_teste)
} else {
  raiz <- getwd()
}
setwd(raiz)

source("src/ara335/sequencias.R")
source("src/ara335/series.R")
source("src/ara335/analise.R")
source("src/ara335/json.R")
source("src/ara335/web.R")
source("src/ara335/demo.R")

total <- 0
passou <- 0
falhas <- c()

teste <- function(nome, cond) {
  total <<- total + 1
  if (isTRUE(cond)) {
    passou <<- passou + 1
  } else {
    falhas <<- c(falhas, nome)
    cat("FALHOU:", nome, "\n")
  }
}

perto <- function(a, b, tol = 1e-6) abs(a - b) < tol

contem <- function(texto, pedaco) grepl(pedaco, texto, fixed = TRUE)

# ---------- Sequências ----------

teste("seq: 1/n -> 0", perto(limite_sequencia(seq_um_sobre_n)$valor, 0, 1e-5))
teste("seq: (1+1/n)^n -> e", perto(limite_sequencia(seq_euler)$valor, exp(1), 1e-5))
teste("seq: n/(n+1) -> 1", perto(limite_sequencia(seq_razao)$valor, 1, 1e-5))
teste("seq: (1/2)^n -> 0", perto(limite_sequencia(seq_geom_meio)$valor, 0, 1e-5))
teste("seq: verifica ε-N de 1/n para L=0",
      verifica_limite(seq_um_sobre_n, 0)$verificado)
teste("seq: verifica ε-N de (1+1/n)^n para L=e",
      verifica_limite(seq_euler, exp(1))$verificado)
teste("seq: 1/n é de Cauchy", eh_cauchy(seq_um_sobre_n)$cauchy)
teste("seq: (-1)^n não é de Cauchy", !eh_cauchy(seq_sinal)$cauchy)
teste("seq: n/(n+1) é crescente", monotona_limitada(seq_razao)$crescente)
teste("seq: 1/n é decrescente", monotona_limitada(seq_um_sobre_n)$decrescente)
teste("seq: Bolzano-Weierstrass, (-1)^n par -> 1",
      perto(limite_subsequencia(seq_sinal, seq(2, 100, by = 2))$valor, 1))
teste("seq: Bolzano-Weierstrass, (-1)^n ímpar -> -1",
      perto(limite_subsequencia(seq_sinal, seq(1, 99, by = 2))$valor, -1))
teste("seq: Newton converge para √2",
      perto(newton_raiz2()$valor, sqrt(2), 1e-9))
teste("seq: Newton faz 6 iterações",
      length(newton_raiz2()$iteracoes) == 7)

# ---------- Séries ----------

teste("série: geométrica 10 termos = 1 - 2^-10",
      perto(soma_parcial(termo_geometrica, 10), 1 - 2^(-10), 1e-12))
teste("série: harmônica 1000 termos ≈ 7,485471",
      perto(soma_parcial(termo_harmonica, 1000), 7.485470860550345, 1e-6))
teste("série: alternada -> ln 2",
      perto(soma_parcial(termo_alternada, 100000), log(2), 1e-4))
teste("série: ζ(2) -> π²/6",
      perto(soma_parcial(termo_p2, 100000), pi^2 / 6, 1e-4))
teste("série: Σ 1/n! -> e",
      perto(soma_parcial(termo_exp, 15, inicio = 0), exp(1), 1e-12))
teste("série: ζ(3) parcial entre 1,20 e 1,21",
      soma_parcial(termo_p3, 10000) > 1.20 &&
        soma_parcial(termo_p3, 10000) < 1.21)
teste("série: razão de Σ 1/n! -> 0",
      teste_razao(termo_exp)$limite < 0.01)
teste("série: razão de Σ 1/n! diz que converge",
      teste_razao(termo_exp)$conclusao == "converge absolutamente")
teste("série: razão da geométrica -> 1/2",
      perto(teste_razao(termo_geometrica)$limite, 0.5, 1e-4))
teste("série: raiz da geométrica -> 1/2",
      perto(teste_raiz(termo_geometrica)$limite, 0.5, 1e-4))
teste("série: raiz da harmônica é inconclusiva",
      teste_raiz(termo_harmonica)$conclusao == "inconclusivo")
teste("série: razão da alternada é inconclusiva (L -> 1)",
      teste_razao(termo_alternada)$conclusao == "inconclusivo")
teste("série: Leibniz, termos decrescentes",
      leibniz(termo_harmonica)$decrescente)
teste("série: Leibniz, termos tendem a 0",
      leibniz(termo_harmonica)$vai_a_zero)
teste("série: alternada é condicionalmente convergente",
      absoluta_ou_condicional(termo_alternada, termo_harmonica)$classificacao ==
        "condicionalmente convergente")
teste("série: p2 é absolutamente convergente",
      absoluta_ou_condicional(termo_p2, termo_p2)$classificacao ==
        "absolutamente convergente")
teste("série: tipo desconhecido dá erro",
      inherits(tryCatch(serie_por_tipo("xyz"), error = function(e) e),
               "error"))

# ---------- Análise: continuidade e limites ----------

teste("análise: x² é contínua em 2",
      testa_continuidade(funcao_de_expr("x^2"), 2)$continua)
teste("análise: |x| é contínua em 0",
      testa_continuidade(funcao_de_expr("abs(x)"), 0)$continua)
teste("análise: limite lateral de |x| em 0 pela esquerda é 0",
      perto(limite_lateral(funcao_de_expr("abs(x)"), 0, "esquerda")$limite, 0, 1e-6))
teste("análise: limite lateral de |x| em 0 pela direita é 0",
      perto(limite_lateral(funcao_de_expr("abs(x)"), 0, "direita")$limite, 0, 1e-6))
teste("análise: 1/x explode pela esquerda em 0",
      limite_lateral(funcao_de_expr("1/x"), 0, "esquerda")$limite < -1e6)

# ---------- Análise: TVI e Weierstrass ----------

teste("análise: bisseção acha √2",
      perto(bissecao(funcao_de_expr("x^2 - 2"), 1, 2)$raiz, sqrt(2), 1e-9))
teste("análise: bisseção acha raiz de cos(x) - x",
      perto(bissecao(funcao_de_expr("cos(x) - x"), 0, 1)$raiz,
            0.7390851332151607, 1e-6))
teste("análise: bisseção sem troca de sinal dá erro",
      inherits(tryCatch(bissecao(funcao_de_expr("x^2 + 1"), 0, 1),
                        error = function(e) e), "error"))
teste("análise: Weierstrass, máx de sen em [0,π] é 1",
      perto(weierstrass(funcao_de_expr("sin(x)"), 0, pi)$maximo, 1, 1e-6))
teste("análise: Weierstrass, mín de x² em [-1,2] é 0",
      perto(weierstrass(funcao_de_expr("x^2"), -1, 2)$minimo, 0, 1e-6))
teste("análise: Weierstrass, máx de x² em [-1,2] é 4",
      perto(weierstrass(funcao_de_expr("x^2"), -1, 2)$maximo, 4, 1e-6))

# ---------- Análise: derivadas ----------

teste("análise: (x²)' em 2 é 4",
      perto(derivada_def(funcao_de_expr("x^2"), 2)$valor, 4))
teste("análise: (sen)' em 0 é 1",
      perto(derivada_def(funcao_de_expr("sin(x)"), 0)$valor, 1))
teste("análise: (e^x)' em 0 é 1",
      perto(derivada_def(funcao_de_expr("exp(x)"), 0)$valor, 1))
teste("análise: (x³)' em 1 é 3",
      perto(derivada_def(funcao_de_expr("x^3"), 1)$valor, 3))
teste("análise: cadeia, (sen(x²))' em 1 é 2cos(1)",
      perto(derivada_def(funcao_de_expr("sin(x^2)"), 1)$valor, 2 * cos(1)))
teste("análise: produto, (x e^x)' em 0 é 1",
      perto(derivada_def(funcao_de_expr("x*exp(x)"), 0)$valor, 1))

# ---------- Análise: Taylor ----------

teste("análise: Taylor de e^x ordem 5",
      all(perto(taylor("exp", 5)$coeficientes,
                c(1, 1, 1 / 2, 1 / 6, 1 / 24, 1 / 120), 1e-12)))
teste("análise: Taylor de sen ordem 5",
      all(perto(taylor("sin", 5)$coeficientes,
                c(0, 1, 0, -1 / 6, 0, 1 / 120), 1e-12)))
teste("análise: Taylor de cos ordem 4",
      all(perto(taylor("cos", 4)$coeficientes,
                c(1, 0, -1 / 2, 0, 1 / 24), 1e-12)))
teste("análise: texto de Taylor de e^x ordem 5",
      taylor_texto(taylor("exp", 5)$coeficientes) ==
        "1 + x + x^2/2 + x^3/6 + x^4/24 + x^5/120")
teste("análise: texto de Taylor de sen ordem 5",
      taylor_texto(taylor("sin", 5)$coeficientes) == "x - x^3/6 + x^5/120")
teste("análise: resto de Lagrange de e^x é pequeno",
      resto_lagrange("exp", 5, 0.5) < 1e-3)
teste("análise: resto de Lagrange de sen é pequeno",
      resto_lagrange("sin", 5, 0.5) < 1e-4)
teste("análise: Taylor de função desconhecida dá erro",
      inherits(tryCatch(taylor("xyz", 3), error = function(e) e), "error"))

# ---------- Análise: integrais ----------

teste("análise: somas de Riemann de x² em [0,1]",
      perto(somas_riemann(funcao_de_expr("x^2"), 0, 1, 100)$inferior,
            0.32835, 1e-9) &&
        perto(somas_riemann(funcao_de_expr("x^2"), 0, 1, 100)$superior,
              0.33835, 1e-9))
teste("análise: trapézio de x² em [0,1] ≈ 1/3",
      perto(trapezio(funcao_de_expr("x^2"), 0, 1), 1 / 3, 1e-4))
teste("análise: Simpson de x² em [0,1] = 1/3",
      perto(simpson(funcao_de_expr("x^2"), 0, 1), 1 / 3, 1e-9))
teste("análise: Simpson de sen em [0,π] = 2",
      perto(simpson(funcao_de_expr("sin(x)"), 0, pi), 2, 1e-9))
teste("análise: Simpson de e^x em [0,1] = e - 1",
      perto(simpson(funcao_de_expr("exp(x)"), 0, 1), exp(1) - 1, 1e-9))
teste("análise: TFC, derivada da integral de x² em 1 é 1",
      perto(tfc(funcao_de_expr("x^2"), 0, 1)$derivada_de_f, 1, 1e-4))

# ---------- JSON ----------

teste("json: escapa aspas",
      json_str("a\"b") == "\"a\\\"b\"")
teste("json: número com 6 casas",
      json_num(1 / 3) == "0.333333")
teste("json: objeto",
      json_obj(c(json_par("a", json_num(1)), json_par("b", json_bool(TRUE)))) ==
        "{\"a\":1.000000,\"b\":true}")
teste("json: array de números",
      json_arr_num(c(1, 2)) == "[1.000000,2.000000]")

# ---------- Web (despachante, sem socket) ----------

teste("web: GET / retorna 200",
      responder("GET", "/", "")$status == 200)
teste("web: página inicial menciona ARA 335",
      contem(responder("GET", "/", "")$corpo, "ARA 335"))
teste("web: GET /api/serie alternada retorna 200",
      responder("GET", "/api/serie", "tipo=alternada")$status == 200)
teste("web: API serie mostra ln 2",
      contem(responder("GET", "/api/serie", "tipo=alternada")$corpo, "0.693"))
teste("web: /api/serie sem tipo retorna 400",
      responder("GET", "/api/serie", "")$status == 400)
teste("web: /api/serie com tipo inválido retorna 400",
      responder("GET", "/api/serie", "tipo=xyz")$status == 400)
teste("web: GET /api/limite (1+1/n)^n retorna 200",
      responder("GET", "/api/limite", "seq=(1%2B1%2Fn)%5En")$status == 200)
teste("web: API limite mostra 2.71828",
      contem(responder("GET", "/api/limite", "seq=(1%2B1%2Fn)%5En")$corpo,
             "2.71828"))
teste("web: /api/limite sem seq retorna 400",
      responder("GET", "/api/limite", "")$status == 400)
teste("web: GET /api/derivada x^2 em 2 retorna 200",
      responder("GET", "/api/derivada", "f=x%5E2&x=2")$status == 200)
teste("web: API derivada mostra 4.000000",
      contem(responder("GET", "/api/derivada", "f=x%5E2&x=2")$corpo,
             "4.000000"))
teste("web: /api/derivada sem x retorna 400",
      responder("GET", "/api/derivada", "f=x%5E2")$status == 400)
teste("web: GET /api/integral x^2 em [0,1] retorna 200",
      responder("GET", "/api/integral", "f=x%5E2&a=0&b=1")$status == 200)
teste("web: API integral mostra 0.333333",
      contem(responder("GET", "/api/integral", "f=x%5E2&a=0&b=1")$corpo,
             "0.333333"))
teste("web: /api/integral com intervalo inválido retorna 400",
      responder("GET", "/api/integral", "f=x%5E2&a=1&b=0")$status == 400)
teste("web: GET /api/grafico.svg retorna 200",
      responder("GET", "/api/grafico.svg", "")$status == 200)
teste("web: grafico.svg é um SVG",
      contem(responder("GET", "/api/grafico.svg", "")$corpo, "<svg"))
teste("web: rota desconhecida retorna 404",
      responder("GET", "/api/inexistente", "")$status == 404)
teste("web: POST retorna 405",
      responder("POST", "/", "")$status == 405)

# ---------- CLI ----------

teste("CLI: bin/ara335 é executável",
      system("test -x ./bin/ara335") == 0)
teste("CLI: --version imprime ARA 335 1.0.0",
      system("./bin/ara335 --version", intern = TRUE) == "ARA 335 1.0.0")
teste("CLI: demo é determinística",
      identical(system("./bin/ara335 demo", intern = TRUE),
                system("./bin/ara335 demo", intern = TRUE)))
teste("CLI: demo menciona o slogan",
      any(grepl("O infinito, um limite de cada vez.",
                system("./bin/ara335 demo", intern = TRUE), fixed = TRUE)))
teste("CLI: comando inválido sai com código não-zero",
      system("./bin/ara335 comando-invalido >/dev/null 2>&1") != 0)
teste("CLI: sem comando sai com código não-zero",
      system("./bin/ara335 >/dev/null 2>&1") != 0)
teste("CLI: limite (1+1/n)^n mostra 2.71828",
      any(grepl("2.71828",
                system("./bin/ara335 limite \"(1+1/n)^n\"", intern = TRUE),
                fixed = TRUE)))

# ---------- README e SVG ----------

linhas_readme <- readLines("README.md", warn = FALSE)
cercas <- which(linhas_readme == "```text")
# o bloco de demo é o cercado cujo conteúdo começa com o título da demo
ini <- NA_integer_
for (c in cercas) {
  if (c < length(linhas_readme) &&
      linhas_readme[c + 1] == "ARA 335 — Análise Real") {
    ini <- c
    break
  }
}
teste("README tem bloco de demo em ```text", !is.na(ini))
if (!is.na(ini)) {
  resto <- linhas_readme[(ini + 1):length(linhas_readme)]
  fim <- which(resto == "```")[1]
  bloco <- paste(resto[seq_len(fim - 1)], collapse = "\n")
  teste("bloco de demo do README é igual à saída real",
        identical(bloco, texto_demo()))
}

teste("assets/grafico.svg é igual à saída do gerador",
      identical(readChar("assets/grafico.svg",
                         file.info("assets/grafico.svg")$size),
                grafico_svg_texto()))

# ---------- Resumo ----------

cat(sprintf("\n%d/%d testes passaram\n", passou, total))
if (length(falhas) > 0) {
  cat("Falhas:\n")
  for (f in falhas) cat("  -", f, "\n")
  quit(status = 1)
}
