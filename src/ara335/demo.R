# demo.R — demonstração determinística do ARA 335.
# ARA 335 — Análise Real, por allyxzs.
# Todos os números são calculados pelo código (não há valores fixos):
# o bloco de demo do README é byte a byte igual a esta saída.

fmt6 <- function(x) sprintf("%.6f", x)

texto_demo <- function() {
  linhas <- c(
    "ARA 335 — Análise Real",
    "O infinito, um limite de cada vez.",
    "",
    "== Sequências ==",
    paste0("(1 + 1/n)^n → e ≈ ", fmt6(limite_sequencia(seq_euler)$valor)),
    paste0("1/n → ", fmt6(limite_sequencia(seq_um_sobre_n)$valor)),
    paste0("n/(n+1) → ", fmt6(limite_sequencia(seq_razao)$valor)),
    paste0("(-1)^n: subsequência par → ",
           fmt6(limite_subsequencia(seq_sinal, seq(2, 100, by = 2))$valor),
           ", ímpar → ",
           fmt6(limite_subsequencia(seq_sinal, seq(1, 99, by = 2))$valor)),
    paste0("√2 por Newton: ", fmt6(newton_raiz2()$valor)),
    "",
    "== Séries ==",
    paste0("Série harmônica alternada → ln 2 ≈ ",
           fmt6(soma_parcial(termo_alternada, 2000000))),
    paste0("ζ(2) = Σ 1/n² → π²/6 ≈ ",
           fmt6(soma_parcial(termo_p2, 2000000))),
    paste0("Σ 1/n! → e ≈ ", fmt6(soma_parcial(termo_exp, 15, inicio = 0))),
    paste0("1/2 + 1/4 + 1/8 + ... = ",
           fmt6(soma_parcial(termo_geometrica, 50))),
    "",
    "== Derivadas ==",
    paste0("(x²)' em x=2 é ",
           fmt6(derivada_def(funcao_de_expr("x^2"), 2)$valor)),
    paste0("(sen)' em x=0 é ",
           fmt6(derivada_def(funcao_de_expr("sin(x)"), 0)$valor)),
    "",
    "== Integrais ==",
    paste0("∫₀¹ x² dx = 1/3 ≈ ",
           fmt6(simpson(funcao_de_expr("x^2"), 0, 1))),
    paste0("∫₀^π sen x dx = ",
           fmt6(simpson(funcao_de_expr("sin(x)"), 0, pi))),
    "",
    "== Taylor ==",
    paste0("e^x em 0, ordem 5: ",
           taylor_texto(taylor("exp", 5)$coeficientes)),
    "",
    "== Teorema do Valor Intermediário ==",
    paste0("Raiz de x² - 2 em [1, 2]: ",
           fmt6(bissecao(funcao_de_expr("x^2 - 2"), 1, 2)$raiz)),
    "",
    "== Somas de Riemann ==",
    paste0("Soma inferior de x² em [0,1] (n=100): ",
           fmt6(somas_riemann(funcao_de_expr("x^2"), 0, 1, 100)$inferior)),
    paste0("Soma superior de x² em [0,1] (n=100): ",
           fmt6(somas_riemann(funcao_de_expr("x^2"), 0, 1, 100)$superior))
  )
  paste(linhas, collapse = "\n")
}

mostra_demo <- function() {
  cat(texto_demo(), "\n", sep = "")
}
