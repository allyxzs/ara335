# series.R — séries numéricas: somas parciais, testes de convergência.
# ARA 335 — Análise Real, por allyxzs.

# ---------- Termos conhecidos (funções de k, vetorizadas) ----------

termo_harmonica <- function(k) 1 / k

termo_alternada <- function(k) (-1)^(k + 1) / k

termo_geometrica <- function(k) (1 / 2)^k

termo_p2 <- function(k) 1 / k^2

termo_p3 <- function(k) 1 / k^3

termo_exp <- function(k) 1 / factorial(k)

# Soma parcial S_n = a_inicio + ... + a_n (vetorizada, sem laço).
# A maioria das séries começa em k=1; a série de e começa em k=0.
soma_parcial <- function(termo, n, inicio = 1) {
  sum(termo(seq(inicio, n)))
}

# Somas parciais S_1 ... S_n (para o gráfico).
somas_parciais <- function(termo, n, inicio = 1) {
  cumsum(termo(seq(inicio, n)))
}

# ---------- Testes de convergência ----------

# Razão |a_{n+1} / a_n| estimada de forma estável: se os termos
# estouram (ex.: 1/n! com n grande vira 0 por overflow do fatorial),
# tenta n menores. A tolerância escala com 1/n porque o erro da
# estimativa é da ordem de 1/n (séries tipo 1/n têm razão 1 - 1/n).
razao_estavel <- function(termo, n) {
  for (m in c(n, 100, 50, 10)) {
    a1 <- abs(termo(m))
    a2 <- abs(termo(m + 1))
    r <- a2 / a1
    if (is.finite(r) && r > 0) return(list(r = r, n_usado = m))
  }
  list(r = NA_real_, n_usado = n)
}

classifica_teste <- function(r, n_usado) {
  tol <- max(1e-3, 10 / n_usado)
  if (is.na(r)) return("inconclusivo")
  if (r < 1 - tol) "converge absolutamente"
  else if (r > 1 + tol) "diverge"
  else "inconclusivo"
}

# Teste da razão: L = lim |a_{n+1} / a_n|.
# L < 1 converge (absolutamente), L > 1 diverge, L = 1 inconclusivo.
teste_razao <- function(termo, n = 100000) {
  est <- razao_estavel(termo, n)
  list(limite = est$r, conclusao = classifica_teste(est$r, est$n_usado))
}

# Teste da raiz: L = lim |a_n|^(1/n).
# Com n grande o termo pode underflow para 0; nesse caso tenta n menor.
teste_raiz <- function(termo, n = 100000) {
  for (m in c(n, 1000, 100, 10)) {
    a <- abs(termo(m))
    if (a > 0 && is.finite(a)) {
      r <- a^(1 / m)
      if (is.finite(r)) {
        return(list(limite = r, conclusao = classifica_teste(r, m)))
      }
    }
  }
  list(limite = 0, conclusao = classifica_teste(0, n))
}

# Critério de Leibniz: termos alternados, |a_n| decrescente e -> 0.
# Devolve os três checks e o erro máximo após N termos (<= |a_{N+1}|).
leibniz <- function(termo_abs, n = 10000) {
  vals <- termo_abs(seq_len(n))
  decrescente <- all(diff(vals) <= 0)
  vai_a_zero <- abs(vals[n]) < 1e-3
  list(decrescente = decrescente, vai_a_zero = vai_a_zero,
       erro_apos_n = termo_abs(n + 1),
       converge_condicionalmente = decrescente && vai_a_zero)
}

# Absoluta ou condicional: soma de |a_k| converge?
# (estimada com N termos e comparada com o crescimento)
absoluta_ou_condicional <- function(termo, termo_abs, n = 10000) {
  soma <- soma_parcial(termo, n)
  soma_abs <- soma_parcial(termo_abs, n)
  soma_abs_dobro <- soma_parcial(termo_abs, 2 * n)
  # se a soma dos módulos ainda cresce muito, diverge (não é absoluta)
  crescimento <- soma_abs_dobro - soma_abs
  list(soma = soma, soma_abs = soma_abs,
       absoluta = crescimento < 1e-3,
       classificacao = if (crescimento < 1e-3) "absolutamente convergente"
                       else "condicionalmente convergente")
}

# ---------- Séries conhecidas, com limite teórico ----------

# Cada entrada: nome, termo, termo absoluto, limite teórico (ou NA).
series_conhecidas <- list(
  harmonica = list(
    nome = "harmônica", termo = termo_harmonica, termo_abs = termo_harmonica,
    limite = NA_real_, descricao = "Σ 1/n diverge (lenta)"),
  alternada = list(
    nome = "harmônica alternada", termo = termo_alternada,
    termo_abs = termo_harmonica,
    limite = log(2), descricao = "Σ (-1)^(n+1)/n = ln 2"),
  geometrica = list(
    nome = "geométrica 1/2", termo = termo_geometrica,
    termo_abs = termo_geometrica,
    limite = 1, descricao = "Σ (1/2)^n = 1"),
  p2 = list(
    nome = "p-série p=2", termo = termo_p2, termo_abs = termo_p2,
    limite = pi^2 / 6, descricao = "ζ(2) = π²/6"),
  p3 = list(
    nome = "p-série p=3", termo = termo_p3, termo_abs = termo_p3,
    limite = NA_real_, descricao = "ζ(3) ≈ 1,202057 (constante de Apéry)"),
  exp = list(
    nome = "série de e", termo = termo_exp, termo_abs = termo_exp,
    inicio = 0,
    limite = exp(1), descricao = "Σ 1/n! = e")
)

serie_por_tipo <- function(tipo) {
  s <- series_conhecidas[[tipo]]
  if (is.null(s)) stop(paste0("tipo de série desconhecido: ", tipo))
  s
}
