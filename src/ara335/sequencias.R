# sequencias.R — sequências reais: limite, Cauchy, monotonia, Bolzano-Weierstrass.
# ARA 335 — Análise Real, por allyxzs.

# ---------- Sequências conhecidas (funções de n, vetorizadas) ----------

seq_um_sobre_n <- function(n) 1 / n

seq_euler <- function(n) (1 + 1 / n)^n

seq_alternada <- function(n) (-1)^n / n

seq_razao <- function(n) n / (n + 1)

seq_geom_meio <- function(n) (1 / 2)^n

seq_sinal <- function(n) (-1)^n

# Avalia uma expressão em n, ex.: "1/n", "(1+1/n)^n", "n/(n+1)".
# Devolve uma função vetorizada em n.
sequencia_de_expr <- function(expr) {
  f <- eval(parse(text = paste0("function(n) ", expr)))
  if (!is.function(f)) stop("expressão inválida para sequência")
  f
}

# ---------- Limite por definição (ε-N, verificação numérica) ----------

# Estima o limite de f(n) quando n -> infinito, avaliando em n e 2n.
# Convergente quando |f(n) - f(2n)| fica abaixo da tolerância.
limite_sequencia <- function(f, n = 1000000, tol = 1e-6) {
  v1 <- f(n)
  v2 <- f(2 * n)
  list(valor = v2, n = n, diferenca = abs(v2 - v1),
       convergente = is.finite(v2) && abs(v2 - v1) < tol)
}

# Verifica a definição ε-N para um limite candidato L: procura um N tal que
# |f(n) - L| < eps para todo n de N até N + 999.
verifica_limite <- function(f, limite, eps = 1e-4, n_max = 1000000) {
  ns <- seq_len(1000)
  # procura N por blocos crescentes
  for (inicio in c(10, 100, 1000, 10000, 100000, 1000000)) {
    if (inicio > n_max) break
    vals <- abs(f(inicio + ns) - limite)
    if (all(vals < eps)) {
      return(list(verificado = TRUE, n0 = inicio, eps = eps,
                  maior_desvio = max(vals)))
    }
  }
  list(verificado = FALSE, n0 = NA_integer_, eps = eps, maior_desvio = NA_real_)
}

# ---------- Sequência de Cauchy ----------

# Verifica a condição de Cauchy: |a_m - a_n| < eps para m, n >= N.
eh_cauchy <- function(f, n0 = 1000, eps = 1e-3) {
  ns <- n0 + seq_len(100)
  vals <- f(ns)
  maior <- max(abs(outer(vals, vals, "-")))
  list(cauchy = maior < eps, n0 = n0, maior_diferenca = maior)
}

# ---------- Monótona limitada converge ----------

# Verifica se f é crescente (ou decrescente) e limitada até n_max.
monotona_limitada <- function(f, n_max = 10000) {
  vals <- f(seq_len(n_max))
  crescente <- all(diff(vals) >= 0)
  decrescente <- all(diff(vals) <= 0)
  list(crescente = crescente, decrescente = decrescente,
       limitada = is.finite(max(vals)) && is.finite(min(vals)),
       sup_aprox = if (crescente) vals[n_max] else max(vals),
       inf_aprox = if (decrescente) vals[n_max] else min(vals))
}

# ---------- Bolzano-Weierstrass: subsequência convergente ----------

# Extrai a subsequência de f nos índices dados e estima seu limite.
limite_subsequencia <- function(f, indices, tol = 1e-6) {
  vals <- f(indices)
  n <- length(vals)
  list(valor = vals[n], indices = indices,
       convergente = abs(vals[n] - vals[n - 1]) < tol)
}

# ---------- Newton para sqrt(2): x <- (x + 2/x) / 2 ----------

newton_raiz2 <- function(x0 = 1.5, iteracoes = 6) {
  x <- x0
  historico <- c(x)
  for (i in seq_len(iteracoes)) {
    x <- (x + 2 / x) / 2
    historico <- c(historico, x)
  }
  list(valor = x, iteracoes = historico)
}
