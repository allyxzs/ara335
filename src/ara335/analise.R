# analise.R — funções reais: continuidade, IVT, Weierstrass, derivada,
# Taylor com resto de Lagrange, integral de Riemann, TFC.
# ARA 335 — Análise Real, por allyxzs.

# ---------- Funções: expressão em x vira função ----------

# Avalia uma expressão em x, ex.: "x^2", "sin(x)", "exp(x)", "x^3 - x - 2".
funcao_de_expr <- function(expr) {
  f <- eval(parse(text = paste0("function(x) ", expr)))
  if (!is.function(f)) stop("expressão inválida para função")
  f
}

# ---------- Continuidade (teste ε-δ numérico) ----------

# Dado eps, procura um delta tal que |x - a| < delta => |f(x) - f(a)| < eps,
# testado numa grade fina ao redor de a.
testa_continuidade <- function(f, a, eps = 1e-3) {
  fa <- f(a)
  for (delta in c(1e-1, 1e-2, 1e-3, 1e-4, 1e-5)) {
    xs <- seq(a - delta, a + delta, length.out = 2001)
    xs <- xs[xs != a]
    if (all(abs(f(xs) - fa) < eps)) {
      return(list(continua = TRUE, eps = eps, delta = delta))
    }
  }
  list(continua = FALSE, eps = eps, delta = NA_real_)
}

# Limites laterais por sequências que se aproximam de a.
limite_lateral <- function(f, a, lado = c("esquerda", "direita")) {
  lado <- match.arg(lado)
  hs <- 10^(-(1:8))
  if (lado == "esquerda") xs <- a - hs else xs <- a + hs
  vals <- f(xs)
  list(lado = lado, valores = vals, limite = vals[length(vals)],
       convergente = abs(vals[length(vals)] - vals[length(vals) - 1]) < 1e-6)
}

# ---------- Teorema do Valor Intermediário: bisseção ----------

# Encontra uma raiz de f em [a, b] (exige f(a) e f(b) com sinais opostos).
bissecao <- function(f, a, b, tol = 1e-10, max_iter = 200) {
  fa <- f(a)
  fb <- f(b)
  if (fa == 0) return(list(raiz = a, iteracoes = 0, erro = 0))
  if (fb == 0) return(list(raiz = b, iteracoes = 0, erro = 0))
  if (fa * fb > 0) {
    stop("bisseção exige f(a) e f(b) com sinais opostos")
  }
  for (i in seq_len(max_iter)) {
    m <- (a + b) / 2
    fm <- f(m)
    if (abs(fm) < tol || (b - a) / 2 < tol) {
      return(list(raiz = m, iteracoes = i, erro = abs(fm)))
    }
    if (fa * fm < 0) {
      b <- m
      fb <- fm
    } else {
      a <- m
      fa <- fm
    }
  }
  list(raiz = (a + b) / 2, iteracoes = max_iter, erro = abs(f((a + b) / 2)))
}

# ---------- Teorema de Weierstrass: máximo e mínimo em [a, b] ----------

# Contínua em intervalo fechado atinge máximo e mínimo (grade + refine).
weierstrass <- function(f, a, b) {
  xs <- seq(a, b, length.out = 2001)
  vals <- f(xs)
  i_max <- which.max(vals)
  i_min <- which.min(vals)
  # refina ao redor dos extremos com optimize (R base, pacote stats)
  max_local <- optimize(f, c(max(a, xs[i_max] - (b - a) / 1000),
                             min(b, xs[i_max] + (b - a) / 1000)),
                        maximum = TRUE)
  min_local <- optimize(f, c(max(a, xs[i_min] - (b - a) / 1000),
                             min(b, xs[i_min] + (b - a) / 1000)),
                        maximum = FALSE)
  # os extremos do intervalo também são candidatos (optimize pode
  # parar um pouco antes da ponta quando o máximo está nela)
  cand_max <- list(c(vals[i_max], xs[i_max]),
                   c(max_local$objective, max_local$maximum),
                   c(f(a), a), c(f(b), b))
  cand_min <- list(c(vals[i_min], xs[i_min]),
                   c(min_local$objective, min_local$minimum),
                   c(f(a), a), c(f(b), b))
  melhor_max <- cand_max[[which.max(vapply(cand_max, function(z) z[1],
                                           numeric(1)))]]
  melhor_min <- cand_min[[which.min(vapply(cand_min, function(z) z[1],
                                           numeric(1)))]]
  list(maximo = melhor_max[1], x_maximo = melhor_max[2],
       minimo = melhor_min[1], x_minimo = melhor_min[2])
}

# ---------- Derivada pela definição ----------

# Quociente de Newton central D(h) = (f(x+h) - f(x-h)) / (2h),
# com extrapolação de Richardson (erro O(h²) -> O(h⁴)).
derivada_def <- function(f, x0) {
  hs <- 10^(-(1:6))
  quoc <- (f(x0 + hs) - f(x0 - hs)) / (2 * hs)
  # Richardson: D ≈ (4 D(h/2) - D(h)) / 3, usando os dois menores h
  d1 <- quoc[length(quoc)]
  d2 <- quoc[length(quoc) - 1]
  richardson <- (4 * d1 - d2) / 3
  list(valor = richardson, hs = hs, quocientes = quoc)
}

# ---------- Série de Taylor com resto de Lagrange ----------

# Funções suportadas com derivadas analíticas em 0.
taylor_funcoes <- list(
  exp = list(
    nome = "e^x",
    deriv = function(k, x) exp(x),
    resto_m = function(n, x) exp(abs(x))),
  sin = list(
    nome = "sen x",
    deriv = function(k, x) sin(x + k * pi / 2),
    resto_m = function(n, x) 1),
  cos = list(
    nome = "cos x",
    deriv = function(k, x) cos(x + k * pi / 2),
    resto_m = function(n, x) 1),
  log1p = list(
    nome = "ln(1+x)",
    deriv = function(k, x) {
      if (k == 0) log1p(x) else (-1)^(k + 1) * factorial(k - 1) / (1 + x)^k
    },
    resto_m = function(n, x) 1 / (1 - abs(x))^(n + 1)),
  inv = list(
    nome = "1/(1-x)",
    deriv = function(k, x) factorial(k) / (1 - x)^(k + 1),
    resto_m = function(n, x) factorial(n + 1) / (1 - abs(x))^(n + 2))
)

# Coeficientes de Taylor em 0 até a ordem n: c_k = f^(k)(0) / k!
taylor <- function(nome, ordem) {
  f <- taylor_funcoes[[nome]]
  if (is.null(f)) {
    stop(paste0("função desconhecida para Taylor: ", nome,
                " (use exp, sin, cos, log1p ou inv)"))
  }
  ks <- 0:ordem
  coefs <- vapply(ks, function(k) f$deriv(k, 0) / factorial(k), numeric(1))
  list(nome = f$nome, ordem = ordem, coeficientes = coefs, ks = ks)
}

# Polinômio de Taylor como texto, ex.: 1 + x + x²/2 + x³/6.
taylor_texto <- function(coefs) {
  partes <- character(0)
  for (k in seq_along(coefs) - 1) {
    c <- coefs[k + 1]
    if (abs(c) < 1e-12) next
    corpo <- taylor_corpo(c, k)
    if (length(partes) == 0) {
      partes <- c(partes, if (c < 0) paste0("-", corpo) else corpo)
    } else {
      partes <- c(partes, if (c < 0) paste0("- ", corpo) else paste0("+ ", corpo))
    }
  }
  if (length(partes) == 0) return("0")
  paste(partes, collapse = " ")
}

# Corpo de um termo (sem sinal): "1", "x", "x^3/6", "2x^2".
taylor_corpo <- function(c, k) {
  ac <- abs(c)
  if (k == 0) {
    return(format_num(ac))
  }
  base <- if (k == 1) "x" else paste0("x^", k)
  if (abs(ac - 1) < 1e-12) return(base)
  inv <- 1 / ac
  if (abs(inv - round(inv)) < 1e-12 && inv >= 2 && inv <= 720) {
    return(paste0(base, "/", as.integer(round(inv))))
  }
  if (abs(ac - round(ac)) < 1e-12) return(paste0(format_num(ac), base))
  paste0(sprintf("%.6f", ac), base)
}

format_num <- function(x) {
  if (abs(x - round(x)) < 1e-12) sprintf("%d", as.integer(round(x)))
  else sprintf("%.6f", x)
}

# Resto de Lagrange: |R_n(x)| <= M |x|^(n+1) / (n+1)!
resto_lagrange <- function(nome, ordem, x) {
  f <- taylor_funcoes[[nome]]
  if (is.null(f)) stop(paste0("função desconhecida para Taylor: ", nome))
  m <- f$resto_m(ordem, x)
  m * abs(x)^(ordem + 1) / factorial(ordem + 1)
}

# ---------- Integral de Riemann ----------

# Somas inferior e superior de f em [a, b] com n subintervalos
# (f monótona: inferior usa um extremo, superior o outro).
somas_riemann <- function(f, a, b, n = 100) {
  h <- (b - a) / n
  xs <- seq(a, b, length.out = n + 1)
  vals <- f(xs)
  esquerda <- sum(vals[seq_len(n)]) * h
  direita <- sum(vals[2:(n + 1)]) * h
  list(inferior = min(esquerda, direita), superior = max(esquerda, direita),
       h = h, n = n)
}

# Regra do trapézio com n subintervalos.
trapezio <- function(f, a, b, n = 1000) {
  h <- (b - a) / n
  xs <- seq(a, b, length.out = n + 1)
  vals <- f(xs)
  h * (vals[1] / 2 + sum(vals[2:n]) + vals[n + 1] / 2)
}

# Regra de Simpson com n par.
simpson <- function(f, a, b, n = 1000) {
  if (n %% 2 == 1) n <- n + 1
  h <- (b - a) / n
  xs <- seq(a, b, length.out = n + 1)
  vals <- f(xs)
  h / 3 * (vals[1] + vals[n + 1] +
             4 * sum(vals[seq(2, n, by = 2)]) +
             2 * sum(vals[seq(3, n - 1, by = 2)]))
}

# Teorema Fundamental do Cálculo: F(x) = ∫_a^x f(t) dt e F'(x) = f(x).
# Devolve F(x0) e a derivada numérica de F em x0 (que deve dar f(x0)).
tfc <- function(f, a, x0) {
  f_acum <- function(x) {
    if (x == a) return(0)
    simpson(f, a, x, n = 200)
  }
  h <- 1e-4
  deriv_f <- (f_acum(x0 + h) - f_acum(x0 - h)) / (2 * h)
  list(integral_acumulada = f_acum(x0), derivada_de_f = deriv_f,
       f_em_x0 = f(x0))
}
