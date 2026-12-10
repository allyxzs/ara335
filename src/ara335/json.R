# json.R — codificador JSON mínimo (sem dependências externas).
# ARA 335 — Análise Real, por allyxzs.

json_escape <- function(s) {
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub("\"", "\\\"", s, fixed = TRUE)
  s <- gsub("\n", "\\n", s, fixed = TRUE)
  s <- gsub("\r", "\\r", s, fixed = TRUE)
  s <- gsub("\t", "\\t", s, fixed = TRUE)
  s
}

json_str <- function(s) paste0('"', json_escape(s), '"')

json_num <- function(x, digitos = 6) {
  if (is.na(x)) return("null")
  if (is.infinite(x)) return(if (x > 0) "1e999" else "-1e999")
  sprintf(paste0("%.", digitos, "f"), x)
}

json_bool <- function(b) if (isTRUE(b)) "true" else "false"

json_null <- function() "null"

# Objeto JSON a partir de pares "chave":valor já formatados.
json_obj <- function(pares) {
  paste0("{", paste(pares, collapse = ","), "}")
}

json_par <- function(chave, valor) paste0(json_str(chave), ":", valor)

json_arr <- function(valores) {
  paste0("[", paste(valores, collapse = ","), "]")
}

json_arr_num <- function(v, digitos = 6) {
  json_arr(vapply(v, json_num, character(1), digitos = digitos))
}
