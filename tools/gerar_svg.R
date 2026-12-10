# gerar_svg.R — gera assets/grafico.svg com o próprio projeto.
# Rode na raiz do projeto: make assets
args_completos <- commandArgs(trailingOnly = FALSE)
arquivo <- grep("--file=", args_completos, value = TRUE)
if (length(arquivo) > 0) {
  dir_script <- dirname(normalizePath(sub("--file=", "", arquivo[1])))
  raiz <- dirname(dir_script)
} else {
  raiz <- getwd()
}
setwd(raiz)
source("src/ara335/sequencias.R")
source("src/ara335/series.R")
source("src/ara335/analise.R")
source("src/ara335/json.R")
source("src/ara335/web.R")
cat(grafico_svg_texto(), file = "assets/grafico.svg")
cat("assets/grafico.svg gerado\n")
