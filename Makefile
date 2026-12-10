RSCRIPT ?= Rscript

test: build
	$(RSCRIPT) tests/test_ara335.R

build:
	$(RSCRIPT) -e "for (f in list.files('src', pattern='[.]R$$', recursive=TRUE, full.names=TRUE)) invisible(parse(f)); cat('build OK: todos os arquivos .R passam no parse\n')"

demo: build
	./bin/ara335 demo

version: build
	./bin/ara335 --version

assets: build
	$(RSCRIPT) tools/gerar_svg.R
	python3 tools/make_gifs.py

clean:
	rm -f .Rhistory .RData

.PHONY: test build demo version assets clean
