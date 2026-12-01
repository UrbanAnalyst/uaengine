.PHONY: all doc build knith readme check test install clean help

RFILE = README
VIGNETTE = benchmarks

all: help

doc: clean ## Update documentation, README, and benchmarks article
	Rscript -e 'devtools::document()'
	Rscript -e 'rmarkdown::render("$(RFILE).Rmd",rmarkdown::md_document(variant="gfm"))'
	Rscript -e "pkgdown::init_site()"
	Rscript -e "pkgdown::build_article('$(VIGNETTE)',quiet=FALSE)"

build: doc ## Build package tarball
	R CMD build .

knith: ## Render README as HTML
	Rscript -e 'rmarkdown::render("$(RFILE).Rmd",output_file="$(RFILE).html")'

readme: ## Render README as markdown
	Rscript -e 'rmarkdown::render("$(RFILE).Rmd",rmarkdown::md_document(variant="gfm"))'

check: ## Run `pkgcheck` and print results to screen
	Rscript -e 'library(pkgcheck); checks <- pkgcheck(); print(checks); summary (checks)'

test: ## Run test suite
	Rscript -e 'devtools::test()'

install: clean ## Install package
	R CMD INSTALL .

clean: ## Remove package tarballs and check directory
	-rm -f uaengine*tar.gz
	-rm -fr uaengine.Rcheck
	#-rm -fr src/*.{o,so}

help: ## Show this help
	@printf "Usage:\033[36m make [target]\033[0m\n"
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-20s\033[0m %s\n", $$1, $$2}'
