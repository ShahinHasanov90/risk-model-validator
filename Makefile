.PHONY: test check build document clean install

PKGNAME := RiskModelValidator

test:
	Rscript -e "testthat::test_local()"

check:
	R CMD check . --no-manual --as-cran

build:
	R CMD build .

document:
	Rscript -e "roxygen2::roxygenise()"

install:
	R CMD INSTALL .

clean:
	rm -rf $(PKGNAME)_*.tar.gz $(PKGNAME).Rcheck man/*.Rd

lint:
	Rscript -e "lintr::lint_package()"

coverage:
	Rscript -e "covr::package_coverage()"
