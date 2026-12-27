include deps/common.mk

ci: vendored

# The files of somegraphsts which the package vendors: its Julia schema, its package manifest (which holds its version),
# its export page with its scripts (the PDF code and the subsetter code among them), its page templates, and the
# templates of a notebook's outputs. Also the files of the tests: the page and the script of the export page's reference
# test, and the fixture sets of the pages, of the template filler, of the wrapper shape (compile, render, save and
# show), of the helpers, of the flips, of the notebook outputs, and of the puts and copies.
# Their font, Lato's regular face, isn't tracked in somegraphsts, so it isn't fetched. They come from the somegraphsts
# commit which is the second word of the first line of vendored/SOURCE. Use `make fetch_vendored
# SOMEGRAPHS_TS_COMMIT=<commit>` to fetch another commit, and `SOMEGRAPHS_TS=<clone>` to fetch from another clone.
SOMEGRAPHS_TS ?= ../somegraphsts
SOMEGRAPHS_TS_COMMIT ?= $(shell sed -n '1s/^[^ ]* //p' vendored/SOURCE)
VENDORED_EXPORT_FILES = \
    somegraphs.iife.js somegraphs.export.html somegraphs.export.js somegraphs.pdf.js somegraphs.subset.js
VENDORED_PAGES_FILES = \
    somegraphs.small.html somegraphs.standalone.html somegraphs.notebook_page.html somegraphs.notebook_part.html \
    somegraphs.notebook_image.html somegraphs.notebook_pdf.html
EXPORT_TEST_FILES = somegraphs.export_test.html somegraphs.export_test.js
FIXTURE_SETS = pages template_filler wrapper_shape helpers flips notebook_outputs puts_and_copies
FIXTURE_FILES = $(addsuffix /*, $(addprefix test/fixtures/, $(FIXTURE_SETS)))

.PHONY: fetch_vendored
fetch_vendored:
	@set -e -o pipefail; \
	COMMIT=$$(git -C $(SOMEGRAPHS_TS) rev-parse --short "$(SOMEGRAPHS_TS_COMMIT)"); \
	git -C $(SOMEGRAPHS_TS) show "$$COMMIT:dist/julia/SomeGraphsSchema.jl" > vendored/SomeGraphsSchema.jl; \
	git -C $(SOMEGRAPHS_TS) show "$$COMMIT:dist/js/package.json" > vendored/package.json; \
	for FILE in $(VENDORED_EXPORT_FILES); \
	do git -C $(SOMEGRAPHS_TS) show "$$COMMIT:dist/js/$$FILE" > vendored/export/$$FILE; \
	done; \
	mkdir -p vendored/pages; \
	for FILE in $(VENDORED_PAGES_FILES); \
	do git -C $(SOMEGRAPHS_TS) show "$$COMMIT:dist/js/$$FILE" > vendored/pages/$$FILE; \
	done; \
	for FILE in $(EXPORT_TEST_FILES); \
	do git -C $(SOMEGRAPHS_TS) show "$$COMMIT:dist/js/$$FILE" > test/export/$$FILE; \
	done; \
	for SET in $(FIXTURE_SETS); \
	do rm -rf test/fixtures/$$SET; \
	    mkdir -p test/fixtures/$$SET; \
	    for FILE in $$(git -C $(SOMEGRAPHS_TS) ls-tree --name-only "$$COMMIT" scripts/test/$$SET/); \
	    do git -C $(SOMEGRAPHS_TS) show "$$COMMIT:$$FILE" > test/fixtures/$$SET/$$(basename $$FILE); \
	    done; \
	done; \
	(echo "somegraphsts $$COMMIT"; sha256sum vendored/SomeGraphsSchema.jl vendored/package.json vendored/export/* \
	    vendored/pages/* $(addprefix test/export/, $(EXPORT_TEST_FILES)) $(FIXTURE_FILES)) > vendored/SOURCE

# The check that the vendored files are the ones recorded in vendored/SOURCE.
.PHONY: vendored
vendored: deps/.did.vendored

deps/.did.vendored: vendored/SOURCE vendored/SomeGraphsSchema.jl vendored/package.json vendored/export/* \
    vendored/pages/* $(addprefix test/export/, $(EXPORT_TEST_FILES)) $(FIXTURE_FILES)
	@if ! tail -n +2 vendored/SOURCE | sha256sum --check --quiet; \
	then \
	    echo 'The vendored files differ from vendored/SOURCE (run `make fetch_vendored`).'; \
	    false; \
	fi
	@touch deps/.did.vendored

# Repack a version of Chrome for Testing's chrome-headless-shell as the artifact of the export driver (not part of the
# gate): write its tarballs into junk/chrome_artifact, and bind them in Artifacts.toml (see test/chrome_artifact.jl).
.PHONY: chrome_artifact
chrome_artifact:
	rm -rf junk/chrome_artifact
	julia --project=test test/chrome_artifact.jl $(VERSION) junk/chrome_artifact
