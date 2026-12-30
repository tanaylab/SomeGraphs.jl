include deps/common.mk

ci: vendored

# The files of somegraphsts which the package vendors: its Julia schema, its package manifest (which holds its version),
# its export page with its scripts (the PDF code and the subsetter code among them), its page templates, and the
# templates of a notebook's outputs. Also the files of the tests: the page and the script of the export page's reference
# test, and the fixture sets of the pages, of the template filler, of the wrapper shape (compile, render, save and
# show), of the helpers, of the flips, of the notebook outputs, of the puts and copies, and of the signatures of the
# hand-written functions.
# Also the examples of the manual: a fragment per kind of graph and the loader of the drawing scripts, which are kept in
# vendored/examples and copied into the regions of the reference pages which their markers name, the pages of the
# examples which no builder owns, and the scripts of the drawing in src/assets. Plotly isn't tracked in somegraphsts,
# so it is downloaded from the address of the small page, and checked against that page's integrity hash.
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
FIXTURE_SETS = pages template_filler wrapper_shape helpers flips notebook_outputs puts_and_copies signatures
FIXTURE_FILES = $(addsuffix /*, $(addprefix test/fixtures/, $(FIXTURE_SETS)))
EXAMPLE_FRAGMENTS = points line lines bars series_bars distribution distributions heatmap
EXAMPLE_PAGES = examples_common examples_colors_and_sizes examples_hovers_and_entities
EXAMPLE_REGION_PAGES = scatters bars distributions heatmaps
EXAMPLE_ASSET_FILES = somegraphs.iife.js somegraphs.pdf.js somegraphs.subset.js
EXAMPLE_FILES = vendored/examples/* $(addsuffix .md, $(addprefix src/, $(EXAMPLE_PAGES))) \
    $(addprefix src/assets/, $(EXAMPLE_ASSET_FILES) plotly.min.js)

# Write a page to the standard output, with each region between a `<!-- examples: <name> -->` line and a
# `<!-- end examples: <name> -->` line holding vendored/examples/<name>.md, between blank lines (as the formatter
# wants).
SPLICE_EXAMPLES = awk ' \
    /^<!-- examples: [a-z_]+ -->$$/ { \
        print; print ""; name = $$3; file = "vendored/examples/" name ".md"; status = (getline line < file); \
        if (status < 0) { print "No " file " for " FILENAME "." > "/dev/stderr"; exit 1 } \
        while (status > 0) { print line; status = (getline line < file) } \
        close(file); is_region = 1; next \
    } \
    /^<!-- end examples: [a-z_]+ -->$$/ { \
        if (!is_region || $$4 != name) { print "Unmatched " $$0 " in " FILENAME "." > "/dev/stderr"; exit 1 } \
        print ""; is_region = 0 \
    } \
    !is_region { print } \
    END { if (is_region) { print "Unended region " name " in " FILENAME "." > "/dev/stderr"; exit 1 } } \
'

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
	rm -rf vendored/examples; \
	mkdir -p vendored/examples; \
	for NAME in $(EXAMPLE_FRAGMENTS) loader; \
	do git -C $(SOMEGRAPHS_TS) show "$$COMMIT:dist/julia/examples/$$NAME.md" > vendored/examples/$$NAME.md; \
	done; \
	for PAGE in $(EXAMPLE_PAGES); \
	do git -C $(SOMEGRAPHS_TS) show "$$COMMIT:dist/julia/examples/$$PAGE.md" > src/$$PAGE.md; \
	done; \
	for FILE in $(EXAMPLE_ASSET_FILES); \
	do git -C $(SOMEGRAPHS_TS) show "$$COMMIT:dist/js/$$FILE" > src/assets/$$FILE; \
	done; \
	URL=$$(sed -n 's/.*src="\(https:[^"]*\/plotly.min.js\)".*/\1/p' vendored/pages/somegraphs.small.html); \
	INTEGRITY=$$(grep -A1 '/plotly.min.js"' vendored/pages/somegraphs.small.html \
	    | sed -n 's/.*integrity="\([^"]*\)".*/\1/p'); \
	curl -sSf -o src/assets/plotly.min.js "$$URL"; \
	if [ "sha384-$$(openssl dgst -sha384 -binary src/assets/plotly.min.js | base64 -w0)" != "$$INTEGRITY" ]; \
	then \
	    rm -f src/assets/plotly.min.js; \
	    echo "The plotly.js of $$URL isn't of the integrity $$INTEGRITY of the small page."; \
	    false; \
	fi; \
	for PAGE in $(EXAMPLE_REGION_PAGES); \
	do $(SPLICE_EXAMPLES) src/$$PAGE.md > src/$$PAGE.md.spliced; \
	    mv src/$$PAGE.md.spliced src/$$PAGE.md; \
	done; \
	(echo "somegraphsts $$COMMIT"; sha256sum vendored/SomeGraphsSchema.jl vendored/package.json vendored/export/* \
	    vendored/pages/* $(addprefix test/export/, $(EXPORT_TEST_FILES)) $(FIXTURE_FILES) $(EXAMPLE_FILES)) \
	    > vendored/SOURCE

# The check that the vendored files are the ones recorded in vendored/SOURCE, and that each region of examples in a
# reference page holds its vendored file.
.PHONY: vendored
vendored: deps/.did.vendored

deps/.did.vendored: vendored/SOURCE vendored/SomeGraphsSchema.jl vendored/package.json vendored/export/* \
    vendored/pages/* $(addprefix test/export/, $(EXPORT_TEST_FILES)) $(FIXTURE_FILES) $(EXAMPLE_FILES) \
    $(addsuffix .md, $(addprefix src/, $(EXAMPLE_REGION_PAGES)))
	@if ! tail -n +2 vendored/SOURCE | sha256sum --check --quiet; \
	then \
	    echo 'The vendored files differ from vendored/SOURCE (run `make fetch_vendored`).'; \
	    false; \
	fi
	@for PAGE in $(EXAMPLE_REGION_PAGES); \
	do if ! $(SPLICE_EXAMPLES) src/$$PAGE.md | cmp --silent - src/$$PAGE.md; \
	    then \
	        echo "The examples in src/$$PAGE.md differ from vendored/examples (run \`make fetch_vendored\`)."; \
	        exit 1; \
	    fi; \
	done
	@touch deps/.did.vendored

ci: manual_examples

# The check that every example of the built manual (`docs/v<version>`) draws, with no error box and no error of its
# page (see test/manual_examples.jl).
MANUAL_DIRECTORY = docs/v$(shell sed -n 's/^version = "\(.*\)"$$/\1/p' Project.toml)

.PHONY: manual_examples
manual_examples: deps/.did.manual_examples

deps/.did.manual_examples: deps/.did.docs test/manual_examples.jl src/export_driver.jl
	@$(call RUN_LOGGED,julia --project=test --startup-file=no test/manual_examples.jl $(MANUAL_DIRECTORY),manual_examples)
	@touch deps/.did.manual_examples

# Repack a version of Chrome for Testing's chrome-headless-shell as the artifact of the export driver (not part of the
# gate): write its tarballs into junk/chrome_artifact, and bind them in Artifacts.toml (see test/chrome_artifact.jl).
.PHONY: chrome_artifact
chrome_artifact:
	rm -rf junk/chrome_artifact
	julia --project=test test/chrome_artifact.jl $(VERSION) junk/chrome_artifact
