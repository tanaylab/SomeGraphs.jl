include deps/common.mk

# Check every scripted test page in a headless Chromium (not part of the gate): run the tests, which write all their
# pages into test/raw, then play each family of gestures on each page (see test/browser_matrix.jl).
.PHONY: browser_matrix
browser_matrix:
	rm -rf test/raw
	SOME_GRAPHS_RAW_PAGES=$(CURDIR)/test/raw deps/test.sh
	julia --project=test test/browser_matrix.jl test/raw
