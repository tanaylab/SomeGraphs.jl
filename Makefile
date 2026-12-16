include deps/common.mk

# Check every scripted test page in a headless Chromium (not part of the gate): run the tests, which write all their
# pages into test/raw, then play each family of gestures on each page (see test/browser_matrix.jl).
.PHONY: browser_matrix
browser_matrix:
	rm -rf test/raw
	SOME_GRAPHS_RAW_PAGES=$(CURDIR)/test/raw deps/test.sh
	julia --project=test test/browser_matrix.jl test/raw

# Repack a version of Chrome for Testing's chrome-headless-shell as the artifact of the export driver (not part of the
# gate): write its tarballs into junk/chrome_artifact, and bind them in Artifacts.toml (see test/chrome_artifact.jl).
.PHONY: chrome_artifact
chrome_artifact:
	rm -rf junk/chrome_artifact
	julia --project=test test/chrome_artifact.jl $(VERSION) junk/chrome_artifact
