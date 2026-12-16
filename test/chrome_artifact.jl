# Repack the `chrome-headless-shell` of a version of Chrome for Testing as the lazy artifact `chrome_headless_shell` in
# `Artifacts.toml`. Usage: `julia --project=test test/chrome_artifact.jl <version> <directory>` (or `make
# chrome_artifact VERSION=<version>`). For each platform, it downloads Google's zip, writes its tarball into the
# directory, and binds the artifact to the tarball's URL in the GitHub release `chrome-headless-shell-<version>`. Upload
# the tarballs to that release before committing `Artifacts.toml`.

using Downloads
using p7zip_jll
using Pkg.Artifacts

import Base.BinaryPlatforms.Platform

# The platform of each build of Chrome for Testing which the artifact holds.
const PLATFORM_PER_BUILD = (
    "linux64" => Platform("x86_64", "linux"),
    "linux-arm64" => Platform("aarch64", "linux"),
    "mac-x64" => Platform("x86_64", "macos"),
    "mac-arm64" => Platform("aarch64", "macos"),
)

const GOOGLE_URL = "https://storage.googleapis.com/chrome-for-testing-public"

const RELEASES_URL = "https://github.com/tanaylab/SomeGraphs.jl/releases/download"

# Repack each build of the `version` into a tarball in the `directory`, and bind it in `Artifacts.toml`.
function repack_chrome(version::AbstractString, directory::AbstractString)::Nothing
    mkpath(directory)
    artifacts_toml = joinpath(dirname(@__DIR__), "Artifacts.toml")
    for (build, platform) in PLATFORM_PER_BUILD
        zip_path = Downloads.download("$(GOOGLE_URL)/$(version)/$(build)/chrome-headless-shell-$(build).zip")
        tree_hash = create_artifact() do artifact_directory
            unzip_directory = mktempdir()
            run(pipeline(`$(p7zip()) x -y -o$(unzip_directory) $(zip_path)`; stdout = devnull))
            # The zip holds one directory, whose files are the artifact's.
            top_directory = joinpath(unzip_directory, "chrome-headless-shell-$(build)")
            for name in readdir(top_directory)
                mv(joinpath(top_directory, name), joinpath(artifact_directory, name))
            end
            return nothing
        end
        rm(zip_path)
        tarball_name = "chrome-headless-shell-$(version)-$(build).tar.gz"
        tarball_sha256 = archive_artifact(tree_hash, joinpath(directory, tarball_name))
        tarball_url = "$(RELEASES_URL)/chrome-headless-shell-$(version)/$(tarball_name)"
        bind_artifact!(
            artifacts_toml,
            "chrome_headless_shell",
            tree_hash;
            platform,
            download_info = [(tarball_url, tarball_sha256)],
            lazy = true,
            force = true,
        )
        println("$(build): $(tarball_name) $(tree_hash) $(tarball_sha256)")
    end
    return nothing
end

repack_chrome(ARGS[1], ARGS[2])
