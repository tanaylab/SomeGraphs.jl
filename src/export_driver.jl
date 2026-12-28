"""
Draw static images (PNG, SVG and PDF) through the export page of SomeGraphs.js, in a headless Chrome (see "Static
exports" in its usage page). `SomeGraphs` doesn't re-export these functions.

The driver is also the driver of the generated `SomeGraphsSchema` module (see its `set_driver`). So the calls which
that module makes of the page, such as `side_placement`, go through it.

The driver starts Chrome on the first call, and keeps one Chrome, with one tab of the export page, until Julia exits.
It runs the `chrome-headless-shell` of Chrome for Testing, with the export page's `plotly.min.js`. The first call
downloads both (the lazy artifacts `chrome_headless_shell` and `plotly_js`). Two environment variables change the
Chrome:

  - `SOMEGRAPHS_CHROME` is the path of another Chrome to run.
  - `SOMEGRAPHS_CHROME_LIBRARY_PATH` is a list of directories (`dir1:dir2:...`) holding system libraries which Chrome
    needs and the machine lacks (e.g. `libgbm.so.1`). Chrome's `LD_LIBRARY_PATH` starts with it.

Native Windows has no static exports. Julia in WSL is Linux Julia, so it has them.
"""
module ExportDriver

export export_call
export start_export_driver
export stop_export_driver

using LazyArtifacts

import JSON

import ..SomeGraphsSchema
import ..SomeGraphsSchema.default_draw_seconds_per_entry
import ..Validations.Maybe

# The directory of the export page and of SomeGraphs.js's 4 scripts which it loads (the PDF code and the subsetter code
# among them).
const EXPORT_FILES_DIRECTORY = joinpath(dirname(@__DIR__), "vendored", "export")

# The directory which the export page is loaded from, if it was made.
const PAGE_DIRECTORY = Ref{Maybe{String}}(nothing)

# The page's global of the export calls.
const EXPORT_GLOBAL = "SomeGraphsExport"

# The longest silence of a call, with no beat, in seconds.
const SILENCE_SECONDS = 3.0

# How long Chrome may take to start, until its first reply, in seconds. A first start reads all of Chrome's files,
# which takes 10 s from a busy network disk.
const CHROME_START_SECONDS = 60.0

# How long the page may take to define its calls, in seconds.
const PAGE_READY_SECONDS = 10.0

# How often a command checks for its reply, a failure or a silence, in seconds.
const POLL_SECONDS = 0.01

# How many times a killed Chrome's profile directory is deleted, until its child processes stop writing into it.
const N_PROFILE_DELETES = 10

# How long to wait between the deletes of a killed Chrome's profile directory, in seconds.
const PROFILE_DELETE_SECONDS = 0.1

# A failure of a call which the driver recovers from: the tab crashed, Chrome exited, or the page was silent too long.
struct ChromeFailure <: Exception
    message::String
end

# A Chrome with one tab of a page (the export page, unless another is given), talking the DevTools protocol over a pipe,
# and the state of its pending commands. The `lock` guards the pipe's writes, the `reply_channel_per_id` and the
# `page_errors` (the page's uncaught exceptions and console errors, in the order they happened). The task which reads
# Chrome's messages writes the atomic fields.
mutable struct Chrome
    process::Base.Process
    profile_directory::String
    lock::ReentrantLock
    session_id::Maybe{String}
    next_id::Int
    reply_channel_per_id::Dict{Int, Channel{Any}}
    page_errors::Vector{String}
    @atomic last_beat_time::Float64
    @atomic silence_seconds::Float64
    @atomic failure::Maybe{String}
end

# The driver's Chrome, if it runs.
const CHROME = Ref{Maybe{Chrome}}(nothing)

# The URL of the page which the driver's Chrome shows, if it isn't the export page.
const PAGE_URL = Ref{Maybe{String}}(nothing)

# Makes one call at a time.
const CALL_LOCK = ReentrantLock()

function __init__()::Nothing
    atexit(stop_chrome)
    SomeGraphsSchema.set_driver(export_call)
    return nothing
end

"""
    start_export_driver(; page_url::Maybe{AbstractString} = nothing)::Nothing

Start the driver's Chrome again, showing the page at the `page_url` (by default, the export page). The later calls
are of this page. A call starts Chrome when it doesn't run, so this is needed only for another page (e.g. the test
page of the reference test).
"""
function start_export_driver(; page_url::Maybe{AbstractString} = nothing)::Nothing
    lock(CALL_LOCK) do
        stop_chrome()
        PAGE_URL[] = page_url === nothing ? nothing : String(page_url)
        CHROME[] = started_chrome()
        return nothing
    end
    return nothing
end

"""
    stop_export_driver()::Nothing

Stop the driver's Chrome, if it runs. The next call starts it again.
"""
function stop_export_driver()::Nothing
    lock(CALL_LOCK) do
        stop_chrome()
        return nothing
    end
    return nothing
end

"""
    export_call(
        call_name::AbstractString,
        call_arguments::AbstractVector;
        global_name::AbstractString = "$(EXPORT_GLOBAL)",
    )::Any

Make a call of the page, and return its reply (a parsed JSON value). The `call_arguments` are JSON values.

An error of the page of the kind `invalid_graph` raises an `ArgumentError`, and of the kind `font_load` an `IOError`.
Any other error raises an `ErrorException`. If the tab crashes, Chrome exits, or the page is silent for too long, the
driver warns, starts a new Chrome, and makes the call again, once.
"""
function export_call(
    call_name::AbstractString,
    call_arguments::AbstractVector;
    global_name::AbstractString = EXPORT_GLOBAL,
)::Any
    return lock(CALL_LOCK) do
        try
            return call_in_chrome(call_name, call_arguments, global_name)
        catch failure
            if !(failure isa ChromeFailure)
                rethrow()
            end
            @warn "the call $(call_name) failed ($(failure.message)), so it is made again in a new Chrome"
            stop_chrome()
            try
                return call_in_chrome(call_name, call_arguments, global_name)
            catch second_failure
                if !(second_failure isa ChromeFailure)
                    rethrow()  # UNTESTED
                end
                stop_chrome()
                return error("the call $(call_name) failed twice: $(second_failure.message)")
            end
        end
    end
end

function call_in_chrome(call_name::AbstractString, call_arguments::AbstractVector, global_name::AbstractString)::Any
    if CHROME[] === nothing
        CHROME[] = started_chrome()
    end
    chrome = CHROME[]
    @assert chrome !== nothing
    expression = "$(global_name).$(call_name)(...$(JSON.json(call_arguments)))"
    reply = evaluated(chrome, expression)
    if reply isa AbstractDict && haskey(reply, "error")
        throw(page_exception(reply["error"]["kind"], reply["error"]["message"]))
    end
    return reply
end

function page_exception(kind::AbstractString, message::AbstractString)::Exception
    if kind == "invalid_graph"
        return ArgumentError(message)
    elseif kind == "font_load"
        return Base.IOError(message, 0)
    else
        return ErrorException(message)
    end
end

# The value of an `expression` in the page, awaited if it is a promise, with no beat for at most `silence_seconds`.
function evaluated(chrome::Chrome, expression::AbstractString; silence_seconds::Real = SILENCE_SECONDS)::Any
    @atomic chrome.last_beat_time = time()
    @atomic chrome.silence_seconds = silence_seconds
    parameters = Dict{String, Any}("expression" => expression, "awaitPromise" => true, "returnByValue" => true)
    result = send_command(chrome, "Runtime.evaluate", parameters)
    exception = get(result, "exceptionDetails", nothing)
    if exception !== nothing
        error(get(get(exception, "exception", Dict()), "description", exception["text"]))
    end
    return get(result["result"], "value", nothing)
end

# Start Chrome, and open a tab of the page at the `page_url` (by default, the driver's page), once its `ready_global`
# is defined.
function started_chrome(
    page_url::Maybe{AbstractString} = PAGE_URL[];
    ready_global::AbstractString = EXPORT_GLOBAL,
)::Chrome
    if Sys.iswindows()
        error("static exports (PNG, SVG and PDF) need Linux or macOS; on Windows, run Julia in WSL")  # UNTESTED
    end
    chrome_path = chrome_executable()
    library_path = chrome_library_path()
    # The page's directory downloads plotly.js on its first use, so it is made before Chrome starts.
    page_url = something(page_url, "file://" * joinpath(export_page_directory(), "somegraphs.export.html"))
    profile_directory = mktempdir()
    flags = `--headless --no-sandbox --remote-debugging-pipe --user-data-dir=$(profile_directory)`
    # Chrome reads the DevTools protocol from file descriptor 3 and writes it to 4, so `sh` moves stdin and stdout
    # there.
    command = `sh -c 'exec "$@" 3<&0 4>&1 0</dev/null 1>&2' sh $(chrome_path) $(flags)`
    if library_path !== nothing
        command = addenv(command, "LD_LIBRARY_PATH" => library_path)
    end
    log_path = joinpath(profile_directory, "chrome.log")
    process = open(pipeline(command; stderr = log_path), "r+")
    chrome = Chrome(
        process,
        profile_directory,
        ReentrantLock(),
        nothing,
        0,
        Dict(),
        String[],
        time(),
        SILENCE_SECONDS,
        nothing,
    )
    errormonitor(Threads.@spawn read_messages(chrome))
    try
        open_page(chrome, page_url, ready_global)
    catch failure
        if failure isa ChromeFailure && failure.message == "Chrome exited"
            message = start_failure_message(chrome_path, library_path, log_path)
            kill_chrome(chrome)
            error(message)
        end
        kill_chrome(chrome)
        rethrow()
    end
    return chrome
end

function chrome_executable()::String
    path = get(ENV, "SOMEGRAPHS_CHROME", "")
    if isempty(path)
        # Not a literal, so it is looked up when called, not when compiled (the artifact has no Windows build).
        artifact_name = "chrome_headless_shell"
        return joinpath(@artifact_str(artifact_name), "chrome-headless-shell")
    elseif !isfile(path)
        error("SOMEGRAPHS_CHROME isn't the path of a file: $(path)")
    else
        return path
    end
end

function chrome_library_path()::Maybe{String}
    extra_path = get(ENV, "SOMEGRAPHS_CHROME_LIBRARY_PATH", "")
    if isempty(extra_path)
        return nothing
    end
    path = get(ENV, "LD_LIBRARY_PATH", "")
    return isempty(path) ? extra_path : "$(extra_path):$(path)"
end

# The page loads its scripts from its own directory, so a temporary directory links the page, SomeGraphs.js's 4
# scripts, and the `plotly.min.js` of the lazy artifact `plotly_js`.
function export_page_directory()::String
    directory = PAGE_DIRECTORY[]
    if directory === nothing
        directory = mktempdir()
        for name in readdir(EXPORT_FILES_DIRECTORY)
            symlink(joinpath(EXPORT_FILES_DIRECTORY, name), joinpath(directory, name))
        end
        symlink(plotly_js_path(), joinpath(directory, "plotly.min.js"))
        PAGE_DIRECTORY[] = directory
    end
    return directory
end

# The path of the `plotly.min.js` of the lazy artifact `plotly_js`, which the export page and the standalone pages use.
# The first call downloads it.
function plotly_js_path()::String
    return joinpath(artifact"plotly_js", "package", "plotly.min.js")
end

# Why Chrome exited before it opened the page. The loader names only the first library which Chrome lacks, so `ldd`
# lists them all.
function start_failure_message(
    chrome_path::AbstractString,
    library_path::Maybe{String},
    log_path::AbstractString,
)::String
    ldd_output = ""
    if Sys.islinux()
        command = `ldd $(chrome_path)`
        if library_path !== nothing
            command = addenv(command, "LD_LIBRARY_PATH" => library_path)
        end
        ldd_output = read(pipeline(ignorestatus(command); stderr = devnull), String)
    end
    return start_failure_text(chrome_path, ldd_missing_libraries(ldd_output), read(log_path, String))
end

# The libraries which an `ldd_output` says are not found.
function ldd_missing_libraries(ldd_output::AbstractString)::Vector{String}
    return String[
        String(strip(first(split(line, "=>")))) for line in eachsplit(ldd_output, '\n') if occursin("not found", line)
    ]
end

# Why Chrome exited before it opened the page: the `missing_libraries`, or else Chrome's own `log_text`.
function start_failure_text(
    chrome_path::AbstractString,
    missing_libraries::AbstractVector{String},
    log_text::AbstractString,
)::String
    if isempty(missing_libraries)
        return "Chrome exited as it started: $(chrome_path)\n$(log_text)"
    else
        first_library = missing_libraries[1]
        return "SomeGraphs can't start Chrome for static exports (PNG, SVG and PDF), " *
               "since these system libraries are missing:\n" *
               "    $(join(missing_libraries, ", "))\n" *
               "Chrome: $(chrome_path)\n" *
               "Either install them (find their packages with `dnf provides '*/$(first_library)'` on RHEL, " *
               "or `apt-file search $(first_library)` on Debian),\n" *
               "or set SOMEGRAPHS_CHROME_LIBRARY_PATH to a list of directories (dir1:dir2:...) which hold them.\n" *
               "To run another Chrome, set SOMEGRAPHS_CHROME to its path."
    end
end

# Open a tab of the page at the `page_url`, with the beats' function defined before the page loads, and wait until its
# `ready_global` is defined. An export page (whose global is `EXPORT_GLOBAL`) also checks the browser's features.
function open_page(chrome::Chrome, page_url::AbstractString, ready_global::AbstractString)::Nothing
    # Nothing beats while Chrome starts and the page loads.
    @atomic chrome.last_beat_time = time()
    @atomic chrome.silence_seconds = CHROME_START_SECONDS
    target = send_command(chrome, "Target.createTarget", Dict{String, Any}("url" => "about:blank"))
    @atomic chrome.last_beat_time = time()
    @atomic chrome.silence_seconds = PAGE_READY_SECONDS
    parameters = Dict{String, Any}("targetId" => target["targetId"], "flatten" => true)
    chrome.session_id = send_command(chrome, "Target.attachToTarget", parameters)["sessionId"]
    send_command(chrome, "Inspector.enable")
    send_command(chrome, "Runtime.enable")
    send_command(chrome, "Runtime.addBinding", Dict{String, Any}("name" => "somegraphs_beat"))
    send_command(chrome, "Page.navigate", Dict{String, Any}("url" => page_url))
    ready_time = time() + PAGE_READY_SECONDS
    while evaluated(chrome, "typeof $(ready_global)"; silence_seconds = PAGE_READY_SECONDS) != "object"
        if time() > ready_time
            error("the page didn't load: $(page_url)")  # UNTESTED
        end
        sleep(0.1)
    end
    if ready_global != EXPORT_GLOBAL
        return nothing
    end
    missing_features = evaluated(chrome, "somegraphs_missing_features")
    if !isempty(missing_features)
        product = send_command(chrome, "Browser.getVersion"; is_in_page = false)["product"]
        version = last(split(product, "/"))
        error("the browser ($(version)) lacks features which the export page needs: $(join(missing_features, ", "))")
    end
    return nothing
end

# Read the messages of Chrome until it exits: the replies of the commands, the page's beats, and the tab's crash.
function read_messages(chrome::Chrome)::Nothing
    while !eof(chrome.process)
        text = readuntil(chrome.process, '\0'; keep = true)
        if !endswith(text, '\0')
            break  # UNTESTED
        end
        message = JSON.parse(chop(text))
        method = get(message, "method", nothing)
        if haskey(message, "id")
            reply_channel = lock(chrome.lock) do
                return get(chrome.reply_channel_per_id, message["id"], nothing)
            end
            if reply_channel !== nothing
                put!(reply_channel, message)
            end
        elseif method == "Runtime.bindingCalled"
            heard_beat(chrome, message["params"]["payload"])
        elseif method == "Runtime.exceptionThrown"
            details = message["params"]["exceptionDetails"]
            add_page_error(chrome, get(get(details, "exception", Dict()), "description", details["text"]))
        elseif method == "Runtime.consoleAPICalled" && message["params"]["type"] == "error"
            texts = String[console_text(argument) for argument in message["params"]["args"]]
            add_page_error(chrome, join(texts, " ")::String)
        elseif method == "Inspector.targetCrashed"
            @atomic chrome.failure = "the tab crashed"
        end
    end
    @atomicreplace chrome.failure nothing => "Chrome exited"
    return nothing
end

# A beat starts the silence again. A draw's beat allows a longer silence, by the draw's entries.
function heard_beat(chrome::Chrome, payload::AbstractString)::Nothing
    @atomic chrome.last_beat_time = time()
    beat = try
        JSON.parse(payload)
    catch
        nothing
    end
    if !(beat isa AbstractDict)
        @atomic chrome.failure = "a beat which isn't JSON: $(payload)"  # UNTESTED
    elseif get(beat, "kind", nothing) == "draw"
        @atomic chrome.silence_seconds = SILENCE_SECONDS + default_draw_seconds_per_entry() * beat["n_entries"]
    else
        @atomic chrome.silence_seconds = SILENCE_SECONDS
    end
    return nothing
end

# The text of an argument of a console call: a string value as it is, another value as JSON, and an object by its
# description.
function console_text(argument::AbstractDict)::String
    value = get(argument, "value", nothing)
    if value isa AbstractString
        return value
    elseif value !== nothing
        return JSON.json(value)
    else
        return String(get(argument, "description", ""))
    end
end

function add_page_error(chrome::Chrome, text::AbstractString)::Nothing
    lock(chrome.lock) do
        push!(chrome.page_errors, String(text))
        return nothing
    end
    return nothing
end

# The state of the examples of a page of a manual: the ids of their elements, those which show neither a graph nor an
# error box yet, and the id and the text of each which shows an error box.
const EXAMPLES_STATE_JAVASCRIPT = raw"""
    (() => {
        const ids = [...document.querySelectorAll('div[id^="somegraphs-example-"]')].map((element) => element.id);
        const error_box = (id) =>
            [...document.querySelectorAll(`#${CSS.escape(id)} div`)].find(
                (node) => node.firstElementChild?.textContent === "This graph can't be drawn",
            );
        const pending = ids.filter(
            (id) => document.querySelector(`#${CSS.escape(id)} svg.main-svg`) === null && error_box(id) === undefined,
        );
        const failed = ids.filter((id) => error_box(id) !== undefined).map((id) => [id, error_box(id).textContent]);
        return { ids, pending, failed };
    })()
    """

# How long the examples of a page of a manual may take to draw, in seconds.
const EXAMPLES_DRAW_SECONDS = 60.0

# The problems of the examples of the page of a manual at the `page_path`, which loads the bundle and draws its examples
# (by `SomeGraphs.show_examples`): an example which doesn't draw in `draw_seconds`, one which shows an error box, an
# uncaught exception or a console error of the page, or no example at all. A page with no problem gives none.
function examples_problems(page_path::AbstractString; draw_seconds::Real = EXAMPLES_DRAW_SECONDS)::Vector{String}
    chrome = started_chrome("file://" * abspath(page_path); ready_global = "SomeGraphs")
    try
        deadline = time() + draw_seconds
        state = evaluated(chrome, EXAMPLES_STATE_JAVASCRIPT)
        while !isempty(state["pending"]) && time() < deadline
            sleep(0.1)
            state = evaluated(chrome, EXAMPLES_STATE_JAVASCRIPT)
        end
        problems = String[]
        if isempty(state["ids"])
            push!(problems, "no examples")
        end
        for id in state["pending"]
            push!(problems, "the example $(id) didn't draw in $(draw_seconds) s")
        end
        for (id, text) in state["failed"]
            push!(problems, "the example $(id) shows an error box: $(text)")
        end
        lock(chrome.lock) do
            for page_error in chrome.page_errors
                push!(problems, "an error of the page: $(page_error)")
            end
            return nothing
        end
        return problems
    finally
        kill_chrome(chrome)
    end
end

# Send a command to Chrome (to the tab, if `is_in_page`), and return its result. Throw a `ChromeFailure` if the tab
# crashes, Chrome exits, or the page is silent for too long.
function send_command(
    chrome::Chrome,
    method::AbstractString,
    parameters::AbstractDict = Dict{String, Any}();
    is_in_page::Bool = true,
)::Any
    reply_channel = Channel{Any}(1)
    message = Dict{String, Any}("method" => method, "params" => parameters)
    if is_in_page && chrome.session_id !== nothing
        message["sessionId"] = chrome.session_id
    end
    id = lock(chrome.lock) do
        chrome.next_id += 1
        message["id"] = chrome.next_id
        chrome.reply_channel_per_id[chrome.next_id] = reply_channel
        try
            write(chrome.process, JSON.json(message), '\0')
        catch write_error
            if !(write_error isa Base.IOError)  # FLAKY TESTED
                rethrow()  # UNTESTED
            end
            @atomic chrome.failure = "Chrome exited"  # FLAKY TESTED
        end
        return chrome.next_id
    end
    while !isready(reply_channel) && (@atomic chrome.failure) === nothing && !is_silent(chrome)
        sleep(POLL_SECONDS)
    end
    lock(chrome.lock) do
        delete!(chrome.reply_channel_per_id, id)
        return nothing
    end
    failure = @atomic chrome.failure
    if isready(reply_channel)
        reply = take!(reply_channel)
        if haskey(reply, "error")
            error("the DevTools command $(method) failed: $(reply["error"]["message"])")
        end
        return reply["result"]
    elseif failure !== nothing
        throw(ChromeFailure(failure))
    else
        silence_seconds = @atomic chrome.silence_seconds
        throw(ChromeFailure("no beat for $(round(silence_seconds; digits = 1)) s"))
    end
end

function is_silent(chrome::Chrome)::Bool
    return time() - (@atomic chrome.last_beat_time) > (@atomic chrome.silence_seconds)
end

function stop_chrome()::Nothing
    chrome = CHROME[]
    if chrome !== nothing
        CHROME[] = nothing
        kill_chrome(chrome)
    end
    return nothing
end

function kill_chrome(chrome::Chrome)::Nothing
    kill(chrome.process, Base.SIGKILL)
    wait(chrome.process)
    # Chrome's child processes may still write into its profile directory for a moment after it is killed.
    delete_index = 1
    while true
        try
            rm(chrome.profile_directory; recursive = true, force = true)
            return nothing
        catch exception
            if !(exception isa Base.IOError) || delete_index >= N_PROFILE_DELETES  # FLAKY TESTED
                rethrow()  # FLAKY TESTED
            end
        end
        sleep(PROFILE_DELETE_SECONDS)  # FLAKY TESTED
        delete_index += 1  # FLAKY TESTED
    end
end

end  # module
