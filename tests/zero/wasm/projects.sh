# Sourced by the gates that compile real projects.

# the sources of a project, after those of the projects it references; `$(FSHARP_WASM_CORE_DIR)` is read from FSHARP_WASM_CORE_DIR
project_sources() {
    local -A visited=()

    walk() {
        local path directory item
        path=$(realpath "$1")
        [ -n "${visited[$path]:-}" ] && return
        visited[$path]=1
        directory=$(dirname "$path")

        for item in $(items ProjectReference "$path"); do walk "$(cd "$directory" && realpath "$item")"; done
        for item in $(items Compile "$path"); do (cd "$directory" && realpath "$item"); done
    }

    # the Include paths of one kind of item of a project file
    items() { grep -oP "<$1 Include=\"\K[^\"]+" "$2" | sed "s#\\\\#/#g; s#\$(FSHARP_WASM_CORE_DIR)#${FSHARP_WASM_CORE_DIR:-}#" || true; }

    walk "$1"
}
