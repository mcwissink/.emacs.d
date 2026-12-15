if ! type ghostel_cmd >/dev/null 2>&1; then
    ghostel_cmd() {
        local payload="" arg
        while [ $# -gt 0 ]; do
            arg="${1//\\/\\\\}"
            arg="${arg//\"/\\\"}"
            payload="$payload\"$arg\" "
            shift
        done
        printf '\e]52;e;%s\e\\' "$payload"
    }
fi

buffer() {
    local tmpdir="${TMPDIR:-/tmp}" tempfile
    tempfile=$(mktemp "${tmpdir%/}/emacs-stdin-$USER.XXXXXXX")
    if cat - > "$tempfile" && [ -s "$tempfile" ]; then
        ghostel_cmd print-to-temp-buffer "$tempfile"
    else
        rm -f "$tempfile"
    fi
}
