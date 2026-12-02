#!/bin/sh

set -x

action=$1
language=$2
cwd=$3
buffer_name=$4
buffer_dir=$(dirname $buffer_name)

find_go_module_dir() {
    dir=$1

    while [ "$dir" != "$cwd" ]; do
        if [ -f "$dir/go.mod" ]; then
            printf '%s\n' "${dir#"$cwd"/}"
            return 0
        fi
        dir=$(dirname "$dir")
    done

    return 1
}

case "$language" in
    go)
        module_dir=$(find_go_module_dir "$cwd/$buffer_dir") || {
            echo "go.mod not found" >&2
            exit 1
        }

        buffer_relative_dir=${buffer_dir#"$module_dir"}
        buffer_relative_dir=${buffer_relative_dir#/}
        [ -n "$buffer_relative_dir" ] || buffer_relative_dir=.

        case "$action" in
            run)
                go run -C "$module_dir" ./${buffer_relative_dir}
                ;;
            *)
                echo "Unknown action: $action" >&2
                exit 1
                ;;
        esac
        ;;
    rust)
        case "$action" in
            run)
                cargo run
                ;;
            *)
                echo "Unknown action: $action" >&2
                exit 1
                ;;
        esac
        ;;
    *)
        echo "Unknown language: $language" >&2
        exit 1
        ;;
esac
