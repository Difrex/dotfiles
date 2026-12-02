#!/usr/bin/env bash

export PATH=${PATH}:/usr/bin:/usr/sbin:/bin:/sbin

check_package() {
    local package="$1"
    rpm -ql "$package" >/dev/null 2>&1
    if [[ $? -ne 0 ]]; then
        echo "false"
    else
        echo "true"
    fi
}

install_all_packages() {
    for package in $(cat packages.lst); do
        if [[ "$(check_package "$package")" != "true" ]]; then
            sudo apt-get install "$package"
        fi
    done
}

run_stow() {
    local target_dir="${STOW_TARGET_DIR}"
    if [[ -z "$target_dir" ]]; then
        target_dir="${HOME}"
    fi

    for package in *; do
        if [[ -d "$package" ]]; then
            stow --verbose=1 --target="$target_dir" "$package"
            echo "$package" configs installed
        fi
    done
}

main() {
    install_all_packages
    run_stow
}

main
