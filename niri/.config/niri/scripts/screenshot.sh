#!/usr/bin/env bash

SCREENS_DIR="${HOME}/Изображения/Снимки экрана/"
FILE_NAME="$(date +%Y-%m-%d_3%H-%M-%S).png"

create_dir() {
    mkdir -p "${SCREENS_DIR}"
}

case $1 in
    "r")
        create_dir
        grim -g "$(slurp)" "${SCREENS_DIR}/${FILE_NAME}" && wl-copy < "${SCREENS_DIR}/${FILE_NAME}"
        ;;
    "rs")
        create_dir
        grim -g "$(slurp)" "${SCREENS_DIR}/region_${FILE_NAME}" && satty --filename "${SCREENS_DIR}/region_${FILE_NAME}"
        ;;
    "a")
        create_dir
        grim "$SCREENS_DIR/full_${FILE_NAME}" && wl-copy < "${SCREENS_DIR}/full_${FILE_NAME}"
        ;;
    "as")
        create_dir
        grim "$SCREENS_DIR/full_${FILE_NAME}" && satty --filename "${SCREENS_DIR}/full_${FILE_NAME}"
        ;;
    *)
        exit 0
        ;;
esac
