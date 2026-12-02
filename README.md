# Конфиги приложений

## Установка

Запусти `install.sh`. Работа скрипта проверялась только для ALT Linux.

```
Конфиги устанавливаются в `$HOME`, переопределить это можно через
переменную `STOW_TARGET_DIR`:

```sh
export STOW_TARGET_DIR="/home/username/path/to/target/dir"
```

## Список софта

- zsh
- niri
- alacritty
- swaylock
- GNU Emacs

## Добавление нового конфига

Скрипт автоматически запустит `stow` для каждого каталога. Чтобы
добавить новый конфиг достаточно создать новый каталог имея в виду,
что путь должен быть относителен к `STOW_TARGET_DIR`:

```sh
mkdir -p my-app/.config/my-app
mv ~/.config/my-app ./my-app/.config
./install.sh
```
