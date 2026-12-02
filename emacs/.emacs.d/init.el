;;; init.el --- Clean Emacs configuration -*- lexical-binding: t; -*-

;;; Code:
;;
;; Это самостоятельная замена Prelude. Файл читается сверху вниз, поэтому
;; сначала идёт инфраструктура (пакеты, интерфейс, базовое поведение), затем
;; пакеты и настройки языков. Секреты в init.el не хранятся — см. AI helpers
;; и файлы .env. Пользовательские настройки Customize лежат в custom.el.

;;; ---------------------------------------------------------------------------
;;; Package management
;;; ---------------------------------------------------------------------------
;; Чистая конфигурация вместо Prelude. Порядок разделов повторяет порядок
;; загрузки: пакеты -> интерфейс -> поведение редактора -> пакеты и языки.

;; При правке init.el предпочитать исходник, даже если рядом лежит старый .elc.
(setq load-prefer-newer t)
;; На старте разрешаем GC реже срабатывать: конфиг грузится быстрее.
(setq gc-cons-threshold 50000000)
;; Не спрашивать подтверждение для больших файлов до 100 МБ.
(setq large-file-warning-threshold 100000000)
;; Не засорять журнал systemd предупреждениями нативной компиляции.
(setq native-comp-async-report-warnings-errors 'silent)

;; cl-lib/subr-x нужны для используемых ниже cl-remove-if-not, string-trim и т.п.
(require 'cl-lib)
(require 'subr-x)
(require 'package)

;; Основные архивы: GNU ELPA, NonGNU ELPA и MELPA.
(setq package-archives
      '(("gnu"    . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa"  . "https://melpa.org/packages/")))

(package-initialize)

;; Обновлять список пакетов только при первом запуске (когда кэша ещё нет).
(unless package-archive-contents
  (package-refresh-contents))

;; use-package входит в Emacs, поэтому отдельно устанавливать его не нужно.
(require 'use-package)

;; Показывать в *Messages* время загрузки и настройки каждого пакета.
(setq use-package-verbose t)

;; Настройки, сохранённые через Customize, держим отдельно от init.el.
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file t t))

;;; ---------------------------------------------------------------------------
;;; UI
;;; ---------------------------------------------------------------------------
;; Минималистичный интерфейс: без тулбаров, системных диалогов и звуков.
(tooltip-mode -1)
(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(setq use-dialog-box nil)
(setq ring-bell-function 'ignore)
(setq inhibit-startup-screen t)

;; Вертикальный курсор-полоска. setq-default обязателен: cursor-type —
;; автоматически buffer-local переменная, обычный setq изменил бы только
;; буфер, в котором загружается init.el.
(setq-default cursor-type 'bar)
;; 0 отключает «затухание» мигания — курсор мигает бесконечно.
(setq blink-cursor-blinks 0)
(blink-cursor-mode 1)

;; Шрифт. default-frame-alist применяется к новым фреймам, set-face-attribute —
;; к уже созданным. При запуске через systemd-демон графического фрейма ещё нет,
;; поэтому set-frame-font вызываем только при наличии дисплея.
(add-to-list 'default-frame-alist '(font . "Go Mono 13"))
(set-face-attribute 'default nil :font "Go Mono 13")
(when (display-graphic-p)
  (set-frame-font "Go Mono 13" nil t))

;; Спокойный скролл: курсор не прыгает к краю, позиция сохраняется при прокрутке.
(setq scroll-margin 0
      scroll-conservatively 100000
      scroll-preserve-screen-position 1)
(pixel-scroll-precision-mode 1)

;; Показывать номер строки, колонки и размер буфера в mode-line.
(line-number-mode t)
(column-number-mode t)
(size-indication-mode t)

;; Минималистичный mode-line: стандартный показывает все minor-mode lighters
;; (LSP, FlyC, Projectile, company, ivy и т.д.) и из-за этого перегружен.
(use-package mood-line
  :ensure t
  :config
  (mood-line-mode 1))

;; Короткие ответы (y/n) вместо полных слов в вопросах minibuffer.
(setq use-short-answers t)

;; В заголовке фрейма — имя Emacs и путь к файлу (или имя буфера);
;; звёздочка в начале показывает несохранённые изменения.
(setq frame-title-format
      '((:eval (if (buffer-modified-p) "* " ""))
        invocation-name " - " (:eval (if (buffer-file-name)
                                          (abbreviate-file-name (buffer-file-name))
                                        "%b"))))

;; Подсветка строки с курсором.
(global-hl-line-mode 1)

;;; ---------------------------------------------------------------------------
;;; Editing defaults
;;; ---------------------------------------------------------------------------
;; Базовые соглашения по отступам: пробелы вместо табов, ширина 4.
(setq-default indent-tabs-mode nil)
(setq-default tab-width 4)
(setq-default c-basic-offset 4)
(setq-default standard-indent 4)

;; Всегда завершать файл переводом строки; TAB сначала выравнивает, затем
;; дополняет; не мигать на парной скобке (это делает show-paren).
(setq require-final-newline t)
(setq tab-always-indent 'complete)
(setq blink-matching-paren nil)
;; При вставке из другого приложения не терять прежнее содержимое kill-ring.
(setq save-interprogram-paste-before-kill t)
(setq kill-do-not-save-duplicates t)

;; Ввод поверх выделения заменяет его; автопарные скобки и автоотступы включены.
(delete-selection-mode 1)
(electric-pair-mode 1)
(electric-indent-mode 1)
;; Не удалять соседнюю пару при нажатии Backspace между скобками.
(setq electric-pair-delete-adjacent-pairs nil)

;; Подсвечивать парную скобку вместе со всем выражением.
(show-paren-mode 1)
(setq show-paren-style 'expression)

;; В Debian/Ubuntu site-start.d вешает flyspell на text-mode. Убираем этот хук:
;; flyspell здесь не нужен глобально.
(remove-hook 'text-mode-hook #'flyspell-mode-noerr)

;; M-; без выделения комментирует строку целиком, а с активным выделением —
;; только выделенный участок. Штатный comment-dwim без выделения добавляет
;; комментарий в конец строки, поэтому для этого случая используем comment-line.
(defun my/comment-dwim-line (&optional arg)
  "Закомментировать текущую строку или активное выделение."
  (interactive "*P")
  (if (use-region-p)
      (comment-dwim arg)
    (comment-line (if arg (prefix-numeric-value arg) 1))))

(global-set-key (kbd "M-;") #'my/comment-dwim-line)

;; Чистить хвостовые пробелы при каждом сохранении.
(add-hook 'before-save-hook #'delete-trailing-whitespace)

;; Если файл начинается с shebang, после сохранения сделать его исполняемым.
(add-hook 'after-save-hook
          #'executable-make-buffer-file-executable-if-script-p)

;; Небольшие улучшения поведения редактора.
(setq set-mark-command-repeat-pop t)       ; C-u C-SPC можно нажимать повторно
(setq window-combination-resize t)         ; делить окна пропорционально
(setq help-window-select t)                ; сразу переходить в окно справки
(setq ffap-machine-p-known 'reject)        ; не ходить в сеть при ffap
(setq imenu-auto-rescan t)                 ; обновлять imenu при изменениях
(setq read-process-output-max (* 1024 1024)) ; крупные порции вывода LSP/компилятора
(setq redisplay-skip-fontification-on-input t)
;; Некоторые серверы до сих пор ломаются на TLS 1.3 — оставляем 1.2.
(setq gnutls-algorithm-priority "NORMAL:-VERS-TLS1.3")

;; Разрешить команды, которые Emacs по умолчанию считает «опасными».
(put 'narrow-to-region 'disabled nil)
(put 'narrow-to-page 'disabled nil)
(put 'narrow-to-defun 'disabled nil)
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)
(put 'erase-buffer 'disabled nil)
(put 'dired-find-alternate-file 'disabled nil)

;; Dired: рекурсивные операции без лишних вопросов, цель копирования — другой
;; dired-буфер, если он открыт.
(setq dired-recursive-deletes 'always)
(setq dired-recursive-copies 'always)
(setq dired-dwim-target t)

;; Одинаковые имена файлов из разных каталогов различать по пути.
(setq uniquify-buffer-name-style 'forward)
(setq uniquify-separator "/")
(setq uniquify-after-kill-buffer-p t)
(setq uniquify-ignore-buffers-re "^\\*")

;; Компиляция: не спрашивать о сохранении, убивать старый процесс, показывать
;; первую ошибку; ANSI-цвета из вывода отображать в буфере компиляции.
(setq compilation-ask-about-save nil
      compilation-always-kill t
      compilation-scroll-output 'first-error)
(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)

;; В isearch показывать счётчик совпадений вида (3/17).
(setq isearch-lazy-count t)
(setq lazy-count-prefix-format "(%s/%s) ")

;; Автоматически перечитывать файлы, менять раскладку окон (winner) и
;; переключаться между окнами стрелками с Shift (windmove).
(global-auto-revert-mode 1)
(winner-mode 1)
(windmove-default-keybindings)

;; Бэкапы и автосохранения — во временный каталог, чтобы не мусорить в проектах.
(setq backup-directory-alist
      `((".*" . ,temporary-file-directory)))
(setq auto-save-file-name-transforms
      `((".*" ,temporary-file-directory t)))

;; Каталог для всего «состояния» Emacs (история, закладки, recentf и т.п.).
(defvar my/savefile-dir (expand-file-name "savefile" user-emacs-directory))
(unless (file-exists-p my/savefile-dir)
  (make-directory my/savefile-dir t))

;; Запоминать позицию курсора в каждом файле.
(setq save-place-file (expand-file-name "saveplace" my/savefile-dir))
(save-place-mode 1)

;; История minibuffer, поиска и kill-ring между сессиями.
(require 'savehist)
(setq savehist-additional-variables
      '(search-ring regexp-search-ring kill-ring)
      savehist-autosave-interval 60
      savehist-file (expand-file-name "savehist" my/savefile-dir))
;; В kill-ring могут попадать строки с text properties — перед сохранением
;; убираем их, иначе файл истории раздувается.
(add-hook 'savehist-save-hook
          (lambda ()
            (setq kill-ring
                  (mapcar #'substring-no-properties
                          (cl-remove-if-not #'stringp kill-ring)))))
(savehist-mode 1)

;; Недавние файлы. Автоочистку отключаем: она может тормозить старт.
(require 'recentf)
(setq recentf-save-file (expand-file-name "recentf" my/savefile-dir)
      recentf-max-saved-items 500
      recentf-max-menu-items 15
      recentf-auto-cleanup 'never)
(add-to-list 'recentf-exclude (regexp-quote my/savefile-dir))
(recentf-mode 1)

;; Закладки сохраняются после каждого изменения.
(require 'bookmark)
(setq bookmark-default-file (expand-file-name "bookmarks" my/savefile-dir)
      bookmark-save-flag 1)

;; Eshell и SemanticDB тоже хранят состояние в savefile.
(setq eshell-directory-name (expand-file-name "eshell" my/savefile-dir))
(setq semanticdb-default-save-directory
      (expand-file-name "semanticdb" my/savefile-dir))

;; Удалённые файлы открывать по ssh; ediff — в текущем фрейме (не плодить окна);
;; в режиме пересборки (reb) использовать строковый синтаксис regexp.
(setq tramp-default-method "ssh")
(setq ediff-window-setup-function 'ediff-setup-windows-plain)
(setq reb-re-syntax 'string)

;;; ---------------------------------------------------------------------------
;;; Environment
;;; ---------------------------------------------------------------------------
;; При запуске из systemd PATH может быть урезан. Для демона он задаётся
;; в drop-in ~/.config/systemd/user/emacs.service.d/10-path.conf, поэтому
;; exec-path-from-shell больше не нужен. При обычном запуске Emacs PATH
;; наследуется от графической сессии/шелла.

;;; ---------------------------------------------------------------------------
;;; Completion: ivy, swiper, counsel, ivy-rich, prescient
;;; ---------------------------------------------------------------------------
;; ivy — интерфейс выбора в minibuffer. :demand t здесь принципиален: из-за
;; :bind use-package иначе отложил бы загрузку, и M-x остался бы стандартным.
(use-package ivy
  :ensure t
  :demand t
  :config
  (ivy-mode 1)
  ;; Показывать недавние файлы и закладки в списке буферов.
  (setq ivy-use-virtual-buffers t)
  ;; Разрешать открывать minibuffer из minibuffer (нужно для counsel).
  (setq enable-recursive-minibuffers t)
  :bind (("C-c C-r" . ivy-resume)
         ("<f6>" . ivy-resume)))

;; swiper — поиск по текущему буферу с превью; занимает привычный C-s.
(use-package swiper
  :ensure t
  :after ivy
  :bind (("C-s" . swiper)))

;; counsel добавляет ivy-версии для M-x, поиска файлов, справки, git и т.п.
(use-package counsel
  :ensure t
  :after ivy
  :bind (("M-x" . counsel-M-x)
         ("C-x C-f" . counsel-find-file)
         ("<f1> f" . counsel-describe-function)
         ("<f1> v" . counsel-describe-variable)
         ("<f1> l" . counsel-find-library)
         ("<f2> i" . counsel-info-lookup-symbol)
         ("<f2> u" . counsel-unicode-char)
         ("C-c g" . counsel-git)
         ("C-c j" . counsel-git-grep)
         ("C-x l" . counsel-locate)
         ("M-y" . counsel-yank-pop))
  :config
  ;; C-r в minibuffer — поиск по истории ввода.
  (define-key minibuffer-local-map (kbd "C-r") #'counsel-minibuffer-history))

;; ivy-rich добавляет описания команд, буферов и файлов прямо в minibuffer.
(use-package ivy-rich
  :ensure t
  :after ivy
  :demand t
  :config
  ;; Сокращать длинные пути в списках файлов и буферов.
  (setq ivy-rich-path-style 'abbrev)
  (ivy-rich-mode 1))

;; ivy-prescient сортирует варианты по частоте и недавности использования;
;; prescient-persist-mode сохраняет эту статистику между сессиями.
(use-package ivy-prescient
  :ensure t
  :after ivy
  :demand t
  :config
  (setq prescient-persist-file
        (expand-file-name "prescient" my/savefile-dir))
  (ivy-prescient-mode 1)
  (prescient-persist-mode 1))

;;; ---------------------------------------------------------------------------
;;; Company
;;; ---------------------------------------------------------------------------
;; lsp-mode иногда отдаёт битый CompletionList (например, terraform-ls без
;; схемы провайдеров). company-capf в таком случае падает с wrong-type-argument;
;; перехватываем только эту ошибку, чтобы не ломать автодополнение целиком.
(defvar my/company-capf-error-warned nil
  "Показывалась ли уже ошибка company-capf в текущей сессии.")

(defun my/company-capf-ignore-malformed (orig &rest args)
  "Вызвать ORIG с ARGS, игнорируя битый список кандидатов от LSP."
  (condition-case err
      (apply orig args)
    (wrong-type-argument
     (if (eq (cadr err) 'listp)
         (progn
           (unless my/company-capf-error-warned
             (setq my/company-capf-error-warned t)
             (message "company-capf: проигнорирована ошибка LSP: %s"
                      (error-message-string err)))
           nil)
       (signal (car err) (cdr err))))))

;; Автодополнение. 0.1 c — достаточно быстро, но без постоянных всплывающих окон.
;; Основной источник — company-capf (LSP, elisp и другие CAPF). company-yasnippet
;; добавляет личные сниппеты в попап; остальные бэкенды оставлены только как
;; лёгкие fallback'и: CMake, пути к файлам и слова из буфера. Старые
;; bbdb/semantic/clang/etags/anaconda больше не нужны.
(use-package company
  :ensure t
  :config
  (setq company-idle-delay 0.1)
  (setq company-show-numbers t)
  (setq company-tooltip-limit 10)
  (setq company-minimum-prefix-length 2)
  (setq company-tooltip-align-annotations t)
  (setq company-tooltip-flip-when-above t)
  (setq company-backends
        '(company-capf company-yasnippet company-cmake company-files
          company-dabbrev))
  (require 'company-capf)
  (unless (advice-member-p #'my/company-capf-ignore-malformed 'company-capf)
    (advice-add 'company-capf :around #'my/company-capf-ignore-malformed))
  (global-company-mode 1))

;; Fuzzy-фильтрация кандидатов company: «varmtu» находит
;; «var.network_default_mtu». flx даёт более осмысленную сортировку.
(use-package flx
  :ensure t)

(defun my/company-fuzzy-ignore-lsp-passthrough (&rest _)
  "Не пропускать LSP-кандидатов без fuzzy-фильтрации."
  nil)

(defun my/company-fuzzy-backend-prefix-get (orig backend)
  "Для LSP после точки запрашивать кандидатов с пустым префиксом.
company-capf с точкой возвращает 0 кандидатов; пустой префикс отдаёт
полный список, который потом fuzzy-фильтруется по реальному вводу."
  (if (and (eq backend 'company-capf)
           (bound-and-true-p company-fuzzy--is-trigger-prefix-p)
           (company-fuzzy--lsp-connected-p))
      ""
    (funcall orig backend)))

(defun my/company-fuzzy-prefix-trigger (orig command &rest args)
  "Сохранить LSP-триггер, чтобы company не применял minimum-prefix-length.
Возвращает (PREFIX \"\" t), как company-capf, вместо простой строки."
  (let ((result (apply orig command args)))
    (if (and (eq command 'prefix)
             (stringp result)
             (member result company-fuzzy-trigger-symbols)
             (company-fuzzy--lsp-connected-p))
        (list result "" t)
      result)))

(use-package company-fuzzy
  :ensure t
  :after company
  :config
  (setq company-fuzzy-sorting-backend 'flx)
  (setq company-fuzzy-prefix-on-top t)
  ;; По умолчанию company-fuzzy не фильтрует company-capf при подключённом
  ;; LSP. Отключаем этот passthrough, иначе fuzzy не работает в Terraform.
  (unless (advice-member-p #'my/company-fuzzy-ignore-lsp-passthrough
                           'company-fuzzy--lsp-passthrough)
    (advice-add 'company-fuzzy--lsp-passthrough :override
                #'my/company-fuzzy-ignore-lsp-passthrough))
  ;; company-fuzzy отдаёт точку как обычный строковый префикс. Company
  ;; сравнивает его длину с company-minimum-prefix-length и не открывает
  ;; попап. Возвращаем формат company-capf, где t отключает эту проверку.
  (unless (advice-member-p #'my/company-fuzzy-backend-prefix-get
                           'company-fuzzy--backend-prefix-get)
    (advice-add 'company-fuzzy--backend-prefix-get :around
                #'my/company-fuzzy-backend-prefix-get))
  (unless (advice-member-p #'my/company-fuzzy-prefix-trigger
                           'company-fuzzy-all-other-backends)
    (advice-add 'company-fuzzy-all-other-backends :around
                #'my/company-fuzzy-prefix-trigger))
  (global-company-fuzzy-mode 1))

;; Yasnippet: личные сниппеты лежат в ~/.emacs.d/snippets (каталог из dotfiles).
;; Глобальный режим включает yas-minor-mode во всех буферах; TAB раскрывает
;; сниппет, если до курсора набран его триггер (например, alert в yaml-mode).
(use-package yasnippet
  :ensure t
  :demand t
  :init
  (setq yas-snippet-dirs
        (list (expand-file-name "snippets" user-emacs-directory)))
  :config
  (yas-global-mode 1)
  ;; Загрузить таблицы сразу, не откладывая до первого буфера нужного mode.
  (yas-reload-all t))

;; completion-preview-mode: встроенные ghost-подсказки CAPF прямо в буфере.
;; Небольшая задержка уменьшает мельтешение при быстром наборе; C-i вставляет
;; подсказку, M-i дополняет до общего префикса всех кандидатов.
(use-package completion-preview
  :ensure nil
  :config
  (setq completion-preview-idle-delay 0.2)
  (global-completion-preview-mode 1))

;;; ---------------------------------------------------------------------------
;;; Projects and VCS
;;; ---------------------------------------------------------------------------
;; Projectile: список известных проектов хранится в projectile-known-projects-file
;; (по умолчанию ~/.emacs.d/projectile-bookmarks.eld), кэш — в savefile.
;; :demand t нужен, чтобы projectile-mode и история проектов были готовы сразу;
;; C-c p вешаем именно как префиксную keymap, а не как команду.
(use-package projectile
  :ensure t
  :demand t
  :config
  (setq projectile-cache-file (expand-file-name "projectile.cache" my/savefile-dir))
  (setq projectile-switch-project-action 'projectile-dired)
  (projectile-mode 1)
  :bind-keymap ("C-c p" . projectile-command-map))

;; Magit: быстрый коммит (C-x c) и push (C-c M-p).
(use-package magit
  :ensure t
  :bind (("C-x c" . magit-commit)
         ("C-c M-p" . magit-push)))

;; Forge: issues и MR/PR прямо в magit-status. Для GitLab нужен gitlab.user
;; в git config и токен в ~/.authinfo (или ~/.authinfo.gpg); база forge
;; хранится в savefile, чтобы не засорять ~/.emacs.d.
(use-package forge
  :ensure t
  :after magit
  :init
  (setq forge-database-file
        (expand-file-name "forge-database.sqlite" my/savefile-dir))
  :config
  ;; Self-hosted GitLab: без явной записи Forge не знает API-хост и
  ;; считает репозиторий на vcs.bingo-boom.ru неотслеживаемым.
  (add-to-list 'forge-alist
               '(
                 forge-gitlab-repository)))

;;; GitLab CI для текущего MR
;;
;; Forge не загружает статус pipeline GitLab, поэтому запрашиваем его сами
;; через те же обёртки и токен, что использует Forge (forge--glab-get).
;; Команда работает в буфере forge-pullreq-mode; в magit-status достаточно
;; поставить курсор на секцию MR. Показываем последний pipeline и его job'ы
;; в отдельном read-only буфере, ссылки открываются как кнопки.

(defvar-local my/forge-gitlab-mr-ci--topic nil
  "Forge-топик, для которого построен текущий CI-буфер.")

(defvar-local my/forge-gitlab-mr-ci--pipeline-url nil
  "URL последнего pipeline в текущем CI-буфере.")

(defvar-keymap my/forge-gitlab-mr-ci-mode-map
  :parent special-mode-map
  "g" #'my/forge-gitlab-mr-ci-refresh
  "b" #'my/forge-gitlab-mr-ci-browse-pipeline)

(define-derived-mode my/forge-gitlab-mr-ci-mode special-mode "GitLab-CI"
  "Режим для буфера со статусом GitLab CI."
  :interactive nil)

(defun my/forge-gitlab-mr-ci--browse-button (button)
  "Открыть URL, сохранённый в свойстве BUTTON."
  (browse-url (button-get button 'url)))

(defun my/forge-gitlab-mr-ci--insert-url (url)
  "Вставить URL как кликабельную кнопку."
  (if (and (stringp url) (not (string-empty-p url)))
      (insert-button url
                     'action #'my/forge-gitlab-mr-ci--browse-button
                     'url url
                     'follow-link t
                     'help-echo (format "Открыть %s" url))
    (insert "-")))

(defun my/forge-gitlab-mr-ci--format-duration (seconds)
  "Отформатировать длительность задания SECONDS."
  (if (numberp seconds)
      (let ((s (max 0 (floor seconds))))
        (if (>= s 3600)
            (format "%d:%02d:%02d" (/ s 3600) (/ (% s 3600) 60) (% s 60))
          (format "%d:%02d" (/ s 60) (% s 60))))
    "-"))

(defun my/forge-gitlab-mr-ci--status (status)
  "Раскрасить строковый статус GitLab STATUS."
  (propertize (or status "unknown")
              'face
              (pcase status
                ((or "success" "passed") 'success)
                ((or "failed" "canceled") 'error)
                ((or "running" "pending" "preparing" "created"
                     "manual" "waiting_for_resource" "scheduled") 'warning)
                (_ 'default))))

(defun my/forge-gitlab-mr-ci--latest-pipeline (pipelines)
  "Вернуть последний pipeline из списка PIPELINES."
  (car (sort (copy-sequence pipelines)
             (lambda (a b)
               (> (or (alist-get 'id a) 0)
                  (or (alist-get 'id b) 0))))))

(defun my/forge-gitlab-mr-ci--fetch (topic repo)
  "Получить pipeline и job'ы для TOPIC через GitLab API."
  (condition-case err
      (let* ((pipelines
              (forge--glab-get repo
                (format "/projects/:project/merge_requests/%s/pipelines"
                        (oref topic number))
                '((per_page . 100))
                :unpaginate t))
             (pipeline (my/forge-gitlab-mr-ci--latest-pipeline pipelines)))
        (list :pipeline pipeline
              :jobs (and pipeline
                         (forge--glab-get repo
                           (format "/projects/:project/pipelines/%s/jobs"
                                   (alist-get 'id pipeline))
                           '((per_page . 100))
                           :unpaginate t))))
    (error
     (user-error "Не удалось получить статус GitLab CI: %s"
                 (error-message-string err)))))

(defun my/forge-gitlab-mr-ci--display (topic)
  "Показать CI-статус для TOPIC в отдельном буфере."
  (let* ((repo (forge-get-repository topic))
         (_ (unless (forge-gitlab-repository--eieio-childp repo)
              (user-error "CI-статус доступен только для GitLab merge request")))
         (data (my/forge-gitlab-mr-ci--fetch topic repo))
         (pipeline (plist-get data :pipeline))
         (jobs (plist-get data :jobs))
         (mr-url (forge-get-url topic))
         (pipeline-url (alist-get 'web_url pipeline))
         (name (format "*GitLab CI: %s*" (oref topic slug))))
    (with-current-buffer (get-buffer-create name)
      (my/forge-gitlab-mr-ci-mode)
      (setq-local my/forge-gitlab-mr-ci--topic topic)
      (setq-local my/forge-gitlab-mr-ci--pipeline-url pipeline-url)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "MR %s: %s\n" (oref topic slug) (oref topic title)))
        (insert "MR:       ")
        (my/forge-gitlab-mr-ci--insert-url mr-url)
        (insert "\n")
        (if (null pipeline)
            (insert "\nPipeline: нет (у MR ещё не было запусков CI)\n")
          (insert (format "\nPipeline: #%s — %s\n"
                          (alist-get 'id pipeline)
                          (my/forge-gitlab-mr-ci--status
                           (alist-get 'status pipeline))))
          (insert (format "Ref:      %s%s\n"
                          (or (alist-get 'ref pipeline) "-")
                          (if-let* ((sha (alist-get 'sha pipeline)))
                              (format " @ %s"
                                      (substring sha 0 (min 10 (length sha))))
                            "")))
          (insert "URL:      ")
          (my/forge-gitlab-mr-ci--insert-url pipeline-url)
          (insert "\n")
          (insert (format "\nJobs (%d):\n" (length jobs)))
          (if (null jobs)
              (insert "  нет заданий\n")
            (dolist (job jobs)
              (insert (format "  %-14s %-30s %-10s %8s  "
                              (or (alist-get 'stage job) "-")
                              (or (alist-get 'name job) "-")
                              (my/forge-gitlab-mr-ci--status
                               (alist-get 'status job))
                              (my/forge-gitlab-mr-ci--format-duration
                               (alist-get 'duration job))))
              (my/forge-gitlab-mr-ci--insert-url (alist-get 'web_url job))
              (insert "\n")))))
      (set-buffer-modified-p nil)
      (goto-char (point-min)))
    (pop-to-buffer name)))

(defun my/forge-gitlab-mr-ci ()
  "Показать статус GitLab CI для текущего merge request."
  (interactive)
  (my/forge-gitlab-mr-ci--display (forge-current-pullreq t)))

(defun my/forge-gitlab-mr-ci-refresh ()
  "Обновить статус GitLab CI в текущем буфере."
  (interactive)
  (unless (derived-mode-p 'my/forge-gitlab-mr-ci-mode)
    (user-error "Это не буфер GitLab CI"))
  (let ((topic my/forge-gitlab-mr-ci--topic))
    (unless topic
      (user-error "В этом буфере нет связанного MR"))
    (my/forge-gitlab-mr-ci--display topic)))

(defun my/forge-gitlab-mr-ci-browse-pipeline ()
  "Открыть последний pipeline в браузере."
  (interactive)
  (if my/forge-gitlab-mr-ci--pipeline-url
      (browse-url my/forge-gitlab-mr-ci--pipeline-url)
    (user-error "В этом буфере нет pipeline")))

(with-eval-after-load 'forge
  (keymap-set forge-topic-mode-map "C-c C-p" #'my/forge-gitlab-mr-ci))

(with-eval-after-load 'magit-status
  (keymap-set magit-status-mode-map "C-c C-p" #'my/forge-gitlab-mr-ci))

;; git-link: ссылка на текущую строку/коммит в веб-интерфейсе GitLab/GitHub
;; (M-x git-link). По умолчанию ссылка кладётся в kill-ring, а не открывается.
;; git-link в magit-revision не может определить файл — логично ссылаться
;; на коммит. Совет срабатывает только на эту конкретную ошибку.
(defun my/git-link-commit-fallback (orig &rest args)
  (condition-case err
      (apply orig args)
    (user-error
     (if (and (derived-mode-p 'magit-revision-mode)
              (string-match-p "figure out what to link to"
                              (error-message-string err)))
         (git-link-commit (or (car args) "origin"))
       (signal (car err) (cdr err))))))

(use-package git-link
  :ensure t
  :config
  ;; Ссылки на self-hosted GitLab; git-link ищет "gitlab" в имени хоста.
  (add-to-list 'git-link-remote-alist
               '("vcs\\.bingo-boom\\.ru" git-link-gitlab))
  (add-to-list 'git-link-commit-remote-alist
               '("vcs\\.bingo-boom\\.ru" git-link-commit-gitlab))
  (unless (advice-member-p #'my/git-link-commit-fallback 'git-link)
    (advice-add 'git-link :around #'my/git-link-commit-fallback)))

;; magit-todos: список TODO/FIXME в magit-status, с переходом к строке.
(use-package magit-todos
  :ensure t
  :after magit
  :config
  (magit-todos-mode 1))

;; Современный сайдбар вместо project-explorer. C-x M-e открывает/закрывает
;; treemacs; при первом открытии текущий проект добавляется автоматически
;; (через projectile/project.el). Скрытые файлы по умолчанию не показываются,
;; переключить их можно командой `treemacs-toggle-show-dotfiles'.
(defun my/treemacs-toggle ()
  "Открыть или закрыть treemacs для текущего проекта."
  (interactive)
  (if (treemacs-get-local-window)
      (treemacs)
    (treemacs-add-and-display-current-project)))

(use-package treemacs
  :ensure t
  :demand t
  :bind (("C-x M-e" . my/treemacs-toggle))
  :config
  (setq treemacs-width 30)
  (setq treemacs-show-hidden-files nil)
  (treemacs-follow-mode 1)
  (treemacs-filewatch-mode 1)
  (treemacs-git-mode 'simple))

;; Интеграция treemacs с projectile: список проектов и автоопределение корня.
(use-package treemacs-projectile
  :ensure t
  :after (treemacs projectile)
  :demand t)

;; Монохромные иконки all-the-icons вместо цветных PNG из темы Default.
;; all-the-icons-color-icons нужно выставить до создания темы, иначе иконки
;; уже будут созданы с цветными face; поэтому это в :init, а не в :config.
(use-package treemacs-all-the-icons
  :ensure t
  :after treemacs
  :init
  (setq all-the-icons-color-icons nil)
  :config
  (treemacs-load-theme "all-the-icons"))

;; Показывать изменения VCS в левой кромке окна, в dired и после обновления magit.
(use-package diff-hl
  :ensure t
  :config
  (global-diff-hl-mode 1)
  (add-hook 'dired-mode-hook #'diff-hl-dired-mode)
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh))

;;; ---------------------------------------------------------------------------
;;; Editing helpers
;;; ---------------------------------------------------------------------------
;; crux — набор мелких удобных команд: умный C-a, открытие новой строки,
;; дублирование строки/региона, переименование буфера вместе с файлом и т.п.
(use-package crux
  :ensure t
  :bind (("C-<backspace>" . crux-kill-line-backwards)
         ([remap kill-whole-line] . crux-kill-whole-line)
         ("C-^" . crux-top-join-line)
         ("C-a" . crux-move-beginning-of-line)
         ("M-o" . crux-smart-open-line)
         ("<S-return>" . crux-smart-open-line)
         ("<C-S-return>" . crux-smart-open-line-above)
         ("C-c o" . crux-open-with)
         ("C-c n" . crux-cleanup-buffer-or-region)
         ("C-c f" . crux-recentf-find-file)
         ("C-M-z" . crux-indent-defun)
         ("C-c u" . crux-view-url)
         ("C-c e" . crux-eval-and-replace)
         ("C-c s" . crux-swap-windows)
         ("C-c D" . crux-delete-file-and-buffer)
         ("C-c d" . crux-duplicate-current-line-or-region)
         ("C-c M-d" . crux-duplicate-and-comment-current-line-or-region)
         ("C-c r" . crux-rename-buffer-and-file)
         ("C-c t" . crux-visit-term-buffer)
         ("C-c k" . crux-kill-other-buffers)
         ("C-c I" . crux-find-user-init-file)
         ("C-c S" . crux-find-shell-init-file)))

;; Несколько курсоров: C-> / C-< добавляют курсор к следующему/предыдущему
;; совпадению, C-S-c C-S-c — по строкам региона.
(use-package multiple-cursors
  :ensure t
  :bind (("C-S-c C-S-c" . mc/edit-lines)
         ("C-<" . mc/mark-previous-like-this)
         ("C->" . mc/mark-next-like-this)
         ("C-c C-<" . mc/mark-all-like-this)))

;; Постепенное расширение региона по синтаксису (слово -> выражение -> блок).
(use-package expand-region
  :ensure t
  :bind (("C-=" . er/expand-region)))

;; avy — прыжки по видимой части буфера: нажимаем C-: (или M-g f/w/e),
;; вводим символ/строку и выбираем подсказку-букву.
(use-package avy
  :ensure t
  :config
  (setq avy-background t
        avy-style 'at-full)
  :bind (("C-:" . avy-goto-char)
         ("C-'" . avy-goto-char-2)
         ("M-g f" . avy-goto-line)
         ("M-g w" . avy-goto-word-1)
         ("M-g e" . avy-goto-word-0)
         ("C-c v" . avy-goto-word-or-subword-1)))

;; ace-window заменяет other-window: показывает номера окон и переключает по ним.
(use-package ace-window
  :ensure t
  :bind (([remap other-window] . ace-window)))

;; zop-to-char — удаление до указанного символа (M-z) или включая его (M-Z).
(use-package zop-to-char
  :ensure t
  :bind (("M-z" . zop-up-to-char)
         ("M-Z" . zop-to-char)))

;; Просмотр и выбор из kill-ring (истории убитого текста).
(use-package browse-kill-ring
  :ensure t
  :commands browse-kill-ring)

;; easy-kill: убить/скопировать по объектам (слово, строка, URL) без ручного
;; выделения; M-w заменяется на easy-kill.
(use-package easy-kill
  :ensure t
  :bind (([remap kill-ring-save] . easy-kill)
         ([remap mark-sexp] . easy-mark)))

;; Перемещение текущей строки (или выделенных строк) вверх/вниз.
(use-package move-text
  :ensure t
  :bind (("<C-S-up>" . move-text-up)
         ("<C-S-down>" . move-text-down)
         ("<M-S-up>" . move-text-up)
         ("<M-S-down>" . move-text-down)))

;; Арифметика с числом под курсором: C-c . + 5, C-c . * 2 и т.п.
;; smartrep позволяет не отпускать префикс C-c . для повторных операций.
(use-package operate-on-number
  :ensure t
  :after smartrep
  :config
  (smartrep-define-key global-map "C-c ."
    '(("+" . apply-operation-to-number-at-point)
      ("-" . apply-operation-to-number-at-point)
      ("*" . apply-operation-to-number-at-point)
      ("/" . apply-operation-to-number-at-point)
      ("\\" . apply-operation-to-number-at-point)
      ("^" . apply-operation-to-number-at-point)
      ("<" . apply-operation-to-number-at-point)
      (">" . apply-operation-to-number-at-point)
      ("#" . apply-operation-to-number-at-point)
      ("%" . apply-operation-to-number-at-point)
      ("'" . operate-on-number-at-point))))

;; Вспомогательный пакет для «залипающих» префиксов (см. operate-on-number).
(use-package smartrep
  :ensure t)

;; vundo — визуальное дерево undo на базе встроенного undo. C-x u открывает
;; дерево текущего буфера: n/p — следующая/предыдущая запись, f/b — вперёд/назад
;; по ветке, d — diff, q или RET — выход. Стрелки отключены, чтобы не мешали
;; навигации. undo-tree больше не включается, чтобы два механизма undo не
;; конфликтовали; пакет остаётся установленным, но неактивным.
(use-package vundo
  :ensure t
  :bind (("C-x u" . vundo))
  :config
  (define-key vundo-mode-map (kbd "<up>") nil)
  (define-key vundo-mode-map (kbd "<down>") nil)
  (define-key vundo-mode-map (kbd "<left>") nil)
  (define-key vundo-mode-map (kbd "<right>") nil))

;; dape — современный отладчик по Debug Adapter Protocol. Запуск — C-c C-d
;; (C-c d уже занят crux). Dape сам назначает префикс C-x C-a: b — breakpoint,
;; n/s/o — шаги, c — продолжить, i — info, R — REPL, q — выход.
;; Готовые конфиги Go (dlv) и Python (debugpy) уже входят в dape; отдельно
;; нужны только сами адаптеры: dlv в PATH и python-модуль debugpy.
(use-package dape
  :ensure t
  :bind (("C-c C-d" . dape))
  :custom
  ;; Панели info/REPL размещать справа от исходника; inlay hints включены
  ;; по умолчанию (dape-inlay-hints = t — текущая и предыдущая строки).
  (dape-buffer-window-arrangement 'right))

;; Подсвечивать изменения, сделанные командами (undo, yank и т.п.).
(use-package volatile-highlights
  :ensure t
  :config
  (volatile-highlights-mode 1))

;; which-key показывает продолжения недонажатых префиксов (C-c, C-x ...).
(use-package which-key
  :ensure t
  :config
  (which-key-mode 1))

;; Подсветка TODO/FIXME/NOTE и подобных меток в коде.
(use-package hl-todo
  :ensure t
  :config
  (global-hl-todo-mode 1))

;; imenu сразу по всем буферам — быстрый переход к функции/классу.
(use-package imenu-anywhere
  :ensure t
  :bind (("C-c i" . imenu-anywhere)))

;; Краткая шпаргалка по клавишам текущего major-mode (в help-map).
(use-package discover-my-major
  :ensure t
  :bind (:map help-map ("C-m" . discover-my-major)))

;; Автосохранение при переключении буферов/окон. Go-буферы исключены, чтобы
;; apheleia не форматировал их при каждом переключении — только при явном save.
(use-package super-save
  :ensure t
  :config
  (add-to-list 'super-save-triggers 'ace-window)
  (add-to-list 'super-save-predicates
               (lambda () (not (memq major-mode '(go-mode go-ts-mode)))))
  (super-save-mode 1))

;; Уважать .editorconfig в проектах (отступы, charset, final newline).
(use-package editorconfig
  :ensure t
  :config
  (editorconfig-mode 1))

;; apheleia: асинхронный format-on-save. Форматтер запускается после записи
;; файла и не блокирует редактор. Список режимов ограничен установленными
;; инструментами (gofmt, black, terraform fmt), чтобы не ловить ошибки на save.
(use-package apheleia
  :ensure t
  :config
  (setq apheleia-mode-alist
        '((go-mode . gofmt)
          (go-ts-mode . gofmt)
          (python-mode . black)
          (python-ts-mode . black)
          (terraform-mode . terraform)))
  (apheleia-global-mode 1))

;;; ---------------------------------------------------------------------------
;;; Global keybindings
;;; ---------------------------------------------------------------------------
;; Глобальные сочетания: выравнивание, обратное переключение окна, eshell/shell,
;; ibuffer, меню-бар по F12 и т.п.
(global-set-key (kbd "C-x \\") #'align-regexp)
(global-set-key (kbd "C-x O") (lambda () (interactive) (other-window -1)))
(global-set-key (kbd "C-x m") #'eshell)
(global-set-key (kbd "C-x M") (lambda () (interactive) (eshell t))) ; eshell в новом окне
(global-set-key (kbd "C-x M-m") #'shell)
(global-set-key (kbd "C-x C-m") #'execute-extended-command)
(global-set-key (kbd "C-x C-b") #'ibuffer)
(global-set-key (kbd "<f12>") #'menu-bar-mode)
(global-set-key (kbd "C-c g") #'counsel-git)
(global-set-key (kbd "C-s") #'swiper)

;; Дополнительные клавиши в help-map и isearch.
(define-key help-map "A" #'apropos)
(define-key help-map (kbd "C-f") #'find-function)
(define-key help-map (kbd "C-k") #'find-function-on-key)
(define-key help-map (kbd "C-v") #'find-variable)
(define-key help-map (kbd "C-l") #'find-library)
(define-key help-map (kbd "C-i") #'info-display-manual)
(define-key isearch-mode-map (kbd "C-o") #'isearch-occur)

;;; ---------------------------------------------------------------------------
;;; Org
;;; ---------------------------------------------------------------------------
;; org входит в Emacs (:ensure nil). Логируем закрытие задач в drawer, включаем
;; org-habit. C-c a занят aidermacs, поэтому agenda на C-c A.
(use-package org
  :ensure nil
  :config
  (require 'org-habit)
  (setq org-log-done t)
  (setq org-log-into-drawer t)
  :bind (("C-c l" . org-store-link)
         ("C-c A" . org-agenda)
         ("C-c c" . org-capture)
         ("C-c b" . org-switchb)))

;; В org-mode визуальные отступы и «умный» C-a в начале строки.
(add-hook 'org-mode-hook
          (lambda ()
            (org-indent-mode 1)
            (define-key org-mode-map (kbd "C-a") #'org-beginning-of-line)))

;;; ---------------------------------------------------------------------------
;;; Markdown and other file types
;;; ---------------------------------------------------------------------------
;; Markdown рендерится внешней командой markdown (если она установлена).
(use-package markdown-mode
  :ensure t
  :mode ("\\.markdown\\'" "\\.md\\'")
  :config
  (setq markdown-command "markdown"))

;; YAML-режим и git-режимы подгружаются по требованию, а не при старте.
(use-package yaml-mode
  :ensure t
  :defer t)

;; Dockerfile и CMake — по имени/расширению файла.
(use-package dockerfile-mode
  :ensure t
  :mode "Dockerfile\\'")

(use-package git-modes
  :ensure t
  :defer t)

(use-package cmake-mode
  :ensure t
  :mode (("CMakeLists\\.txt\\'" . cmake-mode)
         ("\\.cmake\\'" . cmake-mode)))

;;; ---------------------------------------------------------------------------
;;; Infrastructure: Terraform, Ansible, nginx, Jinja
;;; ---------------------------------------------------------------------------
;; Terraform/HCL: подсветка, отступы, imenu и folding. terraform-mode
;; наследуется от hcl-mode; LSP-клиент terraform-ls уже есть в lsp-mode.
;;
;; terraform-ls ищет .terraform и схему провайдеров в корне модуля, а не в
;; корне git-проекта. Иначе он не знает вложенных блоков (memory, network_device
;; и т.п.) и дополнение падает с "unknown block type". Поэтому для
;; terraform-mode подсказываем lsp-mode ближайший каталог с .terraform или .tf.
(defun my/terraform-module-root ()
  "Вернуть корень Terraform-модуля для текущего буфера."
  (let* ((start (file-name-as-directory (expand-file-name default-directory)))
         (project-root (or (ignore-errors
                             (file-name-as-directory
                              (expand-file-name (projectile-project-root))))
                           start))
         (dir start)
         terraform-root
         tf-root)
    (while (and dir
                (string-prefix-p project-root
                                 (file-name-as-directory (expand-file-name dir)))
                (not terraform-root))
      (when (or (file-exists-p (expand-file-name ".terraform" dir))
                (file-exists-p (expand-file-name ".terraform.lock.hcl" dir)))
        (setq terraform-root dir))
      (unless tf-root
        (when (directory-files dir t "\\.tf\\'")
          (setq tf-root dir)))
      (setq dir (file-name-directory (directory-file-name dir))))
    (or terraform-root tf-root start)))

(defun my/terraform-lsp-root (orig)
  "Для terraform-mode вернуть корень модуля, иначе обычное поведение."
  (if (derived-mode-p 'terraform-mode)
      (my/terraform-module-root)
    (funcall orig)))

(with-eval-after-load 'lsp-mode
  (advice-add 'lsp--suggest-project-root :around #'my/terraform-lsp-root))

(defun my/terraform-defaults ()
  (outline-minor-mode 1)
  (lsp-deferred))

(use-package terraform-mode
  :ensure t
  :mode ("\\.tf\\'" "\\.tfvars\\'")
  :custom
  (terraform-indent-level 2)
  :hook (terraform-mode . my/terraform-defaults))

(use-package hcl-mode
  :ensure t
  :mode "\\.hcl\\'")

;; Ansible Vault: пакет сам распознаёт файлы с заголовком $ANSIBLE_VAULT,
;; расшифровывает их при открытии и шифрует обратно при сохранении. Пароль
;; берётся из ansible.cfg (vault_password_file) или ANSIBLE_VAULT_PASSWORD_FILE.
;; Префикс C-c V вместо стандартного C-c a, чтобы не перекрывать aidermacs.
(use-package ansible-vault
  :ensure t
  :init
  (setq ansible-vault-minor-mode-prefix "C-c V"))

;; nginx.conf и конфиги сайтов в sites-available/sites-enabled.
(use-package nginx-mode
  :ensure t
  :mode ("nginx\\.conf\\'"
         "/nginx/.+\\.conf\\'"
         "/sites-\\(available\\|enabled\\)/"))

;; Jinja2 для шаблонов .j2 (Ansible и т.п.). Файлы .jinja/.jinja2 по-прежнему
;; открываются в web-mode, где тоже есть поддержка Jinja.
(use-package jinja2-mode
  :ensure t
  :mode "\\.j2\\'")

;;; ---------------------------------------------------------------------------
;;; Tree-sitter remapping
;;; ---------------------------------------------------------------------------
;; Если для языка установлена грамматика tree-sitter, автоматически открывать
;; соответствующий *-ts-mode. Если грамматики нет — остаётся обычный режим.
(defun my/treesit-remap (grammar old-mode new-mode)
  (when (and (fboundp 'treesit-ready-p) (treesit-ready-p grammar t))
    (add-to-list 'major-mode-remap-alist (cons old-mode new-mode))))

(my/treesit-remap 'c 'c-mode 'c-ts-mode)
(my/treesit-remap 'cpp 'c++-mode 'c++-ts-mode)
(my/treesit-remap 'go 'go-mode 'go-ts-mode)
(my/treesit-remap 'python 'python-mode 'python-ts-mode)
(my/treesit-remap 'javascript 'js-mode 'js-ts-mode)
(my/treesit-remap 'json 'js-json-mode 'json-ts-mode)
(my/treesit-remap 'bash 'sh-mode 'bash-ts-mode)
(my/treesit-remap 'css 'css-mode 'css-ts-mode)
(my/treesit-remap 'yaml 'yaml-mode 'yaml-ts-mode)

;;; ---------------------------------------------------------------------------
;;; Programming core: flycheck, LSP
;;; ---------------------------------------------------------------------------
;; flycheck установлен, но глобально не включён: диагностику в основном даёт LSP.
;; Лимит строки для flake8 — 120 символов, как и whitespace-line-column ниже.
(use-package flycheck
  :ensure t
  :defer t
  :config
  (setq flycheck-flake8-maximum-line-length 120))

;; lsp-mode — общий клиент для gopls, pyright, clangd, ts-ls и т.п.
;; Языковые хуки вызывают lsp-deferred, чтобы сервер стартовал только при
;; открытии файла нужного типа, а не при запуске Emacs.
(use-package lsp-mode
  :ensure t
  :commands (lsp lsp-deferred)
  :init
  (setq lsp-keymap-prefix "C-c C-l")
  (setq lsp-keep-workspace-alive nil) ; не держать серверы после закрытия проекта
  (setq lsp-auto-guess-root t)        ; определять корень проекта автоматически
  (setq lsp-idle-delay 0.5)           ; пауза перед запросом к серверу
  (setq lsp-log-io nil)               ; не логировать весь JSON-обмен
  (setq lsp-completion-provider :capf); отдавать дополнение в company через CAPF
  (setq lsp-yaml-print-width 120)
  ;; LSP рисует разделитель breadcrumb иконкой Material Icons; она съезжает
  ;; вверх относительно текста. Отключаем иконки и оставляем обычный ">".
  (setq lsp-headerline-breadcrumb-icons-enable nil)
  :config
  (setq lsp-ui-sideline-diagnostic-max-line-length 120)
  (with-eval-after-load 'lsp-headerline
    (setq lsp-headerline-arrow nil)
    (set-face-attribute 'lsp-headerline-breadcrumb-separator-face nil :height 1.0)))

;; lsp-ui: диагностика в боковой полосе, документация у точки, peek-навигация.
(use-package lsp-ui
  :ensure t
  :after lsp-mode
  :config
  (setq lsp-ui-sideline-enable t)
  (setq lsp-ui-doc-enable t)
  (setq lsp-ui-doc-position 'at-point)
  (setq lsp-ui-doc-delay 0.5)
  (setq lsp-ui-peek-enable t)
  (setq lsp-ui-peek-always-show t)
  ;; Клавиши под общим префиксом C-c C-l (см. lsp-keymap-prefix).
  (define-key lsp-ui-mode-map (kbd "C-c C-l .") #'lsp-ui-peek-find-definitions)
  (define-key lsp-ui-mode-map (kbd "C-c C-l ?") #'lsp-ui-peek-find-references)
  (define-key lsp-ui-mode-map (kbd "C-c C-l r") #'lsp-rename)
  (define-key lsp-ui-mode-map (kbd "C-c C-l x") #'lsp-workspace-restart)
  (define-key lsp-ui-mode-map (kbd "C-c C-l w") #'lsp-ui-peek-find-workspace-symbol)
  (define-key lsp-ui-mode-map (kbd "C-c C-l i") #'lsp-ui-peek-find-implementation)
  (define-key lsp-ui-mode-map (kbd "C-c C-l d") #'lsp-describe-thing-at-point)
  (define-key lsp-ui-mode-map (kbd "C-c C-l e") #'lsp-execute-code-action)
  (define-key lsp-ui-mode-map (kbd "C-c C-l f") #'lsp-format-buffer)
  (define-key lsp-ui-mode-map (kbd "C-c C-l o") #'lsp-organize-imports)
  (define-key lsp-ui-mode-map (kbd "C-c C-l m") #'lsp-ui-imenu))

;;; ---------------------------------------------------------------------------
;;; Programming languages
;;; ---------------------------------------------------------------------------
;; Показывать текущую функцию в mode-line.
(which-function-mode 1)

;; guru-mode только предупреждает о стрелках/Home/End, но не блокирует их.
(setq guru-warn-only t)

;; Общие настройки для всех prog-mode: guru-режим и автозаполнение только
;; комментариев (код не переносится сам).
(defun my/prog-mode-defaults ()
  (when (fboundp 'guru-mode)
    (guru-mode 1))
  (set (make-local-variable 'comment-auto-fill-only-comments) t))

(add-hook 'prog-mode-hook #'my/prog-mode-defaults)

;;; C / C++
;; Стиль K&R, отступ 4, открывающая скобка блока на своей строке без сдвига.
;; subword-mode позволяет ходить по частям CamelCase, lsp-deferred стартует clangd.
(defun my/c-common-defaults ()
  (setq c-default-style "k&r"
        c-basic-offset 4)
  (c-set-offset 'substatement-open 0)
  (subword-mode 1)
  (lsp-deferred))

;; То же для tree-sitter режимов C/C++.
(defun my/c-ts-defaults ()
  (setq c-ts-mode-indent-style 'k&r)
  (subword-mode 1)
  (lsp-deferred))

(add-hook 'c-mode-common-hook #'my/c-common-defaults)
(add-hook 'c-ts-mode-hook #'my/c-ts-defaults)
(add-hook 'c++-ts-mode-hook #'my/c-ts-defaults)

;;; Go
;; go-mode + клавиши для запуска тестов/программы. Форматирование при
;; сохранении делает apheleia (gofmt), отдельный lsp-format здесь не нужен.
(use-package go-mode
  :ensure t
  :mode "\\.go\\'"
  :config
  (define-key go-mode-map (kbd "C-c a") #'go-test-current-project)
  (define-key go-mode-map (kbd "C-c m") #'go-test-current-file)
  (define-key go-mode-map (kbd "C-c .") #'go-test-current-test)
  (define-key go-mode-map (kbd "C-c b") #'go-run))

;; gotest подгружается по требованию (команды go-test-*).
(use-package gotest
  :ensure t
  :defer t)

(defun my/go-defaults ()
  (subword-mode 1)
  (lsp-deferred))

(add-hook 'go-mode-hook #'my/go-defaults)
(add-hook 'go-ts-mode-hook #'my/go-defaults)

;;; Python
;; subword для snake_case, eldoc для сигнатур, плоский imenu вместо дерева;
;; lsp-deferred запускает pyright/pylsp при первом открытии .py.
(defun my/python-defaults ()
  (subword-mode 1)
  (eldoc-mode 1)
  (setq-local imenu-create-index-function
              #'python-imenu-create-flat-index)
  (lsp-deferred))

(add-hook 'python-mode-hook #'my/python-defaults)
(add-hook 'python-ts-mode-hook #'my/python-defaults)

;;; JavaScript / JSON
;; Общие настройки для JS/JSON: subword и LSP (ts-ls/json-ls).
(defun my/js-defaults ()
  (subword-mode 1)
  (lsp-deferred))

(add-hook 'js-mode-hook #'my/js-defaults)
(add-hook 'js-ts-mode-hook #'my/js-defaults)
(add-hook 'json-ts-mode-hook #'my/js-defaults)

;;; CSS
;; rainbow-mode подсвечивает цвета (#fff, rgb(...)) прямо в исходнике.
(defun my/css-defaults ()
  (subword-mode 1)
  (rainbow-mode 1))

(add-hook 'css-mode-hook #'my/css-defaults)
(add-hook 'css-ts-mode-hook #'my/css-defaults)

;;; YAML
;; В YAML отключаем whitespace-mode: он мешает при правке отступов.
(defun my/yaml-defaults ()
  (subword-mode 1)
  (whitespace-mode 0))

(add-hook 'yaml-mode-hook #'my/yaml-defaults)
(add-hook 'yaml-ts-mode-hook #'my/yaml-defaults)

;;; Web
;; web-mode для шаблонов (HTML/PHP/Jinja/Vue/Svelte и т.п.). Отступы 2 пробела;
;; встроенное автопарирование выключено, чтобы не конфликтовать с electric-pair.
(use-package web-mode
  :ensure t
  :mode ("\\.phtml\\'"
         "\\.tpl\\.php\\'"
         "\\.tpl\\'"
         "\\.hbs\\'"
         "\\.blade\\.php\\'"
         "\\.jsp\\'"
         "\\.as[cp]x\\'"
         "\\.erb\\'"
         "\\.mustache\\'"
         "\\.njk\\'"
         "\\.jinja2?\\'"
         "\\.svelte\\'"
         "\\.vue\\'"
         "\\.html?\\'"
         "/\\(views\\|html\\|theme\\|templates\\)/.*\\.php\\'")
  :custom
  (web-mode-markup-indent-offset 2)
  (web-mode-css-indent-offset 2)
  (web-mode-code-indent-offset 2)
  (web-mode-enable-auto-pairing nil)
  :hook (web-mode . (lambda () (subword-mode 1))))

;;; XML
;; nxml-mode для XML и Maven pom.xml; XML-декларацию не вставлять автоматически,
;; завершение по </ и Meta-TAB включено.
(require 'nxml-mode)
(add-to-list 'magic-mode-alist '("<\\?xml" . nxml-mode))
(add-to-list 'auto-mode-alist '("\\.pom\\'" . nxml-mode))
(setq nxml-child-indent 4)
(setq nxml-attribute-indent 4)
(setq nxml-auto-insert-xml-declaration-flag nil)
(setq nxml-bind-meta-tab-to-complete-flag t)
(setq nxml-slash-auto-complete-flag t)
(add-hook 'nxml-mode-hook #'subword-mode)

;;; LaTeX
;; AUCTeX и cdlatex подгружаются по требованию; company-auctex добавляет
;; дополнение команд после загрузки company и auctex.
(use-package auctex
  :ensure t
  :defer t)

(use-package cdlatex
  :ensure t
  :defer t)

(use-package company-auctex
  :ensure t
  :after (company auctex)
  :config
  (company-auctex-init))

;; Автосохранение/разбор AUCTeX, без «умных» кавычек; TeX-master спрашивать.
(setq TeX-auto-save t)
(setq TeX-parse-self t)
(setq TeX-close-quote "")
(setq TeX-open-quote "")
(setq-default TeX-master nil)

;; В LaTeX: авто-заполнение, abbrev, subword и math-режим.
(defun my/latex-defaults ()
  (turn-on-auto-fill)
  (abbrev-mode 1)
  (subword-mode 1)
  (LaTeX-math-mode 1))

(add-hook 'LaTeX-mode-hook #'my/latex-defaults)

;;; Perl
;; Вместо perl-mode использовать cperl-mode; perldoc доступен из help-map (C-h P).
(add-to-list 'major-mode-remap-alist '(perl-mode . cperl-mode))
(define-key help-map "P" #'cperl-perldoc)

;; Настройки cperl: отступ 4, продолжение 8, без агрессивной electric-вставки,
;; справка без лишних вопросов; фон для массивов/хэшей не подсвечивать.
(defun my/cperl-defaults ()
  (setq cperl-indent-level 4)
  (setq cperl-continued-statement-offset 8)
  (setq cperl-font-lock t)
  (setq cperl-electric-lbrace-space t)
  (setq cperl-electric-parens nil)
  (setq cperl-electric-linefeed nil)
  (setq cperl-electric-keywords nil)
  (setq cperl-info-on-command-no-prompt t)
  (setq cperl-clobber-lisp-bindings t)
  (setq cperl-lazy-help-time 3)
  (set-face-background 'cperl-array-face nil)
  (set-face-background 'cperl-hash-face nil)
  (setq cperl-invalid-face nil)
  (subword-mode 1))

(add-hook 'cperl-mode-hook #'my/cperl-defaults)

;;; Shell
;; Файлы zsh без расширения (.zshrc и т.п.) открывать в sh-mode, а внутри
;; переключать shell на zsh, чтобы работали подсветка и отступы zsh.
(defvar my/zsh-files '("zlogin" "zlogout" "zpreztorc" "zprofile" "zshenv" "zshrc"))

(mapc (lambda (file)
        (add-to-list 'auto-mode-alist `(,(format "\\%s\\'" file) . sh-mode)))
      my/zsh-files)

(add-to-list 'auto-mode-alist '("\\.zsh\\'" . shell-script-mode))

(defun my/sh-defaults ()
  (subword-mode 1)
  (when (and buffer-file-name
             (member (file-name-nondirectory buffer-file-name) my/zsh-files))
    (sh-set-shell "zsh")))

(add-hook 'sh-mode-hook #'my/sh-defaults)
(add-hook 'bash-ts-mode-hook #'my/sh-defaults)

;;; Emacs Lisp / Lisp
;; elisp-slime-nav: M-. / M-, для перехода к определению и обратно.
(use-package elisp-slime-nav
  :ensure t
  :hook ((emacs-lisp-mode ielm-mode) . elisp-slime-nav-mode))

;; rainbow-mode по требованию (в основном для CSS/цветов в коде).
(use-package rainbow-mode
  :ensure t
  :defer t)

;; Радужные скобки в Emacs Lisp и Lisp.
(use-package rainbow-delimiters
  :ensure t
  :hook ((emacs-lisp-mode lisp-mode) . rainbow-delimiters-mode))

;; TAB в minibuffer/read-expression дополняет символ.
(define-key read-expression-map (kbd "TAB") #'completion-at-point)

;; Правки lisp-mode делаем после загрузки режима, иначе его keymap ещё не создан.
(with-eval-after-load 'lisp-mode
  ;; M-( и M-" вставляют готовую пару и оставляют курсор внутри.
  (define-key lisp-mode-shared-map (kbd "M-(")
    (lambda () (interactive) (insert "()") (backward-char)))
  (define-key lisp-mode-shared-map (kbd "M-\"")
    (lambda () (interactive) (insert "\"\"") (backward-char)))
  ;; C-c C-z — REPL (ielm), C-c C-c/C-c C-b — вычислить defun/буфер.
  (define-key emacs-lisp-mode-map (kbd "C-c C-z")
    (lambda ()
      (interactive)
      (crux-start-or-switch-to 'ielm "*ielm*")))
  (define-key emacs-lisp-mode-map (kbd "C-c C-c") #'eval-defun)
  (define-key emacs-lisp-mode-map (kbd "C-c C-b") #'eval-buffer))

;; Emacs Lisp: eldoc, подсветка цветов и короткое имя режима "EL" в mode-line.
(defun my/emacs-lisp-defaults ()
  (eldoc-mode 1)
  (rainbow-mode 1)
  (setq mode-name "EL"))

(add-hook 'emacs-lisp-mode-hook #'my/emacs-lisp-defaults)

;; Обычный Lisp: радужные скобки.
(defun my/lisp-defaults ()
  (rainbow-delimiters-mode 1))

(add-hook 'lisp-mode-hook #'my/lisp-defaults)

;;; ---------------------------------------------------------------------------
;;; AI helpers
;;; ---------------------------------------------------------------------------
;; Небольшой загрузчик .env: читает строки KEY=VALUE, пропускает пустые строки
;; и комментарии, значение не обрезает по '=' (важно для URL/токенов).
;; Секреты (OPENROUTER_API_KEY, DEEPSEEK_API_KEY) лежат в .env, а не в init.el.
(defun my/load-env-file (file-path)
  (when (file-exists-p file-path)
    (with-temp-buffer
      (insert-file-contents file-path)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (string-trim (thing-at-point 'line t))))
          (unless (or (string-empty-p line)
                      (string-prefix-p "#" line))
            (let* ((parts (split-string line "=" t))
                   (key (car parts))
                   (value (mapconcat #'identity (cdr parts) "=")))
              (setenv key value)
              (setq process-environment
                    (cons (concat key "=" value) process-environment)))))
        (forward-line 1)))))

(my/load-env-file (expand-file-name ".env" user-emacs-directory))
(my/load-env-file (expand-file-name "personal/.env" user-emacs-directory))

;; aidermacs — чат-редактор с локальной Ollama; C-c a открывает transient-меню.
(use-package aidermacs
  :ensure t
  :bind (("C-c a" . aidermacs-transient-menu))
  :custom
  (aidermacs-default-chat-mode 'architect)
  (aidermacs-default-model "ollama/deepseek-coder:6.7b")
  (aidermacs-architect-model "ollama/deepseek-coder:6.7b")
  (aidermacs-editor-model "ollama/deepseek-coder:6.7b")
  (aidermacs-exit-kills-buffer t)
  :init
  (setenv "OLLAMA_API_BASE" "http://127.0.0.1:11434"))

;; Ollama-buddy: быстрые действия с локальными моделями из minibuffer.
(use-package ollama-buddy
  :ensure t
  :bind (("C-c C-o" . ollama-buddy-menu)
         ("C-c C-O" . ollama-buddy-transient-menu-wrapper)))

;; gptel через локальный Ollama (backend с моделями qwen3:8b).
(use-package gptel
  :ensure t
  :config
  (setq gptel-model 'codellama:13b)
  (setq gptel-backend (gptel-make-ollama "Ollama"
                        :host "localhost:11434"
                        :stream t
                        :models '(qwen3:8b))))

;; При открытии COMMIT_EDITMSG автоматически подставить сообщение коммита,
;; сгенерированное внешним git-commit-message.py (Ollama на порту 13305).
;; Совет на switch-to-buffer срабатывает часто, но тело защищено проверкой имени.
(defun my/ai-git-commit-msg (&rest _)
  (setenv "OLLAMA_HOST" "http://localhost:13305")
  (when (string= (buffer-name) "COMMIT_EDITMSG")
    (goto-char (point-min))
    (insert
     (shell-command-to-string "git-commit-message.py"))))

(advice-add 'switch-to-buffer :after #'my/ai-git-commit-msg)

;; opencode.el ставится напрямую из репозитория (нет в MELPA).
(use-package opencode
  :vc (:url "https://codeberg.org/sczi/opencode.el.git" :rev :newest))

;;; ---------------------------------------------------------------------------
;;; Misc packages
;;; ---------------------------------------------------------------------------
;; Базовые библиотеки, которые требуют некоторые пакеты (dash, f, web).
(use-package dash :ensure t)
(use-package f :ensure t)
(use-package web :ensure t)

;; Локальный режим для Monitoringfile — только если каталог существует,
;; чтобы конфиг не падал на другой машине. Репозиторий лежит в Monitoring/,
;; а не в корне bb; :mode вызывает monitoringfile, который включает yaml-mode
;; и minor-mode monitoringfile-mode.
(when (file-exists-p (expand-file-name "~/projects/bb/Monitoring/monitoringfile-mode"))
  (use-package monitoringfile
    :load-path "~/projects/bb/Monitoring/monitoringfile-mode"
    :mode ("Monitoringfile.*\\'")))

;;; ---------------------------------------------------------------------------
;;; Theme
;;; ---------------------------------------------------------------------------
;; Свои темы лежат в ~/.emacs.d/themes (там же noctalia-theme.el).
(add-to-list 'custom-theme-load-path
             (expand-file-name "themes" user-emacs-directory))

(setq modus-themes-custom-auto-reload t)

(load-theme 'noctalia t)

;; Принудительная перезагрузка темы: иногда Emacs не переприменяет лица при
;; повторном load-theme, поэтому временно включаем другую тему и возвращаемся.
(defun my/reload-noctalia ()
  (interactive)
  (disable-theme 'noctalia)
  (load-theme 'lab-dark t)
  (disable-theme 'lab-dark)
  (load-theme 'noctalia t))

;; Считать «длинной» строку от 120 символов; стандартную подсветку
;; whitespace-line отключаем (лицо nil), чтобы не мешала.
(setq whitespace-line-column 120)
(custom-set-faces
 '(whitespace-line ((t nil))))

(provide 'init)
;;; init.el ends here
