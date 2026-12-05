;;; -*- coding: utf-8; lexical-binding: t; no-byte-compile: t -*-

;;; Commentary:

;; early-init.el --- Emacs 29+ pre-initialisation config
;; Code loaded before the package system and GUI is initialized.

;;; Code:

;; [[file:readme.org::*Garbage Collection & file-name-handler][Garbage Collection & file-name-handler:1]]
;;; 启动期移除 file-name-handler-alist
;; 为什么：启动期每个文件路径都要过一次 handler 匹配，129 个包与 lib/ 子模块下
;;   这是一笔固定的常数开销；置 nil 后路径解析直达文件系统。
;; 为什么这样恢复：命令行参数可能含 /ssh: 等远程路径，故在 command-line-1 期间
;;   临时恢复；emacs-startup-hook 里用 append + delete-dups 合并而非覆盖，避免丢掉
;;   启动期间由 TRAMP 新注册的 handler。
;; 参考：jamescherti/minimal-emacs.d · early-init.el
;;   「Performance: File-name-handler-alist」(L311–359)。
(defvar my--old-file-name-handler-alist
  (default-toplevel-value 'file-name-handler-alist))
(set-default-toplevel-value 'file-name-handler-alist nil)

(defun my--respect-file-handlers (fn args-left)
  "命令行参数里可能含 /ssh: 等远程路径，此阶段临时恢复 handler."
  (let ((file-name-handler-alist
         (if args-left my--old-file-name-handler-alist
           file-name-handler-alist)))
    (funcall fn args-left)))
(advice-add 'command-line-1 :around #'my--respect-file-handlers)

(defun my--restore-file-name-handler-alist ()
  "合并而非覆盖，保留启动期间由 tramp 等新增的 handler."
  (advice-remove 'command-line-1 #'my--respect-file-handlers)
  (set-default-toplevel-value
   'file-name-handler-alist
   (delete-dups (append file-name-handler-alist
                        my--old-file-name-handler-alist))))
(add-hook 'emacs-startup-hook #'my--restore-file-name-handler-alist 101)
;; Garbage Collection & file-name-handler:1 ends here

;; [[file:readme.org::*Garbage Collection & file-name-handler][Garbage Collection & file-name-handler:2]]
;;; Garbage collection
;; 为什么：启动期抬高阈值，避免边加载边回收；恢复点放在 emacs-startup-hook 且
;;   延迟 1 秒，是因为 after-init-hook 之后还有 emacs-startup-hook /
;;   window-setup-hook，过早降阈值会把启动期垃圾一次收完并触发第二次 GC。
;;   阈值取 32 MB 而非 10 MB：129 个包与 lib/ 子模块的长驻内存下，10 MB 会让
;;   日常编辑的 GC 过于频繁。
;; 参考：jamescherti/minimal-emacs.d · early-init.el「Garbage collection」
;;   (L36–77, L178–204)，32 MB 见 minimal-emacs-gc-cons-threshold (L68)。
(setq gc-cons-threshold most-positive-fixnum) ; Don't collect garbage when init
(add-hook 'emacs-startup-hook
          (lambda ()
            (if noninteractive
                (setq gc-cons-threshold (* 32 1024 1024))
              (run-with-timer
               1 nil
               (lambda ()
                 (setq gc-cons-threshold (* 32 1024 1024))
                 (message "gc-cons-threshold restored to %S"
                          gc-cons-threshold)))))
          105)
;; Garbage Collection & file-name-handler:2 ends here

;; [[file:readme.org::*load][load:1]]
;; 为什么：本配置由 Org auto-tangle 生成 .el，交互会话若优先加载 .elc，
;;   tangle 产出新源文件后会吃到过期字节码。
;; 参考：jamescherti/minimal-emacs.d · early-init.el「Load pre-early-init.el」(L123)。
(setq load-prefer-newer t)
;; load:1 ends here

;; [[file:readme.org::*native-compilation][native-compilation:1]]
;; 为什么：本机构建带 native-comp（有 eln-cache），保持 JIT 默认开启可让新装的
;;   包自动本地编译。Emacs 32.0.50 已移除 inhibit-automatic-native-compilation，
;;   设置它只会产生一个无人读取的自由变量；若需禁用后台编译应设
;;   native-comp-jit-compilation 为 nil。
;; 依据：Emacs 32.0.50 本机实测（emacs -Q --batch 检查 boundp）。
;; 参考：jamescherti/minimal-emacs.d · early-init.el
;;   「Native compilation and Byte compilation」(L206–212)。
;; native-compilation:1 ends here

;; [[file:readme.org::*启动期性能与默认值（参考 minimal-emacs.d）][启动期性能与默认值（参考 minimal-emacs.d）:1]]
;;; 双向文本与重绘
;; 为什么：中文长行不需要双向文本重排，关掉 bidi 可省去每次重绘的段落扫描；
;;   输入时跳过 fontify、不重绘非焦点窗口、保留字体缓存，都是压低敲键到显示的
;;   延迟——这是 129 个包的配置里最容易被感知的一档。
;; 参考：jamescherti/minimal-emacs.d · early-init.el
;;   「Performance: Miscellaneous options」(L255–302)；init.el
;;   「Buffer management」(L145–160)、「Scrolling」(L380–425)、「Cursor」(L412–440)。
(setq bidi-inhibit-bpa t
      inhibit-compacting-font-caches t
      redisplay-skip-fontification-on-input t
      fast-but-imprecise-scrolling t
      highlight-nonselected-windows nil)
(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right
              cursor-in-non-selected-windows nil)
;; 启动期性能与默认值（参考 minimal-emacs.d）:1 ends here

;; [[file:readme.org::*启动期性能与默认值（参考 minimal-emacs.d）][启动期性能与默认值（参考 minimal-emacs.d）:2]]
;;; 启动杂项
;; 为什么：auto-mode-case-fold 免去 auto-mode-alist 第二次大小写不敏感扫描；
;;   ffap-machine-p-known 设 reject 避免把域名当主机去探测；收窄 VC 后端去掉
;;   用不到的后端；关掉 frame 隐式重排与 X resources 读取，减少启动期无关工作。
;; 参考：jamescherti/minimal-emacs.d · early-init.el「Miscellaneous」(L220–245)、
;;   「Performance: Miscellaneous options」(L255–292)；init.el「VC」(L263–276)。
(setq auto-mode-case-fold nil
      process-adaptive-read-buffering nil
      ffap-machine-p-known 'reject
      frame-inhibit-implied-resize t
      window-resize-pixelwise nil
      inhibit-x-resources t
      vc-handled-backends '(Git SVN Hg RCS))
;; 启动期性能与默认值（参考 minimal-emacs.d）:2 ends here

;; [[file:readme.org::*启动期性能与默认值（参考 minimal-emacs.d）][启动期性能与默认值（参考 minimal-emacs.d）:3]]
;;; 安全
;; 为什么：让初始化期的下载也走证书校验，凭据只从加密的 ~/.authinfo.gpg 读取，
;;   打开不可信文件时不执行 eval: 本地变量；与 custom-file 放在 var/ 避免 token
;;   入库是同一套思路。
;; tls-checktrust 在 Emacs 32 已移除，故不设置（本机 boundp 实测）。
;; 参考：jamescherti/minimal-emacs.d · early-init.el「Security」(L494–506)、
;;   init.el「Misc」(L73–99)。
(setq gnutls-verify-error t
      gnutls-min-prime-bits 3072
      auth-sources '("~/.authinfo.gpg")
      enable-local-eval nil)
;; 启动期性能与默认值（参考 minimal-emacs.d）:3 ends here

;; [[file:readme.org::*Profile][Profile:2]]
;; Profile emacs startup
(add-hook 'emacs-startup-hook
          (lambda ()
            (message "*** Emacs loaded in %s with %d garbage collections."
                     (format "%.6f seconds"
                             (float-time
                              (time-subtract after-init-time before-init-time)))
                     gcs-done)))
;; Profile:2 ends here

;; [[file:readme.org::*Confirm before quit][Confirm before quit:1]]
(setq use-short-answers t) ;; use y/n instead of yes/no
(setq confirm-kill-emacs (lambda (prompt) (y-or-n-p-with-timeout "确认退出？" 10 "y")))
;; (setq confirm-kill-emacs 'yes-or-no-p)
;; Confirm before quit:1 ends here

;; [[file:readme.org::*Startup][Startup:1]]
;; startup
;; {{{
(setq initial-major-mode 'fundamental-mode)
(setq inhibit-startup-screen t)
(setq inhibit-startup-echo-area-message (user-login-name))
;; }}}
;; Startup:1 ends here

;; [[file:readme.org::#early-python][python:1]]
(setq python-shell-interpreter "python3")
;; python:1 ends here

;; [[file:readme.org::*Backtrace & debug: warning error][Backtrace & debug: warning error:1]]
;; debug warning and error
;; {{{
;; debug
;; 不全局开启 debug-on-error：它会把「设计上被降级」的错误也送进调试器。
;; 典型：use-package 在字节编译期插入 (load "包名" nil t) 探测，本意由
;; with-demoted-errors 兜成一条 message，但 (debug error) 处理器在
;; debug-on-error 为真时仍会打断编译。需要调试时临时开：
;;   M-x toggle-debug-on-error
(setq debug-on-error nil)
;; warning
(setq byte-compile-warnings nil)
(setq native-comp-async-report-warnings-errors nil)
;; Emacs 31+：加载缺少 lexical-binding cookie 的 .el 源码会发
;; (files missing-lexbind-cookie ...) 警告。命中的都是第三方代码
;; （elpa 包 / lib submodule），改它们的源码既会被更新覆盖、也会改变其绑定语义，
;; 所以按类型前缀忽略这一类警告（warning-suppress-log-types = 完全忽略）。
;; 注意：这两个变量由 warnings.el 定义，early-init 阶段未必已加载，
;; 所以仍然 require + 用 with-demoted-errors 兜住，避免中断启动。
(with-demoted-errors "warning-suppress config: %S"
  (require 'warnings)
  (add-to-list 'warning-suppress-log-types '(files missing-lexbind-cookie))
  ;; 为什么：第三方包常见「缺 lexical-binding cookie」「defvaralias」等良性警告，
  ;;   用 add-to-list 而非 setq 是为了不覆盖别处已注册的类型。
  ;; 参考：jamescherti/minimal-emacs.d · early-init.el「Miscellaneous」(L232–245)。
  (dolist (type '((defvaralias) (lexical-binding)))
    (add-to-list 'warning-suppress-types type))
  (add-to-list 'warning-inhibit-types '(files missing-lexbind-cookie))
  (setq ad-redefinition-action 'accept))
;; error
;; }}}
;; Backtrace & debug: warning error:1 ends here

;; [[file:readme.org::*custom-file][custom-file:1]]
;; custome-file
;; {{{
;; 指向 git 忽略的 var/ 目录：Customize UI 的改动只留本地，不再把
;; 凭证类内容（如带 token 的 feed URL）写进被版本控制的文件。
(setq custom-file (expand-file-name "var/custom.el" user-emacs-directory))
(unless (file-exists-p custom-file)
  (make-directory (file-name-directory custom-file) t)
  (write-region "" nil custom-file))
(when (file-exists-p custom-file)
  (load custom-file))
;; }}}
;; custom-file:1 ends here

;; [[file:readme.org::*encoding and locale][encoding and locale:1]]
;; encoding: prefer UTF-8 everywhere
;; {{{
;; [hick/emacs-chinese: Emacs 相关中文问题以及解决方案](https://github.com/hick/emacs-chinese)
(set-charset-priority 'unicode)
(set-language-environment "UTF-8") ;; System default coding
(prefer-coding-system 'utf-8) ;; prefer
(set-buffer-file-coding-system 'utf-8-unix) ;;
(set-charset-priority 'unicode) ;;
(set-clipboard-coding-system 'utf-8) ;; clipboard
(set-default-coding-systems 'utf-8) ;; buffer/file: 打开文件时的默认编码
(set-file-name-coding-system 'utf-8-unix) ;; unix/linux/macos
(set-keyboard-coding-system 'utf-8-unix) ;; keyboard
(set-next-selection-coding-system 'utf-8-unix) ;; selection
(set-selection-coding-system 'utf-8) ;; selection
(set-terminal-coding-system 'utf-8-unix) ;; terminal
(setq coding-system-for-read 'utf-8) ;;
(setq-default buffer-file-coding-system 'utf-8) ;;
(setq locale-coding-system 'utf-8) ;; local

(setq process-coding-system-alist
      (cons '("zsh" . (utf-8 . utf-8)) process-coding-system-alist))

(setq process-coding-system-alist
      (cons '("bash" . (utf-8 . utf-8)) process-coding-system-alist))

(setq process-coding-system-alist
      (cons '("git" . (utf-8 . utf-8)) process-coding-system-alist))

(setq process-coding-system-alist
      (cons '("grep" . (utf-8 . utf-8)) process-coding-system-alist))

(setq process-coding-system-alist
      (cons '("diff" . (utf-8 . utf-8)) process-coding-system-alist))

;; }}}

;; locale
;; {{{
(setenv "LANG" "zh_CN.UTF-8")
;; (setq system-time-locale "C")
;; }}}
;; encoding and locale:1 ends here

;; [[file:readme.org::*Version Control & symlink][Version Control & symlink:1]]
(setq vc-follow-symlinks t)
;; Version Control & symlink:1 ends here

;; [[file:readme.org::*remap Physical keys][remap Physical keys:1]]
;; keymap
;; {{{
;; bind: 全局按键/快捷键 (Global key bindings)
(setq echo-keystrokes 0.01)
(setq mac-command-modifier       'super   ;; s: super(Command/Win)
      mac-control-modifier       'control ;; C: Ctrl
      mac-option-modifier        'meta    ;; M: Meta (Option/Alt)
      mac-right-command-modifier 'hyper   ;; H: hyper (reachable for thumb)
      mac-right-option-modifier  'none    ;; Leave Option to macOS
      mac-right-control-modifier 'control ;; C: Ctrl
      ;; mac-function-modifier            ;; Function Key
      ;;                                  ;; A: Alt (redundant and not used)
      ;;                                  ;; H: Hyper
      ;;                                  ;; S: Shift
      )

;; }}}
;; remap Physical keys:1 ends here

;; [[file:readme.org::*basic keybinding][basic keybinding:1]]
;; basic keybinding
;; {{{
(keymap-global-set "s-a" #'mark-whole-buffer)
(keymap-global-set "s-c" #'kill-ring-save)          ;; M-w     copy       复制
;; clipboard-kill-ring-save
(keymap-global-set "s-q" #'save-buffers-kill-emacs) ;;         copy       复制
(keymap-global-set "s-v" #'yank)                    ;; C-y     paste/yank 粘贴
(keymap-global-set "s-w" #'delete-frame)            ;;
(keymap-global-set "s-s" #'save-buffer)             ;; C-x C-s save       保存
(keymap-global-set "s-x" #'kill-region)             ;; C-w     cut        剪切
;; clipboard-kill-region
(keymap-global-set "s-z" #'undo)                    ;; C-_     undo       撤销
(keymap-global-set "s-Z" #'undo-redo)               ;; C-M-_   undo-redo  重做
;;
(keymap-global-set     "S-s-<return>" #'toggle-frame-maximized)
(keymap-global-set     "C-s-f"        #'toggle-frame-fullscreen) ;; macOS
;;
(keymap-global-set "C-<backspace>" '(lambda ()
                                      (interactive)
                                      (kill-line 0)
                                      (indent-according-to-mode)))
;;
(keymap-set global-map "H-q"          #'restart-emacs)
(keymap-global-set     "H-x"          #'execute-extended-command)

;; check-parens
(keymap-global-set "H-M-c" #'check-parens) ; <escape> H-c
;; }}}
;; basic keybinding:1 ends here

;; [[file:readme.org::*universal-argument][universal-argument:1]]
(keymap-global-set "H-a" #'set-mark-command)
(keymap-global-set "H-u" #'universal-argument)
;; universal-argument:1 ends here

;; [[file:readme.org::*mouse][mouse:1]]
(context-menu-mode 1)       ;; 鼠标右键菜单
(setq context-menu-functions
      '(context-menu-ffap
        occur-context-menu
        context-menu-region
        context-menu-undo
        context-menu-minor
        context-menu-local
        ))
(setq use-dialog-box nil)   ;; 鼠标点击不触发弹窗
;; mouse:1 ends here

;; [[file:readme.org::*open file][open file:1]]
;; 快速打开文件
;; {{{
(defun my/open-init-file () ;; Emacs init
  (interactive)
  (find-file-other-window user-init-file)
  (delete-other-windows))

(keymap-global-set "C-c E" #'my/open-init-file)

(defun my/open-init-org () ;; Emacs init
  (interactive)
  (find-file-other-window
   (if (file-exists-p "init.org")
       (expand-file-name "init.org" (concat user-emacs-directory))
     (expand-file-name "README.org" (concat user-emacs-directory))))
  (delete-other-windows))

(keymap-global-set "C-c H-e" #'my/open-init-org)

(defun my/open-package-config-org () ;; Emacs third-party Packages
  (interactive)
  (find-file-other-window
   (expand-file-name "package.org" (concat user-emacs-directory)))
  (delete-other-windows))

(keymap-global-set "C-c H-p" #'my/open-package-config-org)

;; (defun open-goku-file()      ;; Emacs early-init
;;   (interactive)
;;   (find-file "~/.config/karabiner.edn")
;;   (find-file "~/.config/goku/karabiner.edn")
;; )

(defun my/find-shell-init-file ()
  "Edit the shell init file (bashrc/zshrc) in another window."
  (interactive)
  (let* ((shell (car (reverse (split-string (getenv "SHELL") "/"))))
         (shell-init-file
          (cond
           ((string-equal "zsh" shell)
            ".zshrc")
           ((string-equal "bash" shell)
            ".bashrc")
           (t
            (error "Unknown shell")))))
    (find-file-other-window (expand-file-name shell-init-file (getenv "HOME"))))
  (delete-other-windows))
;; }}}
;; open file:1 ends here

;; [[file:readme.org::#early-frame][frame:2]]
;; UI
;; {{{
;; (push '(fullscreen . maximized) default-frame-alist)
(setq default-frame-alist
      '(
        (height . 46)
        (width . 97)
        (left . 700)
        (top . 20)
        (alpha . (95 .90))
        (vertical-scroll-bars . nil)
        ;; (horizontal-scroll-bars . nil)
        (tool-bar-lines . 0)
        ))
(push '(tool-bar-mode . nil) default-frame-alist)
(setq inhibit-splash-screen t)        ;; 禁用欢迎界面
(set-fringe-mode 10)        ;;
(global-visual-line-mode 1) ;;
(setq visible-bell t)       ;; 关闭提示声音
;; }}}
;; frame:2 ends here

;; [[file:readme.org::*user name & email][user name & email:1]]
;; user name & email
;; {{{
(setq user-full-name "suliveevil")
(setq user-mail-address "suliveevil@qq.com")
;; user-domain          ""
;; user-organisation    ""
;; user-gpg-encrypt-key ""
;; }}}
;; user name & email:1 ends here

;; [[file:readme.org::*package & package mirror][package & package mirror:1]]
;; package: package-enable-at-startup is before init but after early-init
;; {{{
(setq package-enable-at-startup nil) ;; don't enable at startup, pair with (package-initialize)
;; }}}

;; package
;; {{{
(setq package-archives
      '(
        ("elpa"                . "https://elpa.gnu.org/packages/")
        ("melpa"               . "https://melpa.org/packages/")
        ;; ("elpa-devel"          . "https://elpa.gnu.org/devel/")
        ;; ("jcs-elpa"            . "https://jcs-emacs.github.io/jcs-elpa/packages/")
        ;; ("gnu"                 . "http://elpa.gnu.org/packages/")
        ;; ("gnu-devel"           . "https://elpa.gnu.org/devel/")
        ;; ("gnu-tsinghua"        . "http://mirrors.tuna.tsinghua.edu.cn/elpa/gnu/")
        ;; ("gnu-ustc"            . "http://mirrors.ustc.edu.cn/elpa/gnu/")
        ;; ("melpa-stable"        . "https://stable.melpa.org/packages/")
        ;; ("melpa-tsinghua"      . "http://mirrors.tuna.tsinghua.edu.cn/elpa/melpa/")
        ;; ("melpa-ustc"          . "http://mirrors.ustc.edu.cn/elpa/melpa/")
        ("nongnu"              . "https://elpa.nongnu.org/nongnu/")
        ;; ("nongnu-devel"        . "https://elpa.nongnu.org/devel/")
        ;; ("nongnu-ustc"         . "http://mirrors.ustc.edu.cn/elpa/nongnu/")
        ))

;; 为什么：安装时优先 GNU/NonGNU 稳定源，减少装到 MELPA 快照的不稳定版本；
;;   保留原有的 "elpa" key 是为了不影响 package-pinned-packages 之类的引用。
;; 参考：jamescherti/minimal-emacs.d · early-init.el「Package」(L508–536)。
(setq package-archive-priorities
      '(("elpa"   . 99)
        ("nongnu" . 80)
        ("melpa"  . 70)))
;; (setq package-archive-priorities
;; '(
;;         ("elpa"                       . 22)
;;         ("nongnu"                     . 21)
;;         ("gnu"                        . 17)
;;         ("gnu-devel"                  . 18)
;;         ("gnu-tsinghua"               . 50)
;;         ("gnu-ustc"                   . 49)
;;         ("melpa"                      . 51)
;;         ("melpa-stable"               . 14)
;;         ("melpa-tsinghua"             . 48)
;;         ("melpa-ustc"                 . 47)
;;         ("nongnu"                     . 10)
;;         ("nongnu-devel"               . 11)
;;         ("nongnu-ustc"                . 46)
;;         ("jcs-elpa"                   . 7)
;;   )
;; )
;; }}}
;; package & package mirror:1 ends here

;; [[file:readme.org::*package load-path][package load-path:1]]
;; package: add other source packages to load path
;; {{{
(require 'cl-lib)
(defun add-subdirs-to-load-path (search-dir)
  (interactive)
  (let* ((dir (file-name-as-directory search-dir)))
    (dolist (subdir
             ;; 过滤出不必要的目录，提升 Emacs 启动速度
             (cl-remove-if
              #'(lambda (subdir)
                  (or
                   ;; 不是目录的文件都移除
                   (not (file-directory-p (concat dir subdir)))
                   ;; 父目录、 语言相关和版本控制目录都移除
                   (member subdir '("." ".."
                                    "dist" "node_modules" "__pycache__"
                                    "RCS" "CVS" "rcs" "cvs" ".git" ".github"))))
              (directory-files dir)))
      (let ((subdir-path (concat dir (file-name-as-directory subdir))))
        ;; 目录下有 .el .so .dll 文件的路径才添加到 `load-path' 中，提升 Emacs 启动速度
        (when (cl-some #'(lambda (subdir-file)
                           (and (file-regular-p (concat subdir-path subdir-file))
                                ;; .so .dll 文件指非 Elisp 语言编写的 Emacs 动态库
                                (member (file-name-extension subdir-file) '("el" "so" "dll"))))
                       (directory-files subdir-path))

          ;; 注意：`add-to-list' 函数的第三个参数必须为 t ，表示加到列表末尾
          ;; 这样 Emacs 会从父目录到子目录的顺序搜索 Elisp 插件，顺序反过来会导致 Emacs 无法正常启动
          (add-to-list 'load-path subdir-path t))

        ;; 继续递归搜索子目录
        (add-subdirs-to-load-path subdir-path)))))

(add-subdirs-to-load-path (expand-file-name "lib" user-emacs-directory))
;; }}}
;; package load-path:1 ends here

;; [[file:readme.org::#early-file-end][File End:1]]
;;; early-init.el ends here
;; File End:1 ends here
