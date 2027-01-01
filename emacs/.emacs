;;; -*- lexical-binding: t; -*-
;;------------------------------------------------------------------------------
;;;; Custom 配置（仓库外文件，避免污染 git 历史）
;;------------------------------------------------------------------------------
;; 必须尽早设置并加载：后面的 use-package `:vc' 等可能在加载过程中触发
;; Custom 保存变量，若此时 custom-file 仍是默认值，会写入 ~/.emacs
;;（指向本仓库），把自动生成的配置污染进 git。
(setq custom-file "~/.emacs.d/custom.el")
(load custom-file 'noerror)

;; 当前 .emacs 所在目录：用于加载随配置分发的本地插件（plugins/）
(defconst my/config-dir
  (file-name-directory
   (file-truename (or load-file-name buffer-file-name
                      (expand-file-name ".emacs" "~"))))
  "本配置文件所在目录。")

;;------------------------------------------------------------------------------
;;;; 启动优化
;;------------------------------------------------------------------------------

;; 启动期间使用较高的 GC 阈值，减少初始化过程中的频繁 GC；
;; 初始化结束后由后面的 gcmh 接管日常 GC 策略。
(setq gc-cons-threshold (* 128 1024 1024))

;; 尽早关闭启动画面/工具栏/菜单栏，避免启动时的闪烁和重排。
(setq inhibit-splash-screen t)
(when (fboundp 'menu-bar-mode)
  (menu-bar-mode -1))
(when (fboundp 'tool-bar-mode)
  (tool-bar-mode -1))

;;------------------------------------------------------------------------------
;;;; 常用快捷键
;;------------------------------------------------------------------------------

;; | 快捷键/函数                        | 功能说明                                    |
;; | ---------------                    | --------------------                        |
;; | C-M f                              | 跳到表达式/括号的结尾                       |
;; | C-M b                              | 跳到表达式/括号的开头                       |
;; | C-h k HotKey                       | 查看按键 -> 命令映射                        |
;; | C-h w  Command                     | 查看命令 -> 按键映射                        |
;; | C-x RET r [gbk/utf-8/...]          | 文件编码转换                                |
;; | M-<                                | 跳到文件开头                                |
;; | M->                                | 跳到文件末尾                                |
;; | M-s 方向键                         | 跳到其他窗口                                |
;; | M-g g                              | 跳转到指定行                                |
;; | M-=                                | 查看选中的区域内的行数,单词数,字符数        |
;; | M-x customize-themes               | 更换主题配色                                |
;; | M-x package-list-packages RET Ux   | 全量更新 melpa 包                           |
;; | M-x package-upgrade                | 选择可以更新的单个包(推荐)                  |
;; | set-frame-font                     | 设置字体                                    |
;; | M-x project-switch-project/C-x p p | 打开最近的项目                              |
;; | C-u 10 C-x TAB                     | 整体右移 10 个字符,要先选中文本区域         |
;; | C-u -2 C-x TAB                     | 整体左移 2 个字符,要先选中文本区域          |
;; | C-x TAB [left/right]               | 向左/右移动一个字符位置,要先选中文本区域    |
;; | C-x SPC                            | 选中矩形                                    |
;; | C-x r r                            | 复制矩形区域到寄存器,要先选中文本区域       |
;; | C-x r k                            | 剪切矩形块,要先选中文本区域                 |
;; | C-x r y                            | 粘贴矩形块,要先选中文本区域                 |
;; | C-x r o                            | 插入矩形块,要先选中文本区域                 |
;; | C-x r c                            | 清除矩形块(使其变成空白),要先选中文本区域   |
;; | C-x r t                            | 在选定区域所有列前插入字符,要先选中文本区域 |
;; | C-spc C-spc                        | 设置一个 mark, 第二次是为了去掉高亮         |
;; | C-u C-spc                          | 回到上一个 makr 的位置                      |
;; | M-s .                              | isearch-forward-symbol 开始搜索当前符号     |
;; | C-s/C-r                            | isearch-forward/backward 向后查找/向前查找  |
;; | M-x tabify/untabify                | 将选中区域空格转换为Tab/Tab转换为空格       |
;; | C-u 0 C-k                          | 删除行首到光标的所有字符                    |

;; 项目内进行全局搜索替换
;; 1. 执行 deadgrep 进行搜索，搜索结果都展示在 deadgrep buffer
;; 2. 执行 deadgrep-edit-mode, 使得可以编辑 deadgrep buffer
;; 3. 执行 query-replace 对 deadgrep 内文本进行替换，? 查看快捷键

;; replace-string       纯文本替换
;; replace-regexp       正则快速替换
;; query-replace        交互式逐个确认替换（字符串）
;; query-replace-regexp 交互式逐个确认替换（正则）

;; 筛选/过滤文件中的指定行
;; keep-lines/flush-lines

;; Dired Mode
;; C-x d 进入Dired Mode
;; q 退出Dired Mode
;; + 创建目录
;; g 刷新目录
;; D 删除目录
;; C 拷贝
;; R 重命名
;; d 标记删除
;; u 取消标记
;; x 执行所有的标记

;; 使用 gdb-mode 进行调试
;; step1: gdb
;; step2: gdb-many-windows

;; interactive 函数绑定了快捷键如何传递参数
;; 先按 C-u，然后输入参数，最后再按快捷键

;; MacOS, 使用 iTerm2 终端，修改 Profiles-> Keys-> left option key 映射到 ESC+

;;------------------------------------------------------------------------------
;;;; 此配置的外部程序依赖
;;------------------------------------------------------------------------------

;; apt install clang clangd
;; npm install -g pyright  dont use pip3 install pyright, it's not a good choose
;; for update pyright: npm update -g pyright

;; 安装 Golang LSP Server
;; go env -w GOPROXY=https://goproxy.cn,direct # 可选
;; go install golang.org/x/tools/gopls@latest
;; PATH=$PATH:$(go env GOPATH)/bin # 添加到 .bashrc

;; 安装 Typescript LSP Server
;; npm install -g typescript-language-server typescript

;; 安装 Rust LSP Server
;; rustup component add rust-analyzer

;; opam install merlin
;; opam user-setup install
;; 查看 ocamlmerlin path: whereis ocamlmerlin

;; 安装 racket Language Server
;; raco pkg install racket-langserver

;; 安装 Swift LSP Server
;; yay -S swift-bin  (官方 toolchain 二进制 + Arch 兼容补丁)
;; 注意: swift.org 官方 tarball 在 Arch 上缺 libxml2.so.2/libncurses.so.6,
;;       需依赖 AUR 的 libxml2-legacy 并用 patchelf 改 soname, 直接解压跑不起来

;;------------------------------------------------------------------------------
;;;; 包管理配置
;;------------------------------------------------------------------------------

(require 'package)

;; USTC / 清华源目前对本机返回 403(镜像站防火墙拒绝下载 archive-contents), 因此
;; 这里配置多个国内镜像: 启动时直接使用 ~/.emacs.d/elpa-mirror 中缓存的镜像,
;; 不发网络请求; 缓存不存在时先用列表第一个镜像。
;; 手动换源/自动探测: M-x my/elpa-switch-mirror
;; 官方源 安装 Emacs 的机器在外网时使用: (setq my/elpa-use-official t)
(defvar my/elpa-official-archives
  '(("gnu"          . "https://elpa.gnu.org/packages/")
    ("melpa"        . "https://melpa.org/packages/")
    ("melpa-stable" . "https://stable.melpa.org/packages/")
    ("nongnu"       . "https://elpa.nongnu.org/nongnu/"))
  "官方源列表。")

(defvar my/elpa-use-official nil
  "非 nil 时使用官方源 `my/elpa-official-archives', 不再探测国内镜像。")

;; CI 环境没有国内镜像缓存，强制使用官方 ELPA 源
(when (getenv "MY_EMACS_CI")
  (setq my/elpa-use-official t))

(defvar my/elpa-mirrors
  '("https://mirrors.bfsu.edu.cn/elpa/"         ; 北外, 全量, 快
    "https://mirror.sjtu.edu.cn/emacs-elpa/"    ; 上交, 全量, 快
    "https://mirrors.cloud.tencent.com/elpa/"   ; 腾讯云, 快但索引偏旧
    "https://mirrors.zju.edu.cn/elpa/"          ; 浙大, 全量但略慢
    "https://mirrors.ustc.edu.cn/elpa/"         ; 中科大(当前 403, 恢复后自动可用)
    "https://mirrors.tuna.tsinghua.edu.cn/elpa/") ; 清华(当前 403, 同上)
  "ELPA 镜像列表, 按优先级从高到低排列。")

(defvar my/elpa-mirror-cache-file
  (expand-file-name "elpa-mirror" user-emacs-directory)
  "缓存当前使用的 ELPA 镜像。")

(defun my/elpa-mirror-alive-p (mirror)
  "MIRROR 能取到 archive-contents 时返回非 nil (只发 HEAD, 不下载内容)。"
  (condition-case nil
      (let ((url-request-method "HEAD")
            (url-show-status nil)
            (url-automatic-caching nil))
        (with-current-buffer (url-retrieve-synchronously
                              (concat mirror "gnu/archive-contents") t t 3)
          (prog1 (eq (bound-and-true-p url-http-response-status) 200)
            (kill-buffer))))
    (error nil)))

(defun my/elpa-set-archives (mirror)
  "把 `package-archives' 全部指向 MIRROR。"
  (setq package-archives
        `(("gnu"    . ,(concat mirror "gnu/"))
          ("melpa"  . ,(concat mirror "melpa/"))
          ("nongnu" . ,(concat mirror "nongnu/")))))

(defun my/elpa-read-cached-mirror ()
  "读取缓存的镜像 URL; 无缓存时返回 nil。"
  (when (file-readable-p my/elpa-mirror-cache-file)
    (with-temp-buffer
      (insert-file-contents my/elpa-mirror-cache-file)
      (string-trim (buffer-string)))))

(defun my/elpa-probe-mirror ()
  "按优先级探测可用镜像, 返回第一个可用镜像 URL; 全部不可用返回 nil。"
  (catch 'found
    (dolist (m my/elpa-mirrors)
      (when (my/elpa-mirror-alive-p m)
        (throw 'found m)))))

(defun my/elpa-select-mirror ()
  "确定 `package-archives': 官方源或缓存镜像。启动时不发网络请求。"
  (if my/elpa-use-official
      (prog1 "官方源"
        (setq package-archives my/elpa-official-archives))
    (let* ((cached (my/elpa-read-cached-mirror))
           (mirror (if (member cached my/elpa-mirrors)
                       cached
                     (car my/elpa-mirrors))))
      (unless (equal mirror cached)
        (with-temp-file my/elpa-mirror-cache-file (insert mirror)))
      (my/elpa-set-archives mirror)
      mirror)))

(defun my/elpa-switch-mirror ()
  "手动选择 ELPA 源(含官方源/自动探测)并刷新包索引。"
  (interactive)
  (let* ((official "官方源")
         (auto "自动探测")
         (choice (completing-read "ELPA 源: "
                                  (append (list auto official) my/elpa-mirrors)
                                  nil t))
         (selected choice))
    (cond
     ((equal choice official)
      (setq my/elpa-use-official t)
      (setq package-archives my/elpa-official-archives))
     ((equal choice auto)
      (setq my/elpa-use-official nil)
      (let ((mirror (my/elpa-probe-mirror)))
        (unless mirror
          (user-error "没有可用的 ELPA 镜像"))
        (setq selected mirror)
        (with-temp-file my/elpa-mirror-cache-file (insert mirror))
        (my/elpa-set-archives mirror)))
     (t
      (setq my/elpa-use-official nil)
      (with-temp-file my/elpa-mirror-cache-file (insert choice))
      (my/elpa-set-archives choice)))
    (setq package-archive-contents nil)
    (package-refresh-contents)
    (message "ELPA 源: %s" selected)))

(message "ELPA 源: %s" (my/elpa-select-mirror))


(setq package-check-signature nil) ;;个别时候会出现签名校验失败
(unless (bound-and-true-p package--initialized)
  (package-initialize)) ;; 刷新软件源索引
(unless package-archive-contents
  (package-refresh-contents))
(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))
;; Emacs 29/30 仅 autoload use-package-core 时不会加载 use-package-ensure，
;; 导致 use-package-always-ensure 在前几个 use-package 表单上失效；显式 require 一次
(require 'use-package)
;; 自动安装系统没有的 package
(setq use-package-always-ensure t)

;; 随仓库分发的非 ELPA 插件（放在 package-initialize 之后，确保优先于 ELPA 旧副本）
(dolist (dir '("plugins/llvm-mode" "plugins/breadcrumb" "plugins/ai-explain"))
  (add-to-list 'load-path (expand-file-name dir my/config-dir)))

;;------------------------------------------------------------------------------
;;;; 全局配置
;;------------------------------------------------------------------------------

;; 设置默认字体大小 1 = 1/10 pt，GUI 用 JetBrains Mono，中文回退思源黑体
(defconst my/gui-default-font-height 230)
(if (display-graphic-p)
    (progn
      (set-face-attribute 'default nil :family "JetBrains Mono" :height my/gui-default-font-height) ;; GUI
      ;; JetBrains Mono 不含 CJK，中文及中文标点回退到思源黑体
      (set-fontset-font t 'han (font-spec :family "Source Han Sans CN"))
      (set-fontset-font t 'cjk-misc (font-spec :family "Source Han Sans CN")))
  (set-face-attribute 'default nil :height 130))  ;; 终端

;; 类似大多数 GUI 软件的缩放：Ctrl+= / Ctrl++ 放大，Ctrl+- 缩小，Ctrl+0 恢复默认
;; 注意：C-0 原本绑定 digit-argument，这里覆盖掉了
(defun my/gui-font-scale (delta)
  "将 GUI 默认字体高度按 DELTA 步长调整（1/10 pt）；终端下退回 `text-scale-increase'。"
  (if (display-graphic-p)
      (let ((height (+ (face-attribute 'default :height) (* delta 10))))
        (set-face-attribute 'default nil :height (max 80 (min 600 height))))
    (text-scale-increase delta)))

(defun my/gui-font-zoom-in ()
  "放大 GUI 字体。"
  (interactive)
  (my/gui-font-scale 1))

(defun my/gui-font-zoom-out ()
  "缩小 GUI 字体。"
  (interactive)
  (my/gui-font-scale -1))

(defun my/gui-font-zoom-reset ()
  "恢复 GUI 默认字体高度。"
  (interactive)
  (if (display-graphic-p)
      (set-face-attribute 'default nil :height my/gui-default-font-height)
    (text-scale-set 0)))

(global-set-key (kbd "C-=") #'my/gui-font-zoom-in)
(global-set-key (kbd "C-+") #'my/gui-font-zoom-in)
(global-set-key (kbd "C--") #'my/gui-font-zoom-out)
(global-set-key (kbd "C-0") #'my/gui-font-zoom-reset)

;; 关闭提示音/响铃（包括可见铃和终端铃）
(setq ring-bell-function 'ignore)

;; 开启鼠标模式
;; (xterm-mouse-mode 1)
;; 设置光标颜色
(set-cursor-color "white")
;; 选中即复制功能
(setq select-enable-primary t)
;; 状态栏显示列数
(column-number-mode 1)
;; 补全匹配不区分大小写
(setq completion-ignore-case t)
;; 将yes/no 作为确认改成 y/n
(setq use-short-answers t)
;; 关闭备份文件功能
(setq make-backup-files nil)
;; 自动保存保留（崩溃后可恢复）；#file# 文件统一放到系统临时目录，避免污染工作目录
(setq auto-save-default t)
(let ((autosave-dir (expand-file-name "emacs-autosave/" temporary-file-directory)))
  (setq auto-save-file-name-transforms
        `((".*" ,autosave-dir t)))
  (make-directory autosave-dir t))
;; 关闭锁文件(.#xxx -> user@host.pid): 遗留的悬空符号链接会被 ruff 等工具当成源文件报错
(setq create-lockfiles nil)
;; 设置 tab 宽度
(setq-default tab-width 4)
;; 设置将 tab 替换为空格
(setq-default indent-tabs-mode nil)
;; 设置 c 语言缩进
(setq c-basic-offset 4)
;; 设置 C 语言注释格式为 // 而不是 /* */
(add-hook 'c-mode-hook (lambda () (c-toggle-comment-style -1)))
;; 显示行尾空格
(dolist (hook (list 'prog-mode-hook 'markdown-mode-hook))
  (add-hook hook (lambda () (setq show-trailing-whitespace t))))
;; 高亮当前行
(global-hl-line-mode 1)
(set-face-background 'hl-line "#3C3D3B")
;; 括号补全
(electric-pair-mode t)
;; 字符编码优先级设置，优先选择的编码类型
(prefer-coding-system 'utf-8-unix)
;; 向上/向下翻半页
(autoload 'View-scroll-half-page-forward "view")
(autoload 'View-scroll-half-page-backward "view")
(global-set-key (kbd "C-v") 'View-scroll-half-page-forward)
(global-set-key (kbd "M-v") 'View-scroll-half-page-backward)
;; 解决粘贴中文出现乱码的问题
(set-clipboard-coding-system 'utf-8)
;; 终端中文乱码
(set-terminal-coding-system 'utf-8)
(modify-coding-system-alist 'process "*" 'utf-8)
(setq default-process-coding-system '(utf-8 . utf-8))
;; kill current buffer without verify
(global-set-key (kbd "C-x k") 'kill-current-buffer)
;; 去掉行尾的续行符号
(set-display-table-slot standard-display-table 'wrap ?\ )

;; 设置滚动边距
(setq scroll-margin 4)
;; 设置保守滚动
(setq scroll-conservatively 100)
;; 行号展示，26以下可以使用 linum 插件
(global-display-line-numbers-mode)
;; Emacs 29/30 已知 bug：行号渲染优化与 buffer overlay 冲突导致行错乱
(setq display-line-numbers-major-tick 0
      display-line-numbers-minor-tick 0)

;; GUI 下像素级平滑滚动（Emacs 29+）
(when (fboundp 'pixel-scroll-precision-mode)
  (pixel-scroll-precision-mode 1))

;;------------------------------------------------------------------------------
;;;; Emacs 优化插件
;;------------------------------------------------------------------------------

;; 统计各个插件的启动消耗时间(需要时用 EMACS_BENCHMARK=1 启动)
(use-package benchmark-init
  :if (getenv "EMACS_BENCHMARK")
  :demand t
  :config (benchmark-init/activate)
  :hook (after-init . benchmark-init/deactivate))

;; 防止超长行卡死 emacs
(use-package so-long
  :config (global-so-long-mode 1))

;; Emacs 内部打开的文件如果被外部修改，可以自动更新对应的 buffer
(use-package autorevert
  :hook (after-init . global-auto-revert-mode))

(use-package exec-path-from-shell
  :config
  (when (memq window-system '(mac ns x))
    (exec-path-from-shell-initialize))
  (when (daemonp)
    (exec-path-from-shell-initialize)))

;; 保存最近打开的文件
(use-package recentf
  :config
  (setq recentf-max-menu-items 50
        recentf-max-saved-items 50)
  :hook (after-init . recentf-mode))

;; 选中文本后直接输入可删除选中文本并输入，省去删除被选中文本的操作
(use-package delsel
  :hook (after-init . delete-selection-mode))

;; 记录上次打开文件时 cursor 停留的位置
(use-package saveplace
  :hook (after-init . save-place-mode))

;; 查看和管理 minor-mode
(use-package manage-minor-mode
  :commands (manage-minor-mode))

;; 文件保存时删除编辑过的行的行尾空格
(use-package ws-butler
  :hook (prog-mode . ws-butler-mode))

;;------------------------------------------------------------------------------
;;;; 编程语言插件
;;------------------------------------------------------------------------------

(use-package cmake-mode
  :defer t)

(use-package go-mode
  :defer t
  :config
  (add-hook 'go-mode-hook (lambda() (setq tab-width 4))))

(use-package rust-mode
  :defer t)

(use-package swift-mode
  :defer t
  :config
  (add-hook 'swift-mode-hook (lambda () (setq tab-width 4))))

(use-package lua-mode
  :defer t)

(use-package llvm-mode
  :ensure nil
  :mode ("\\.ll\\'" . llvm-mode))

(use-package tablegen-mode
  :ensure nil
  :mode ("\\.td\\'" . tablegen-mode))

(use-package llvm-mir-mode
  :ensure nil
  :mode ("\\.mir\\'" . llvm-mir-mode))

(use-package racket-mode
  :defer t)

(use-package markdown-mode
  :defer t
  :config
  (setq markdown-fontify-code-blocks-natively t)  ;; 语法高亮
  ;; markdown-preview 默认调用的 `markdown' 是 Discount。Discount 默认不启用 GFM
  ;; 围栏代码块（```），会把整段渲染成段落里的行内 <code>，浏览器再折叠空白，
  ;; 树状图就挤成一行。优先选支持 GFM 的渲染器，退而给 Discount 打开 fencedcode。
  (setq markdown-command
        (cond
         ((executable-find "pandoc") '("pandoc" "-f" "gfm" "-t" "html"))
         ((executable-find "cmark-gfm")
          '("cmark-gfm" "-e" "table" "-e" "strikethrough" "-e" "autolink"
            "-e" "tagfilter" "-e" "tasklist"))
         ((executable-find "markdown") '("markdown" "-f" "+fencedcode"))
         (t "markdown")))
  (add-to-list 'auto-mode-alist '("\\.markdown\\'" . markdown-mode))
  (add-to-list 'auto-mode-alist '("\\.md\\'"       . markdown-mode)))

;; 阅读时渲染 Markdown，光标移到哪个元素就跟出该元素的源码 https://github.com/Thysrael/markdown-ts-appear
;; 依赖：Emacs 31+ 的 markdown-ts-mode + tree-sitter 的 markdown / markdown-inline 语法
;; 语法已用 M-x treesit-install-language-grammar 装到 ~/.emacs.d/tree-sitter/
;; 仅作用于 markdown-ts-mode；当前 .md 默认仍是 markdown-mode，用 C-c m d 切换过去体验
;; 想默认用渲染模式：把上面两条 auto-mode-alist 的 markdown-mode 改成 markdown-ts-mode
;; markdown-ts-mode 是 Emacs 31 内置的，但未带 autoload 声明，手动注册一下
(when (locate-library "markdown-ts-mode")
  (autoload 'markdown-ts-mode "markdown-ts-mode" "Major mode for Markdown." t)

  ;; 仅作用于 markdown-ts-mode；当前 .md 默认仍是 markdown-mode，用 C-c m d 切换过去体验
  ;; 想默认用渲染模式：把上面两条 auto-mode-alist 的 markdown-mode 改成 markdown-ts-mode
  (use-package markdown-ts-appear
    :ensure t
    :pin nongnu
    :hook (markdown-ts-mode . markdown-ts-appear-mode)
    :config
    (setq markdown-ts-appear-code-fence-style 'connected  ;; 代码块用 Unicode 连线代替 ```
          markdown-ts-appear-heading-bullets '("◉" "○" "◆" "◇" "▪" "▫"))
    ;; 数学公式预览（需要 mathjax/latex-to-svg），默认关闭
    ;; (setq markdown-ts-appear-enable-math-preview t)
    ))

;; markdown 里的括号“变斜”：不是字体设置，是 face 的 :slant 被设成了 italic
;; doom-nord 把 font-lock-string-face 设成斜体 -> 链接目的地 (url) 的括号跟着斜；
;; 内置 markdown-ts-mode 的 emphasis 又是 defface 直接 inherit italic。
;; 想保留“强调=斜体”的话，把 markdown-ts-emphasis 那行注释掉即可。
(with-eval-after-load 'markdown-ts-mode
  (set-face-attribute 'markdown-ts-link-destination nil :slant 'normal)
  (set-face-attribute 'markdown-ts-emphasis nil :slant 'normal)
  ;; 下面三个继承 doom-nord 里斜体的 font-lock-string-face / variable-name-face
  (set-face-attribute 'markdown-ts-latex nil :slant 'normal)
  (set-face-attribute 'markdown-ts-entity-reference nil :slant 'normal)
  (set-face-attribute 'markdown-ts-numeric-character-reference nil :slant 'normal))
(with-eval-after-load 'markdown-mode
  (set-face-attribute 'markdown-url-face nil :slant 'normal))

(use-package typescript-mode
  :defer t)

(use-package typst-ts-mode
  :defer t
  :config
  (add-to-list 'treesit-language-source-alist
               '(typst "https://github.com/uben0/tree-sitter-typst")))

(use-package disaster
  :commands (disaster)
  :init
  ;; If you prefer viewing assembly code in `nasm-mode` instead of `asm-mode`
  ;; (setq disaster-assembly-mode #'nasm-mode)
  )

;; OCaml
;; C-c C-t 查询类型
;; C-c C-l 定位标识符位置
;; C-c C-n/C-c C-p 前后跳转定义
(use-package tuareg
  :defer t)

;; needed only if ocamlmerlin not already in your PATH
;; (setq merlin-command "~/.opam/5.0.0/bin/ocamlmerlin")
(add-hook 'tuareg-mode-hook #'merlin-mode)
(add-hook 'caml-mode-hook #'merlin-mode)

;;------------------------------------------------------------------------------
;;;; 文本编辑插件
;;------------------------------------------------------------------------------

;; epub 阅读器 https://depp.brause.cc/nov.el/
;; g       重新排版（调整窗口大小后使用）
;; t       目录
;; n/p     下/上一章
;; l       回到上次位置
(use-package nov
  :mode ("\\.epub\\'" . nov-mode)
  :config
  (setq nov-text-width 120)) ;; 正文最大列宽

;; 撤销修改
;; f   to go forward
;; b   to go backward
;; n   to go to the node below when you at a branching point
;; p   to go to the node above
;; a   to go back to the last branching point
;; e   to go forward to the end/tip of the branch
;; q   to quit, you can also type C-g
;; C-c C-s (or whatever binding you used for save-buffer)
;;     to save the buffer at the current undo state
(use-package vundo
  :if (not (version<= emacs-version "28.0"))
  :bind ("M-s u" . vundo))

;; 语法高亮：Emacs 29+ 已内置 treesit，不再需要 tree-sitter / tree-sitter-langs 包。
;; 需要的语言语法用 M-x treesit-install-language-grammar 安装（typst 已装好）。

;; 快速选中区块 拓展顺序 字符 单词 句子 代码块 函数 全文件，按一次快捷键拓展一次
(use-package expand-region
  :defer t
  :bind ("M-o" . er/expand-region))

;; 展示匹配的括号
(use-package paren
  :ensure nil
  :hook (after-init . show-paren-mode)
  :config
  (setq show-paren-when-point-inside-paren t
        show-paren-when-point-in-periphery t
        show-paren-delay 0.0))

;; 彩虹括号
(use-package rainbow-delimiters
  :hook (prog-mode text-mode markdown-mode))

;; 替代 avy, 可以跳转中文
(use-package ace-pinyin
  :defer t
  :init (ace-pinyin-global-mode 1)
  :bind
  (("M-c" . avy-goto-word-1)
   ("M-n" . avy-goto-line)))

;; 注释/反注释
(use-package newcomment
  :ensure nil
  :defer t
  :bind ([remap comment-dwim] . #'comment-or-uncomment)
  :config
  (defun comment-or-uncomment ()
    (interactive)
    (if (region-active-p)
        (comment-or-uncomment-region (region-beginning) (region-end))
      (if (save-excursion
            (beginning-of-line)
            (looking-at "\\s-*$"))
          (call-interactively 'comment-dwim)
        (comment-or-uncomment-region (line-beginning-position) (line-end-position)))))
  :custom
  (comment-auto-fill-only-comments t)
  :bind
  (("C-c /" . comment-or-uncomment)))

;; 快捷移动文本段和复制文本段
(use-package move-dup
  :defer t
  :bind
  (("C-c <up>"     . move-dup-move-lines-up)
   ("C-c <down>"   . move-dup-move-lines-down)
   ("C-c c <up>"   . move-dup-duplicate-up)
   ("C-c c <down>" . move-dup-duplicate-down)))

(use-package multiple-cursors
  :defer t
  :bind
  (("C-c e l" . mc/edit-lines)
   ("C-c e j" . mc/mark-previous-like-this)
   ("C-c e k" . mc/mark-next-like-this)))

;; 自动找到当前光标下的关键字并进行编辑
(use-package iedit
  :defer t
  :bind
  (("C-c ;" . iedit-mode) ;; 进入和退出编辑
   ("C-c '" . iedit-show/hide-context-lines))) ;; 只展示匹配行

;;------------------------------------------------------------------------------
;;;; 窗口布局，文件管理，buffer 管理插件
;;------------------------------------------------------------------------------

;; 保存桌面环境
(use-package easysession
  :ensure t
  :commands (easysession-switch-to
             easysession-save-as
             easysession-save-mode
             easysession-load-including-geometry)
  :custom
  (easysession-mode-line-misc-info t)  ; Display the session in the modeline
  (easysession-save-interval (* 10 60))  ; Save every 10 minutes
  :init
  ;; (add-hook 'emacs-startup-hook #'easysession-load-including-geometry 102)
  (add-hook 'emacs-startup-hook #'easysession-save-mode 103)
  )

(global-set-key (kbd "C-c m l") 'easysession-switch-to)
(global-set-key (kbd "C-c m s") 'easysession-save)

;; M-x windresize 启动，然后使用方向键调整窗口大小
;; 用 i 调整步长，o键或者M-S-<up>/<left>跳到其它窗口，? 显示帮助，调整完了按RET退出即可
(use-package windresize
  :defer t)

;; 在窗口间移动
(use-package ace-window
  :defer t
  :bind
  (("M-s p" . ace-window)
   ("M-p" . ace-window)
   ("M-s M-s" . ace-swap-window))) ;; 交换窗口

;; 窗口跳转
(use-package windmove
  :defer t
  :bind
  (("M-s <up>"    . windmove-up)
   ("M-s <down>"  . windmove-down)
   ("M-s <left>"  . windmove-left)
   ("M-s <right>" . windmove-right))
  ;; 在边缘的窗口进行循环跳转，最左窗口跳到最右窗口等
  :config
  (setq windmove-wrap-around t))

;; tab 管理，可以同时有多个窗口布局进行切换
(use-package tab-bar
  :config
  (setq tab-bar-show nil) ;; 不在最上面展示 tab-bar 条
  :bind
  (("C-c v n" . tab-new)
   ("C-c v c" . tab-close)
   ("C-c v l" . tab-list)
   ("C-c v j" . tab-previous)
   ("C-c v k" . tab-next)
   ("C-c v r" . tab-bar-rename-tab)))

;; 图标插件 for doom-modeline/treemacs-nerd-icons
(use-package nerd-icons
  :demand t)

(use-package treemacs
  :defer t
  :custom
  (treemacs-width 30)
  (treemacs-expand-after-init nil)
  (treemacs-space-between-root-nodes nil)
  :hook (treemacs-mode . treemacs-follow-mode)
  :bind ("C-c d" . treemacs)
  :config
  (treemacs-git-mode 'simple)
  (treemacs-hide-gitignored-files-mode t))

;; 文件树 安装字体 https://www.nerdfonts.com/font-downloads
(use-package treemacs-nerd-icons
  :after treemacs
  :config
  (treemacs-load-theme "nerd-icons"))

;; 资源管理器 https://www.emacswiki.org/emacs/NeoTree_%E4%B8%AD%E6%96%87wiki
;; neotree 窗口有效
;; U       进入上层目录
;; g       刷新树。
;; A       最大/最小化 NeoTree 窗口
;; H       切换显示隐藏文件。
;; C-c C-n 创建文件，若以 / 结尾则表示创建文件夹。
;; C-c C-d 删除文件或目录。
;; C-c C-r 重命名文件或目录。
;; C-c C-c 改变根目录
(use-package neotree
  :defer t
  :config
  (setq neo-hidden-regexp-list '("\\.pyc" "~$" "^#.*#$" "\\.elc$"
                                 "__pycache__" "\\.o$" "\\.git"
                                 "\\.clangd" "\\.gdb.*$"
                                 "\\.sln" "\\.vcproj" "\\.vcxproj"
                                 ))
  (define-key neotree-mode-map "?" neotree-mode-map)
  :bind
  (("C-c =" . neotree-toggle)
   ("C-c -" . neotree-find)
   ("C-c 0" . neotree-dir)))

;; 面包屑导航
(use-package breadcrumb
  :ensure nil
  :demand t
  :config
  (breadcrumb-mode t))

;; 将代码结构展示在右侧窗口
(use-package imenu-list
  :bind ("C-c i" . imenu-list-smart-toggle)
  :config (setq imenu-list-focus-after-activation t
                imenu-list-size 0.2))

(use-package dashboard
  :ensure t
  :config
  (dashboard-setup-startup-hook)
  ;; 不显示 banner/Emacs logo：dashboard-startup-banner 的合法取值里没有"无 banner"，
  ;; 官方 README 的方式是从 dashboard-startupify-list 中去掉 dashboard-insert-banner
  (setq dashboard-startupify-list
        '(dashboard-insert-newline
          dashboard-insert-banner-title
          dashboard-insert-newline
          dashboard-insert-init-info
          dashboard-insert-items
          dashboard-insert-newline
          dashboard-insert-footer))
  (setq dashboard-center-content t)
  (setq dashboard-set-footer nil)
  (setq dashboard-items '((recents  . 15)
                          (projects . 2)))
  (setq dashboard-projects-backend 'project-el))

;; 恢复之前的窗口布局
(use-package winner-mode
  :ensure nil
  :bind (("C-c <left>"  . winner-undo)
         ("C-c <right>" . winner-redo))
  :hook (after-init . winner-mode))

(use-package dired
  :ensure nil
  :hook (dired-mode . (lambda () ;; 在 dired buffer 中使用提示
                        (define-key dired-mode-map "?" dired-mode-map))))

;;------------------------------------------------------------------------------
;;;; 程序交互插件
;;------------------------------------------------------------------------------

;; Emacs 终端，C-c C-c 发送 Ctrl-c
(if (not (version< emacs-version "29.1"))
    (use-package mistty
      :bind (("C-c s" . my-mistty-toggle)
             ;; 注册希望让 shell 而不是 Emacs 处理的按键
             :map mistty-prompt-map
             ("<up>" . mistty-send-key)
             ("<down>" . mistty-send-key)
             ;; fish 目录历史
             ("M-<up>" . mistty-send-key)
             ("M-<down>" . mistty-send-key)
             ("M-<left>" . mistty-send-key)
             ("M-<right>" . mistty-send-key))
      :config
      (defun my-mistty-toggle ()
        "在当前窗口下方显示/隐藏 mistty 终端。"
        (interactive)
        (if-let* ((mistty-win (cl-find-if
                              (lambda (win)
                                (string-prefix-p "*mistty" (buffer-name (window-buffer win))))
                              (window-list))))
            (if (one-window-p t)
                (bury-buffer (window-buffer mistty-win))
              (delete-window mistty-win))
          (call-interactively 'mistty)))
      ;; 如果系统有 fish 就用 fish，否则让 mistty 按默认规则兜底
      (when-let* ((fish (executable-find "fish")))
        (setq mistty-shell-command `(,fish "-i")))
      ;; 在当前窗口下方打开 mistty（类似 VS Code 终端），高度占 40%
      (add-to-list 'display-buffer-alist
                   '("\\*mistty"
                     (display-buffer-below-selected)
                     (window-height . 0.4))))
  )

(require 'cl-lib)


;;------------------------------------------------------------------------------
;;;; 符号管理插件
;;------------------------------------------------------------------------------

(use-package symbol-overlay
  :defer t
  :bind (("M-s i" . symbol-overlay-put)
         ("M-s k" . symbol-overlay-switch-forward)
         ("M-s j" . symbol-overlay-switch-backward)
         ("M-s n" . symbol-overlay-jump-next)
         ("M-s b" . symbol-overlay-jump-prev)
         ("M-s 9" . symbol-overlay-mode)
         ("M-s 0" . symbol-overlay-remove-all))
  :config
  (define-key symbol-overlay-map "?" symbol-overlay-map))

(use-package hl-todo
  :hook ((prog-mode text-mode) . hl-todo-mode))

(use-package sideline-flymake
  :hook (flymake-mode . sideline-mode)
  :init
  (setq sideline-flymake-display-mode 'point) ; 'point to show errors only on point
                                        ; 'line to show errors on the current line
  (setq sideline-backends-right '(sideline-flymake)))

;;------------------------------------------------------------------------------
;;;; LSP
;;------------------------------------------------------------------------------

;; special c++ file extension name
(add-to-list 'auto-mode-alist '("\\.ipp\\'" . c++-mode))

(use-package eglot
  :if (not (version<= emacs-version "26.1"))
  :ensure t
  :bind (("C-c h" . eldoc))
  ;; 钩子放在 :hook 段，包加载前就注册；
  ;; 打开对应文件时由 eglot-ensure 的 autoload 拉起 eglot
  :hook ((c-mode
          c++-mode
          c-ts-mode
          c++-ts-mode
          python-mode
          python-ts-mode
          go-mode
          go-ts-mode
          haskell-mode
          lua-mode
          rust-mode
          rust-ts-mode
          dart-mode
          racket-mode
          swift-mode
          typescript-mode
          typescript-ts-mode
          typst-ts-mode) . eglot-ensure)
  :config
  (add-to-list 'eglot-server-programs '((c++-mode c-mode c++-ts-mode c-ts-mode) "clangd" "--background-index"))
  ;; rust-analyzer 已通过 rustup 安装，按 PATH 自动查找；
  ;; 找不到时（如 GUI 未继承 shell PATH）回退到 rustup 默认安装位置
  (add-to-list 'eglot-server-programs
               `((rust-mode rust-ts-mode)
                 ,(or (executable-find "rust-analyzer")
                      (expand-file-name "~/.cargo/bin/rust-analyzer"))))
  ;; sourcekit-lsp 随 Swift toolchain 提供；swift-bin 装在 /usr/bin 下,
  ;; 找不到时（如 GUI 未继承 shell PATH）回退到 swift-bin 实际安装位置
  (add-to-list 'eglot-server-programs
               `((swift-mode)
                 ,(or (executable-find "sourcekit-lsp")
                      (expand-file-name "/usr/lib/swift/bin/sourcekit-lsp"))))
  ;; (add-to-list 'eglot-server-programs '((python-mode)  "pyright-langserver" "--stdio"))
  (add-to-list 'eglot-server-programs '((python-mode python-ts-mode) "ty" "server"))
  (add-to-list 'eglot-server-programs '((lua-mode) "~/.emacs.d/plugins/lua-lsp/bin/lua-language-server"))
  (add-to-list 'eglot-server-programs '(typst-ts-mode "tinymist" "lsp"))
  (add-hook 'eglot-managed-mode-hook (lambda () (eglot-inlay-hints-mode -1))) ;; 关闭行内函数参数展示
  (setq eldoc-idle-delay 0.5)  ;; 回显区函数参数提示延迟
  (setq-default eglot-workspace-configuration
                '((haskell
                   (plugin
                    (stan
                     (globalOn . :json-false)))))))  ;; disable stan

;; 自动补全 https://www.emacswiki.org/emacs/CompanyMode
(use-package company
  :ensure t
  :bind (("C-c TAB" . company-complete-common))
  ;; 放在 :init，包加载前就注册；after-init 时由 autoload 拉起 company
  :init (add-hook 'after-init-hook 'global-company-mode)
  :config (setq company-idle-delay       0.2     ;; 延迟补全时间
                company-minimum-prefix-length 2  ;; 触发补全所需的最小前缀字符数
                company-selection-wrap-around t  ;; 光标到达列表末尾时，是否循环到开头
                company-show-numbers t           ;; 在候选项前显示数字编号，用 M-0~M-9选择
                company-mode             t
                company-dabbrev-downcase nil)    ;; 补全区分大小写
  )

;;------------------------------------------------------------------------------
;;;; 搜索功能插件 搜索功能的快捷键前缀保持为 C-c SPC
;;------------------------------------------------------------------------------

(use-package isearch
  :ensure nil
  :config (setq isearch-lazy-highlight t
                isearch-lazy-count t
                lazy-count-prefix-format "[%s/%s] "
                lazy-count-suffix-format ""))

;; RET     ; 在当前窗口打开文件
;; o       ; 在其他窗口打开文件
;; n/p     ; 上下移动，以行为单位
;; M-n/M-p ; 上下移动，以文件为单位
;; S       ; 改变搜索关键字
;; D       ; 改变搜索目录
;; g       ; 重新搜索
;; C-c C-k ; 停止搜索
(defun pp/deadgrep-view-file ()
  "View result under cursor in other window."
  (interactive)
  (deadgrep-visit-result-other-window)
  (other-window 1))

(use-package deadgrep
  :init
  (which-key-add-key-based-replacements
    "C-c SPC s" "deadgrep")
  :config
  (define-key deadgrep-mode-map "?" deadgrep-mode-map)
  :bind
  (("C-c SPC s" . (lambda () (interactive)
                    (better-jumper-set-jump) (call-interactively 'deadgrep)))
   :map deadgrep-mode-map
   ("v" . pp/deadgrep-view-file)))

(use-package consult
  :init
  (which-key-add-key-based-replacements
    "C-c l"     "consult-goto-line"
    "C-c SPC ." "consult-ripgrep"
    "C-c SPC b" "consult-buffer"
    "C-c SPC i" "consult-imenu"
    "C-c SPC r" "consult-recent-file"
    "C-c SPC f" "consult-find"
    "C-c SPC m" "consult-man"
    "C-c SPC g" "consult-git-grep"
    "C-c SPC G" "consult-grep"
    "C-c SPC l" "consult-line"
    "C-c SPC B" "consult-bookmark"
    )

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  :bind
  (("C-c l"     . (lambda () (interactive) (better-jumper-set-jump) (consult-goto-line)))
   ("C-c SPC ." . (lambda () (interactive) (better-jumper-set-jump) (consult-ripgrep nil (thing-at-point 'symbol))))
   ("C-c SPC b" . (lambda () (interactive) (better-jumper-set-jump) (consult-buffer)))
   ("C-c SPC i" . (lambda () (interactive) (better-jumper-set-jump) (consult-imenu)))
   ("C-c SPC r" . (lambda () (interactive) (better-jumper-set-jump) (consult-recent-file))) ;; 搜索最近打开的文件
   ("C-c SPC f" . (lambda () (interactive) (better-jumper-set-jump) (consult-find))) ;; 在项目中搜索文件
   ("C-c SPC m" . (lambda () (interactive) (better-jumper-set-jump) (consult-man))) ;; 查找 man 手册
   ("C-c SPC g" . (lambda () (interactive) (better-jumper-set-jump) (consult-git-grep nil (thing-at-point 'symbol)))) ;; 在项目中搜索
   ("C-c SPC G" . (lambda () (interactive) (better-jumper-set-jump) (consult-grep nil (thing-at-point 'symbol)))) ;; 在项目中搜索
   ("C-c SPC l" . (lambda () (interactive) (better-jumper-set-jump) (consult-line))) ;; 从 buffer 中搜索
   ("C-c SPC B" . consult-bookmark) ;; 添加/查看书签
   ))

;; minibuffer 候选注解（vertico 官方搭档）
(use-package marginalia
  :init (marginalia-mode))

;; 对当前目标执行动作（consult/vertico 官方搭档）
;; C-. 唤起动作菜单，C-h B 查看所有可用动作
(use-package embark
  :bind
  (("C-." . embark-act)
   ("C-h B" . embark-bindings)))

(use-package embark-consult
  :after (embark consult))

(use-package vertico
  :init (vertico-mode 1)
  :config
  (require 'vertico-directory)
  (setq vertico-scroll-margin 0
        vertico-count 20)
  (keymap-set vertico-map "RET" #'vertico-directory-enter)
  (keymap-set vertico-map "DEL" #'vertico-directory-delete-char)
  (keymap-set vertico-map "M-DEL" #'vertico-directory-delete-word))

;; need by vertico
(use-package savehist
  :init (savehist-mode 1))

;; need by vertico. Optionally use the `orderless' completion style.
(use-package orderless
  :init
  (setq completion-styles '(orderless basic)
        orderless-matching-styles '(orderless-regexp orderless-literal) ;; 选择匹配规则
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion)))))

(defun company-completion-styles (capf-fn &rest args)
  (let ((completion-styles '(basic partial-completion)))
    (apply capf-fn args)))
(advice-add 'company-capf :around #'company-completion-styles)

;; need by vertico
(use-package emacs
  :init
  (defun crm-indicator (args)
    (cons (format "[CRM%s] %s"
                  (replace-regexp-in-string
                   "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" ""
                   crm-separator)
                  (car args))
          (cdr args)))
  (advice-add #'completing-read-multiple :filter-args #'crm-indicator)
  ;; Do not allow the cursor in the minibuffer prompt
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)
  ;; Emacs 28: Hide commands in M-x which do not work in the current mode.
  ;; Vertico commands are hidden in normal buffers.
  (setq read-extended-command-predicate
        #'command-completion-default-include-p)
  ;; Enable recursive minibuffers
  (setq enable-recursive-minibuffers t))

;;------------------------------------------------------------------------------
;;;; AI
;;------------------------------------------------------------------------------

;; ai-explain: 选中代码一键让 AI CLI (kimi / pi) 用中文解释，实时流式展示、持续追问
(use-package ai-explain
  :ensure nil
  :commands (ai-explain-region ai-explain-ask)
  :init
  (when (fboundp 'which-key-add-key-based-replacements) ; 可选，需要 which-key
    (which-key-add-key-based-replacements
      "C-c k"   "ai-explain"
      "C-c k e" "解释选中代码"
      "C-c k a" "追问"))
  :config
  (setq ai-explain-backend 'pi
        ai-explain-hide-markup t)
  :bind (("C-c k e" . ai-explain-region)
         ("C-c k a" . ai-explain-ask)))


;;------------------------------------------------------------------------------
;;;; 借鉴 Doom Emacs 的插件
;;------------------------------------------------------------------------------

;; GC 优化：工作时提高 GC 阈值减少卡顿，空闲回收后恢复低阈值
(use-package gcmh
  :init
  ;; 先设置变量再启用，避免 gcmh 以默认 1GB 阈值启动
  (setq gcmh-idle-delay 5
        gcmh-high-cons-threshold (* 64 1024 1024))
  (gcmh-mode 1))

;; 增强的 help buffer：显示源码、调用关系等
(use-package helpful
  :bind (([remap describe-function] . helpful-callable)
         ([remap describe-variable] . helpful-variable)
         ([remap describe-command]  . helpful-command)
         ([remap describe-symbol]   . helpful-symbol)
         ([remap describe-key]      . helpful-key)))

;; 直接编辑 grep 结果 buffer：consult-grep 中按 E (embark-export) 导出后，
;; C-c C-p 进入编辑模式，C-c C-c 应用修改，C-c C-k 放弃
(use-package wgrep
  :defer t)

;; 浏览单个文件的 git 历史：p/n 切换上/下个版本，q 退出
(use-package git-timemachine
  :bind ("C-c g t" . git-timemachine))

;; 缩进风格统一交给 editorconfig（dtrt-indent 会与它互相覆盖，已移除）

;; 遵循项目根目录 .editorconfig 文件的缩进设置（Emacs 30 内置，旧版从 ELPA 安装）
(use-package editorconfig
  :hook (after-init . editorconfig-mode))

;; 将 #RRGGBB 等颜色代码渲染为实际颜色
(use-package rainbow-mode
  :bind ("C-c m r" . rainbow-mode))

;; GUI 下补全候选显示在屏幕中央的浮动框
(use-package vertico-posframe
  :if (display-graphic-p)
  :hook (after-init . vertico-posframe-mode))

;;------------------------------------------------------------------------------
;;;; 主题配置插件
;;------------------------------------------------------------------------------

(use-package doom-themes
  :demand t
  :config
  (load-theme 'doom-nord t) ;; doom-badger doom-nova, doom-opera is ok.
  ;; doom-nord 的 font-lock-keyword-face 只设了前景色没设字重，按常规把关键字加粗
  (set-face-attribute 'font-lock-keyword-face nil :weight 'bold))

(use-package doom-modeline
  :ensure t
  :init (doom-modeline-mode 1)
  :config
  (setq doom-modeline-highlight-modified-buffer-name t)
  (setq doom-modeline-buffer-encoding t)
  (setq doom-modeline-unicode-fallback t)
  (setq doom-modeline-indent-info t)
  (setq doom-modeline-total-line-number t)
  (setq doom-modeline-icon t)
  (setq doom-modeline-minor-modes nil)
  (setq doom-modeline-persp-name t)
  (setq doom-modeline-lsp t))

(use-package magit
  :defer t
  :init
  (which-key-add-key-based-replacements "C-c g" "git")
  :bind (("C-c g g" . magit-status)))

;; 显示被编辑过的行和 git 操作
(use-package git-gutter
  :init
  (global-git-gutter-mode t)
  :config
  (custom-set-variables
   '(git-gutter:update-interval 1.0))
  :bind
  (("M-s M-<up>" . git-gutter:previous-hunk)
   ("M-s M-<down>" . git-gutter:next-hunk)
   ("M-s M-<left>" . git-gutter:popup-hunk)
   ("M-s M-<right>" . git-gutter:mark-hunk)
   ("M-s g <up>" . git-gutter:stage-hunk)
   ("M-s g <down>" . git-gutter:revert-hunk)))

;; 文本居中，专注模式
(use-package olivetti
  :ensure t
  :init (setq olivetti-body-width 0.75) ;; 设置页面宽度比例
  :bind (("C-c m o" . olivetti-mode)))

(use-package highlight-numbers
  :hook (prog-mode . highlight-numbers-mode))

;;------------------------------------------------------------------------------
;;;; 跳转插件
;;------------------------------------------------------------------------------

;; ivy-push-view/ivy-pop-view/ivy-switch-view 功能类似
(use-package better-jumper
  :bind
  (("C-c p" . better-jumper-set-jump)
   ("C-c [" . better-jumper-jump-backward)
   ("C-c ]" . better-jumper-jump-forward)
   ("C-c \\" . better-jumper-clear-jumps)))

(use-package fanyi
  :ensure t
  :custom
  (fanyi-providers
   '(
     fanyi-haici-provider ;; 海词
     fanyi-youdao-thesaurus-provider ;; 有道同义词词典
     ;; fanyi-etymon-provider ;; Etymonline
     fanyi-longman-provider)) ;; Longman
  :bind (("C-c SPC SPC" . fanyi-dwim2)))

;;------------------------------------------------------------------------------
;;;; 未分类插件
;;------------------------------------------------------------------------------

(use-package which-key
  :ensure nil
  :demand t
  :config
  (setq which-key-side-window-max-height 0.35)
  (setq which-key-frame-max-height 20)
  (which-key-mode 1))

(use-package centaur-tabs
  :demand t
  :config
  (centaur-tabs-mode t)
  (setq centaur-tabs-cycle-scope 'tabs)
  (setq centaur-tabs-show-new-tab-button nil)
  (setq centaur-tabs-gray-out-icons 'buffer) ;; 未被选中 tab 置灰
  (setq centaur-tabs-set-bar 'left)          ;; 被选中 tab 左侧展示特殊标志
  (setq centaur-tabs-set-close-button nil)   ;; 展示关闭 tab 按钮
  (setq centaur-tabs-set-modified-marker t)  ;; 文件修改后显示修改符号
  :bind
  (("M-h" . centaur-tabs-ace-jump)
   ("M-j" . centaur-tabs-backward)
   ("M-k" . centaur-tabs-forward)))

(defun hideshow-folded-overlay-fn (ov)
  (when (eq 'code (overlay-get ov 'hs))
    (let* ((nlines (count-lines (overlay-start ov) (overlay-end ov)))
           (info (format " #[%d]... " nlines)))
      (overlay-put ov 'display (propertize info 'face hideshow-folded-face)))))

;; 显示被折叠的行数 这里额外启用了 :box t 属性使得提示更加明显
(defconst hideshow-folded-face '((t (:inherit 'font-lock-comment-face :box t))))

;; 函数折叠
(use-package hideshow
  :diminish hs-minor-mode
  :bind
  (:map prog-mode-map
        ("C-c (" . hs-toggle-hiding)
        ("C-c )" . hs-show-all))
  :hook (prog-mode . hs-minor-mode)
  :config (setq hs-set-up-overlay 'hideshow-folded-overlay-fn))

;;------------------------------------------------------------------------------
;;;; 自定义函数
;;------------------------------------------------------------------------------

;; align-regexp 使用空格而不是 tab 对齐
(defun my-align-regexp-with-spaces (orig-fun &rest args)
  (let ((indent-tabs-mode nil))
    (apply orig-fun args)))
(advice-add 'align-regexp :around #'my-align-regexp-with-spaces)

;; 一键格式化
(defun my-indent-whole ()
  (interactive)
  ;; eglot 连接时用 LSP 格式化，否则退回 indent-region
  (condition-case err
      (progn
        (if (and (fboundp 'eglot-managed-p) (eglot-managed-p))
            (eglot-format-buffer)
          (indent-region (point-min) (point-max)))
        (message "format success"))
    (error (message "format failed: %s" (error-message-string err)))))
(global-set-key [f10] 'my-indent-whole)

(defun my-show-file-name ()
  "Show the full path file name in the minibuffer."
  (interactive)
  (let ((file (buffer-file-name)))
    (if file
        (progn
          (message "file path: %s" file)
          (kill-new file)) ;; copy path to clipboard
      (message "当前 buffer 没有关联文件"))))

(defun my-open-emacs-config ()
  "Open .emacs file."
  (interactive)
  (find-file-read-only "~/.emacs"))

(defun my-fast-note ()
  "open ~/fast-note.md in other window"
  (interactive)
  (find-file-other-window "~/fast-note.md"))

(defun my-save-region-to-tmp-file ()
  "save region to ~/.emacs.d/.tmp_copy_region"
  (interactive)
  (unless (use-region-p)
    (user-error "No active region"))
  (let ((content (buffer-substring (region-beginning) (region-end))))
    (with-temp-buffer
      (insert content)
      (insert "\n")
      (write-file "~/.emacs.d/.tmp_copy_region"))))

(defun my-copy-word-at-point ()
  "copy word at point"
  (interactive)
  (let* ((sym (symbol-at-point))
         (sym-name (when sym
                     (substring-no-properties (symbol-name sym)))))
    (if sym-name
        (progn
          (message "copy symbol: %s" sym-name)
          (kill-new sym-name))
      (message "No symbol at point"))))

(defun my-toggle-markdown-ts-mode ()
  "在当前 buffer 的 markdown-mode 和 markdown-ts-mode 之间切换。"
  (interactive)
  (if (derived-mode-p 'markdown-ts-mode)
      ;; markdown-ts-appear 在 change-major-mode-hook 里会对整个 buffer 跑一遍
      ;; `font-lock-ensure'（见 markdown-ts-appear--disable-buffer），而结果马上
      ;; 就被新的 major mode 丢弃。11k 行的文件白烧 1.5s。
      ;; 包内留有逃生舱 `markdown-ts-appear--tearing-down-buffer-p'（kill-buffer
      ;; 时自己也用它）；但属性得自己清，否则 markdown-mode 里残留渲染出来的
      ;; "○ " 项目符号、表格 Unicode 等。
      (let ((markdown-ts-appear--tearing-down-buffer-p t))
        (without-restriction
          (font-lock-unfontify-region (point-min) (point-max)))
        (markdown-mode))
    (require 'markdown-ts-mode)
    (markdown-ts-mode)))

(defun my-kill-all-file-buffers ()
  "Kills all buffers that are open to files. Does not kill
modified buffers or special buffers."
  (interactive)
  (mapc 'kill-buffer (cl-loop for buffer being the buffers
                              when (and (buffer-file-name buffer)
                                        (not (buffer-modified-p buffer)))
                              unless (eq buffer (current-buffer))
                              collect buffer)))

(defun my-query-and-replace ()
  "find string in project, then replace by select."
  (interactive)
  (let* ((w1 (read-string "query replace: "))
         (w2 (read-string (format "query replace '%s' with: " w1)))
         (buf (progn (deadgrep w1) (current-buffer)))
         (startedp nil))
    (with-current-buffer buf
      (setq startedp (bound-and-true-p deadgrep--running))
      (letrec ((callback
                (lambda ()
                  (remove-hook 'deadgrep-finished-hook callback t)
                  (when (and (buffer-live-p buf)
                             (eq major-mode 'deadgrep-mode))
                    (deadgrep-edit-mode)
                    (query-replace w1 w2)))))
        (if startedp
            (add-hook 'deadgrep-finished-hook callback nil t)
          (funcall callback))))))

(defun chinese-punctuation-to-ascii (start end)
  "将中文括号和引号转换为英文符号。"
  (interactive "r")
  (save-excursion
    (goto-char start)
    (let ((end-pos (copy-marker end)))
      (dolist (pair '(("（" . "(") ("）" . ")") ("【" . "[")
                      ("】" . "]") ("｛" . "{") ("｝" . "}")
                      ("《" . "<") ("》" . ">") ("「" . "\"")
                      ("」" . "\"") ("”" . "\"") ("“" . "\"")))
        (goto-char start)
        (while (search-forward (car pair) end-pos t)
          (replace-match (cdr pair) t t)))
      (set-marker end-pos nil))))

(global-set-key (kbd "C-c m p") 'my-show-file-name)
(global-set-key (kbd "C-c m c") 'my-open-emacs-config)
(global-set-key (kbd "C-c m n") 'my-fast-note)
(global-set-key (kbd "C-c m t") 'my-save-region-to-tmp-file)
(global-set-key (kbd "C-c m w") 'my-copy-word-at-point)
(global-set-key (kbd "C-c m k") 'my-kill-all-file-buffers)
(global-set-key (kbd "C-c m f") 'my-query-and-replace)
(global-set-key (kbd "C-c m a") 'align-regexp)
(global-set-key (kbd "C-c m d") 'my-toggle-markdown-ts-mode)
(global-set-key (kbd "C-c z")   'chinese-punctuation-to-ascii)
(global-set-key (kbd "M-s SPC")   'delete-horizontal-space)

;; auto full screen on GUI mode
(add-hook 'window-setup-hook
          (lambda ()
            (when (display-graphic-p)
              (toggle-frame-maximized)))
          t)

;; Windows Terminal 下 Ctrl+Space 无效，但是这个很常用，所以映射一下
(global-set-key "\e[9~" 'set-mark-command)

;; (use-package highlight-blocks
;;   :hook (prog-mode . highlight-blocks-mode)
;;   :config
;;   (setq highlight-blocks-delay 0.05
;;         ;;设置背景颜色，第一个是显示的颜色
;;         highlight-blocks--rainbow-colors '("#3C3B3A" "#000000" "#464641")
;;         highlight-blocks-max-face-count (length highlight-blocks--rainbow-colors)))

;;------------------------------------------------------------------------------
;;;; 外观配置
;;------------------------------------------------------------------------------

(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )

;;------------------------------------------------------------------------------
;;;; 工具生成的配置，不同机器差异不大
;;------------------------------------------------------------------------------

(add-hook
 'tuareg-mode-hook
 (lambda ()
   ;; use opam user-setup install to generate
   ;; ## added by OPAM user-setup for emacs / base ## 56ab50dc8996d2bb95e7856a6eddb17b ## you can edit, but keep this line
   (require 'opam-user-setup "~/.emacs.d/opam-user-setup.el")
   ;; ## end of OPAM user-setup addition for emacs / base ## keep this line
   ))

