;;; check.el --- CI：在 batch 模式下加载 .emacs 并做基础检查 -*- lexical-binding: t; -*-

(require 'subr-x)
;;
;; 用法（仓库根目录）：
;;   MY_EMACS_CI=1 emacs --batch -l emacs/ci/check.el
;;
;; MY_EMACS_CI=1 会让 .emacs 使用官方 ELPA 源（见 .emacs 中 my/elpa-use-official）。

(let* ((this-dir (file-name-directory (or load-file-name buffer-file-name)))
       (config-file (expand-file-name "../.emacs" this-dir)))
  (load config-file nil 'nomessage))

;; batch 模式不会自动运行 after-init-hook，这里手动触发一次以覆盖相关初始化
(run-hooks 'after-init-hook)

;; 随仓库分发的本地插件应可正常加载
(require 'breadcrumb)
(require 'llvm-mode)
(require 'tablegen-mode)
(require 'llvm-mir-mode)
(require 'ai-explain)

(dolist (fn '(breadcrumb-mode llvm-mode tablegen-mode llvm-mir-mode
              ai-explain-region ai-explain-ask))
  (unless (fboundp fn)
    (error "CI 检查失败：缺少命令 %S" fn)))

;; 确认加载的是仓库内插件，而不是外部目录
(dolist (lib '("breadcrumb" "llvm-mode" "ai-explain"))
  (let ((file (locate-library lib)))
    (unless (and file (string-prefix-p (expand-file-name "plugins/" my/config-dir)
                                       (file-truename file)))
      (error "CI 检查失败：%s 未从仓库 plugins/ 加载：%S" lib file))))

(unless (and (boundp 'my/config-dir)
             (file-directory-p (expand-file-name "plugins" my/config-dir)))
  (error "CI 检查失败：my/config-dir 无效：%S" (and (boundp 'my/config-dir) my/config-dir)))

(message "EMACS-CONFIG-OK (Emacs %s)" emacs-version)
