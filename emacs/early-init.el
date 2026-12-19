;;; early-init.el --- Early startup optimizations -*- lexical-binding: t; -*-

;; 启动期间使用较高的 GC 阈值，减少初始化过程中的频繁 GC；
;; 初始化结束后由 .emacs 中的 gcmh 接管日常 GC 策略。
(setq gc-cons-threshold (* 128 1024 1024))

;; 在创建 GUI frame 之前关闭启动画面/工具栏/菜单栏，避免启动时的闪烁和重排。
(setq inhibit-splash-screen t)
(when (fboundp 'menu-bar-mode)
  (menu-bar-mode -1))
(when (fboundp 'tool-bar-mode)
  (tool-bar-mode -1))

;;; early-init.el ends here
