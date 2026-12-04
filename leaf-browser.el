;;; leaf-browser.el --- Web frontend of custom-mode  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Keywords: lisp settings
;; Version: 0.0.1
;; URL: https://github.com/conao3/leaf-browser.el
;; Package-Requires: ((emacs "27.1") (leaf "3.5.0") (simple-httpd "1.5.1") (seml-mode "1.5.0"))

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
;; See the GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Run M-x leaf-browser-open to browse Custom groups and leaf declarations in a
;; local web browser.  Run M-x leaf-browser-close to end the session.

;;; Code:

(require 'browse-url)
(require 'cl-lib)
(require 'custom)
(require 'leaf)
(require 'lisp-mode)
(require 'pp)
(require 'simple-httpd)
(require 'seml-mode)
(require 'subr-x)
(require 'xml)

(declare-function seml-decode-seml-from-file "seml-mode" (file &optional doctype))
(declare-function seml-encode-file-from-seml "seml-mode" (file &optional doctype))

(defgroup leaf-browser nil
  "Browse Emacs Custom groups and leaf declarations."
  :group 'lisp)

;; Keep existing user options and command names working.
(dolist (alias '((lbrowser-version . leaf-browser-version)
                 (lbrowser-root-dir . leaf-browser-root-dir)
                 (lbrowser-debugp . leaf-browser-debugp)
                 (lbrowser-httpd-query . leaf-browser-httpd-query)))
  (defvaralias (car alias) (cdr alias)))

(defconst leaf-browser-version "0.0.1"
  "Version of leaf-browser.")

(defcustom leaf-browser-root-dir (file-name-directory
                              (or load-file-name (buffer-file-name)))
  "Directory containing the browser templates and static assets."
  :type 'directory
  :group 'leaf-browser)

(defcustom leaf-browser-debugp nil
  "Show additional debug information in the browser."
  :type 'boolean
  :group 'leaf-browser)

(defcustom leaf-browser-configuration-files nil
  "Lisp files whose leaf declarations are displayed in the browser.
When nil, use the current init file if it exists.  Files are read without
evaluation, so their declarations need not have been loaded."
  :type '(repeat file)
  :group 'leaf-browser)

(defvar leaf-browser-httpd-query nil
  "Query parameters of the most recent leaf-browser page request.")

(defvar leaf-browser--server nil
  "HTTP listener associated with the current leaf-browser session.")

(defvar leaf-browser--owns-server nil
  "Whether leaf-browser started its current HTTP listener.")

(defvar leaf-browser--route nil
  "Page selected for the current template rendering.")

(defvar leaf-browser--group nil
  "Custom group selected for the current template rendering.")

(defvar leaf-browser--forms nil
  "Leaf declarations available to the current template rendering.")

(defun leaf-browser--leaf-forms ()
  "Read leaf declarations from the configured Lisp files in source order."
  (let (forms)
    (cl-labels ((collect (form)
                  (when (and (consp form) (proper-list-p form)
                             (not (memq (car form) '(quote function \`))))
                    (when (and (eq (car form) 'leaf)
                               (cdr form) (symbolp (cadr form)))
                      (push form forms))
                    (mapc #'collect form))))
      (dolist (file (or leaf-browser-configuration-files
                        (and user-init-file (list user-init-file))))
        (condition-case nil
            (with-temp-buffer
              (insert-file-contents file)
              (with-syntax-table emacs-lisp-mode-syntax-table
                (let ((read-circle nil))
                  (while (progn (forward-comment (buffer-size)) (not (eobp)))
                    (collect (read (current-buffer)))))))
          ((file-error invalid-read-syntax end-of-file) nil))))
    (nreverse forms)))

(defun leaf-browser--render (path query request route group)
  "Render PATH with QUERY and REQUEST for ROUTE and Custom GROUP."
  (let ((file (expand-file-name "seml/home.seml" leaf-browser-root-dir))
        (httpd-path path)
        (httpd-query query)
        (httpd-request request)
        (httpd-split-path (split-string path "/" t))
        (leaf-browser--route route)
        (leaf-browser--group group))
    (if (fboundp 'seml-encode-file-from-seml)
        (seml-encode-file-from-seml file "<!DOCTYPE html>")
      (seml-decode-seml-from-file file "<!DOCTYPE html>"))))

(defun leaf-browser--local-listener-p (server)
  "Return non-nil when SERVER listens on IPv4 loopback."
  (let ((local (process-contact server :local)))
    (and (vectorp local) (= (length local) 5)
         (= (aref local 0) 127)
         (= (aref local 1) 0)
         (= (aref local 2) 0)
         (= (aref local 3) 1))))

(defun leaf-browser--request-error (request)
  "Return an HTTP error status for REQUEST, or nil if supported."
  (cond
   ((not (and (process-live-p leaf-browser--server)
              (eq leaf-browser--server (get-process "httpd"))))
    404)
   ((not (member (caar request) '("GET" "HEAD"))) 405)
   ((let* ((port (process-contact leaf-browser--server :service))
           (hosts (list (format "127.0.0.1:%s" port)
                        (format "localhost:%s" port))))
      (when (equal port 80)
        (setq hosts (append hosts '("127.0.0.1" "localhost"))))
      (not (member (cadr (assoc "Host" request)) hosts)))
    403)))

(defun leaf-browser--page (path)
  "Return the route and group for PATH, or nil for an unknown page."
  (let ((parts (split-string (string-remove-suffix "/" path) "/")))
    (cond
     ((equal parts '("" "leaf-browser")) '(home))
     ((and (= (length parts) 3)
           (member (nth 2 parts) '("info" "loadpath" "playground" "ajax")))
      (list (intern (nth 2 parts))))
     ((and (= (length parts) 4) (equal (nth 2 parts) "group"))
      (let ((group (intern-soft (nth 3 parts))))
        (when (and group
                   (or (get group 'custom-group)
                       (get group 'group-documentation)
                       (get group 'custom-loads)
                       (cl-find group leaf-browser--forms :key #'cadr)))
          (list 'group group)))))))

(defun leaf-browser--serve-page (proc path query request)
  "Send a leaf-browser page to PROC for PATH, QUERY and REQUEST."
  (let ((status (leaf-browser--request-error request)))
    (if status
        (httpd-error proc status)
      (let* ((leaf-browser--forms (leaf-browser--leaf-forms))
             (page (leaf-browser--page path)))
        (if (not page)
            (httpd-error proc 404)
          (setq leaf-browser-httpd-query query)
          (with-temp-buffer
            (insert (leaf-browser--render path query request (car page) (cadr page)))
            (httpd-send-header proc "text/html; charset=utf-8" 200
                               :Cache-Control "no-store"
                               :X-Content-Type-Options "nosniff")))))))

(defun leaf-browser--serve-asset (proc path _query request)
  "Send the static asset at PATH to PROC for REQUEST."
  (let ((status (leaf-browser--request-error request))
        (name (string-remove-prefix "/leaf-browser/sources/" path)))
    (cond
     (status (httpd-error proc status))
     ((not (member name '("main.css" "main.js" "splash.svg")))
      (httpd-error proc 404))
     (t
      (let ((asset (expand-file-name (concat "sources/" name) leaf-browser-root-dir)))
        (if (file-readable-p asset)
            (httpd-send-file proc asset request)
          (httpd-error proc 404)))))))

;;;###autoload
(defun leaf-browser-open ()
  "Start a loopback HTTP session and open it when called interactively.
Return the browser URL.  Reuse a running loopback simple-httpd listener
and use the value of httpd-port when starting one."
  (interactive)
  (unless httpd-servlets
    (user-error "Enable httpd-servlets to use leaf-browser"))
  (let ((server (get-process "httpd")))
    (cond
     ((not (process-live-p server))
      (let ((httpd-host "127.0.0.1")
            (httpd-ip-family 'ipv4))
        (httpd-start))
      (setq server (get-process "httpd")
            leaf-browser--owns-server t))
     ((not (leaf-browser--local-listener-p server))
      (user-error "Leaf-browser requires a loopback simple-httpd listener"))
     ((not (eq server leaf-browser--server))
      (setq leaf-browser--owns-server nil)))
    (setq leaf-browser--server server)
    (let ((url (format "http://127.0.0.1:%s/leaf-browser"
                       (process-contact server :service))))
      (message "leaf-browser is available at %s" url)
      (when (called-interactively-p 'interactive)
        (browse-url url))
      url)))

;;;###autoload
(defun leaf-browser-close ()
  "Close the leaf-browser session and stop its own HTTP listener."
  (interactive)
  (when (and leaf-browser--owns-server
             (process-live-p leaf-browser--server)
             (eq leaf-browser--server (get-process "httpd")))
    ;; simple-httpd 1.5.1 does not close existing client connections.
    (let ((local (process-contact leaf-browser--server :local)))
      (dolist (process (process-list))
        (when (and (eq (process-type process) 'network)
                   (eq (process-status process) 'open)
                   (equal (process-contact process :local) local))
          (delete-process process))))
    (httpd-stop))
  (setq leaf-browser--server nil
        leaf-browser--owns-server nil
        leaf-browser-httpd-query nil)
  (message "Closed leaf-browser session."))

;; simple-httpd dispatches by the names of the registered endpoints.
(dolist (alias '((httpd/leaf-browser . leaf-browser--serve-page)
                 (httpd/leaf-browser/sources . leaf-browser--serve-asset)
                 (lbrowser-open . leaf-browser-open)
                 (lbrowser-close . leaf-browser-close)))
  (defalias (car alias) (cdr alias)))

;;;###autoload (autoload 'lbrowser-open "leaf-browser" nil t)
;;;###autoload (autoload 'lbrowser-close "leaf-browser" nil t)

(provide 'leaf-browser)
;;; leaf-browser.el ends here
