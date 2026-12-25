;;; leaf-browser.el --- Web frontend for Customize  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Keywords: lisp settings
;; Version: 0.0.1
;; URL: https://github.com/conao3/leaf-browser.el
;; Package-Requires: ((emacs "27.1") (leaf "3.5.0") (simple-httpd "1.5.1") (seml-mode "1.5.0"))

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
;; See the GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Run M-x leaf-browser-open to browse Custom groups and leaf declarations in a
;; local web browser.  Run M-x leaf-browser-close to end the session.

;;; Code:

(require 'browse-url)
(require 'cl-lib)
(require 'custom)
(require 'json)
(require 'leaf)
(require 'lisp-mode)
(require 'pp)
(require 'simple-httpd)
(require 'seml-mode)
(require 'subr-x)
(require 'url-util)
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

(defconst leaf-browser--content-policy
  (concat "default-src 'none'; script-src 'self'; style-src 'self'; "
          "img-src 'self'; connect-src 'self'; base-uri 'none'; "
          "frame-ancestors 'none'; form-action 'self'")
  "Content Security Policy for the local browser.")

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

(defvar leaf-browser--seml-escapes-text 'unknown
  "Cached result of whether the loaded `seml-mode' escapes text nodes.")

(defun leaf-browser--seml-escapes-text-p ()
  "Return non-nil when the loaded `seml-mode' escapes text and attributes."
  (when (eq leaf-browser--seml-escapes-text 'unknown)
    (let ((rendered (condition-case nil
                        (when (fboundp 'seml-encode-sexp-from-seml)
                          (seml-encode-sexp-from-seml '(p nil "<")))
                      (error ""))))
      (setq leaf-browser--seml-escapes-text
            (and (stringp rendered) (string-match-p "&lt;" rendered) t))))
  leaf-browser--seml-escapes-text)

(defun leaf-browser--escape-text (text)
  "Escape TEXT unless `seml-mode' already escapes string nodes and attributes."
  (if (leaf-browser--seml-escapes-text-p)
      text
    (xml-escape-string text)))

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
   (t
    (let* ((port (process-contact leaf-browser--server :service))
           (hosts (list (format "127.0.0.1:%s" port)
                        (format "localhost:%s" port)))
           (headers (cl-remove-if-not
                     (lambda (entry) (string-equal (downcase (car entry)) "host"))
                     (cdr request))))
      (when (equal port 80)
        (setq hosts (append hosts '("127.0.0.1" "localhost"))))
      (cond
       ((/= (length headers) 1) 400)
       ((not (member (downcase (string-trim (cadar headers))) hosts)) 403))))))

(defun leaf-browser--page (path)
  "Return the route and group for request PATH, or nil if not found."
  (let ((path (string-remove-suffix "/" path)))
    (cond
     ((equal path "/leaf-browser") '(home))
     ((equal path "/leaf-browser/ajax/status") '(status))
     ((equal path "/leaf-browser/info") '(info))
     ((equal path "/leaf-browser/loadpath") '(loadpath))
     ((equal path "/leaf-browser/playground") '(playground))
     ((equal path "/leaf-browser/ajax") '(ajax))
     ((string-prefix-p "/leaf-browser/group/" path)
      (let* ((name (decode-coding-string
                    (url-unhex-string
                     (string-remove-prefix "/leaf-browser/group/" path))
                    'utf-8))
             (group (intern-soft name)))
        (when (and group
                   (or (get group 'custom-group)
                       (get group 'group-documentation)
                       (get group 'custom-loads)
                       (cl-find group leaf-browser--forms :key #'cadr)))
          (list 'group group)))))))

(defun leaf-browser--filter-groups (groups query)
  "Return GROUPS whose names contain QUERY, ignoring case."
  (if (string-empty-p query)
      groups
    (let ((needle (regexp-quote (downcase query)))
          (case-fold-search nil))
      (cl-remove-if-not (lambda (group)
                          (string-match-p needle (downcase (symbol-name group))))
                        groups))))

(defun leaf-browser--send (proc request status mime body)
  "Send STATUS and MIME for BODY to PROC, honoring HEAD in REQUEST.
BODY is an octet string (encode Unicode before passing it here)."
  ;; simple-httpd sends every buffer body even for HEAD.  Write the
  ;; response here so both methods advertise the same byte length.
  (process-send-string
   proc
   (concat
    (format "HTTP/1.1 %d %s\r\n" status (cdr (assq status httpd-status-codes)))
    (format "Date: %s\r\n" (httpd-date-string))
    (format "Content-Type: %s\r\nContent-Length: %d\r\n" mime (length body))
    "Cache-Control: no-store\r\n"
    "X-Content-Type-Options: nosniff\r\n"
    "Referrer-Policy: no-referrer\r\n"
    (format "Content-Security-Policy: %s\r\n" leaf-browser--content-policy)
    "Connection: close\r\n"
    (when (= status 405) "Allow: GET, HEAD\r\n")
    "\r\n"))
  (unless (equal (caar request) "HEAD")
    (process-send-string proc body))
  (process-send-eof proc))

(defun leaf-browser--send-error (proc request status)
  "Send a generic error to PROC for the given REQUEST and STATUS."
  (leaf-browser--send proc request status "text/plain; charset=utf-8"
                      (concat (cdr (assq status httpd-status-codes)) "\n")))

(defun leaf-browser--serve-page (proc path query request)
  "Send a leaf-browser page to PROC for PATH, QUERY and REQUEST."
  (let ((status (leaf-browser--request-error request)))
    (cond
     (status (leaf-browser--send-error proc request status))
     ((eq (car (leaf-browser--page path)) 'status)
      (leaf-browser--send
       proc request 200 "application/json; charset=utf-8"
       (encode-coding-string
        (json-serialize '((status . "ok") (message . "HTTP request received.")))
        'utf-8)))
     (t
      (let* ((leaf-browser--forms
              (when (or (member path '("/leaf-browser" "/leaf-browser/"))
                        (string-prefix-p "/leaf-browser/group/" path))
                (leaf-browser--leaf-forms)))
             (page (leaf-browser--page path)))
        (if (not page)
            (leaf-browser--send-error proc request 404)
          (setq leaf-browser-httpd-query query)
          (let ((html (condition-case nil
                          (leaf-browser--render path query request (car page) (cadr page))
                        (error nil))))
            (if html
                (leaf-browser--send proc request 200 "text/html; charset=utf-8"
                                    (encode-coding-string html 'utf-8))
              (leaf-browser--send-error proc request 500)))))))))

(defconst leaf-browser--assets
  '(("main.css" . "text/css; charset=utf-8")
    ("main.js" . "text/javascript; charset=utf-8")
    ("splash.svg" . "image/svg+xml"))
  "Allowlisted static file names and their response types.")

(defun leaf-browser--serve-asset (proc path _query request)
  "Send the static asset at PATH to PROC for REQUEST."
  (let* ((status (leaf-browser--request-error request))
         (name (string-remove-prefix "/leaf-browser/sources/" path))
         (mime (cdr (assoc name leaf-browser--assets))))
    (cond
     (status (leaf-browser--send-error proc request status))
     ((not mime) (leaf-browser--send-error proc request 404))
     (t
      (let ((asset (expand-file-name (concat "sources/" name) leaf-browser-root-dir)))
        (if (and (file-regular-p asset) (file-readable-p asset))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally asset)
              (leaf-browser--send proc request 200 mime (buffer-string)))
          (leaf-browser--send-error proc request 404)))))))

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
