;;; leaf-browser-test.el --- Tests for leaf-browser  -*- lexical-binding: t; -*-

;; Copyright (C) 2018  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/leaf-browser.el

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

;;

;;; Code:
(require 'ert)
(require 'leaf-browser)

(defgroup leaf-browser-test-orchard nil
  "Test the orchard browser."
  :group 'emacs)

(defgroup leaf-browser-tests-extra nil
  "An unrelated test group."
  :group 'emacs)

(defgroup leaf-browser-test-display nil
  "Test the child group."
  :group 'leaf-browser-test-orchard)

(defcustom leaf-browser-test-label "樹木 & <seed>"
  "Name to display in the test orchard."
  :type 'string
  :group 'leaf-browser-test-orchard)


(defmacro leaf-browser-test--with-session (&rest body)
  "Evaluate BODY with an isolated, loopback-only session."
  (declare (indent 0) (debug t))
  `(let ((httpd-port 0)
          (httpd-host "127.0.0.1")
          (httpd-ip-family 'ipv4)
          (leaf-browser-configuration-files nil)
          (user-init-file nil))
      (unwind-protect
          (progn ,@body)
        (leaf-browser-close)
        (httpd-stop))))

(defun leaf-browser-test--request (path &optional method headers)
  "Return raw HTTP response bytes for PATH and METHOD.
HEADERS is an optional function of the server port returning header lines."
  (let* ((port (process-contact (get-process "httpd") :service))
         (response "")
         (client (make-network-process
                  :name "leaf-browser-test"
                  :host "127.0.0.1" :service port :family 'ipv4
                  :coding 'binary :noquery t
                  :filter (lambda (_ chunk)
                            (setq response (concat response chunk)))
                  :sentinel #'ignore))
         (deadline (+ (float-time) 5)))
    (unwind-protect
        (progn
          (process-send-string
           client
           (format "%s %s HTTP/1.1\r\n%sConnection: close\r\n\r\n"
                   (or method "GET") path
                   (if headers (funcall headers port)
                     (format "Host: 127.0.0.1:%d\r\n" port))))
          (while (and (process-live-p client) (< (float-time) deadline))
            (accept-process-output nil 0.005))
          (should-not (process-live-p client))
          response)
      (when (process-live-p client)
        (delete-process client)))))

(defun leaf-browser-test--response-parts (response)
  "Return the headers and raw body of RESPONSE."
  (let ((boundary (string-match "\r\n\r\n" response)))
    (should boundary)
    (list (substring response 0 boundary) (substring response (+ boundary 4)))))

(defun leaf-browser-test--contains (needle haystack)
  "Return non-nil if HAYSTACK contains literal NEEDLE."
  (string-match-p (regexp-quote needle) haystack))

(defun leaf-browser-test--content-length (headers)
  "Return Content-Length parsed from HEADERS."
  (should (string-match "Content-Length: \\([0-9]+\\)" headers))
  (string-to-number (match-string 1 headers)))

(ert-deftest leaf-browser-test-read-configuration ()
  (let* ((file (make-temp-file "leaf-browser-test" nil ".el"))
         (leaf-browser-configuration-files (list file))
         (leaf-browser-test-label "unchanged"))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";; (leaf fake-comment)\n"
                    "'(leaf fake-quoted)\n"
                    "`(leaf fake-backquoted)\n"
                    "(setq leaf-browser-test-label \"modified\")\n"
                    "(when nil (leaf orchard :custom ((label . \"樹木\"))))\n"
                    "(leaf trees :config (leaf plums))\n"
                    "(leaf incomplete"))
          (should (equal (leaf-browser--leaf-forms)
                         '((leaf orchard :custom ((label . "樹木")))
                           (leaf trees :config (leaf plums))
                           (leaf plums))))
          (should (equal leaf-browser-test-label "unchanged")))
      (delete-file file))))

(ert-deftest leaf-browser-test-fallback-to-init-file ()
  (let ((user-init-file (make-temp-file "leaf-browser-init" nil ".el"))
        (leaf-browser-configuration-files nil))
    (unwind-protect
        (progn
          (with-temp-file user-init-file (insert "(leaf orchard)"))
          (should (equal (leaf-browser--leaf-forms) '((leaf orchard))))
          (delete-file user-init-file)
          (should-not (leaf-browser--leaf-forms)))
      (when (file-exists-p user-init-file)
        (delete-file user-init-file)))))

(ert-deftest leaf-browser-test-home-and-custom-group ()
  (leaf-browser-test--with-session
    (let* ((file (make-temp-file "leaf-browser-test" nil ".el"))
           (leaf-browser-configuration-files (list file)))
      (unwind-protect
          (progn
            (with-temp-file file
              (insert "(leaf leaf-browser-test-orchard :doc \"Orchard <label>\")"))
            (leaf-browser-open)
            (let ((home (leaf-browser-test--request "/leaf-browser/"))
                  (group (decode-coding-string
                          (leaf-browser-test--request
                           "/leaf-browser/group/leaf-browser-test-orchard") 'utf-8)))
              (should (string-prefix-p "HTTP/1.1 200" home))
              (should (leaf-browser-test--contains "/leaf-browser/group/leaf-browser-test-orchard" home))
              (should (string-prefix-p "HTTP/1.1 200" group))
              (should (leaf-browser-test--contains "Orchard &lt;label&gt;" group))
              (should (leaf-browser-test--contains "樹木 &amp; &lt;seed&gt;" group))
              (should (leaf-browser-test--contains "/leaf-browser/group/leaf-browser-test-display" group))))
        (delete-file file)))))

(ert-deftest leaf-browser-test-encoded-group-routes ()
  (leaf-browser-test--with-session
    (let* ((file (make-temp-file "leaf-browser-test" nil ".el"))
           (leaf-browser-configuration-files (list file)))
      (unwind-protect
          (progn
            (with-temp-file file
              (insert "(leaf nil)\n"
                      "(leaf dired+ :doc \"Plus <group>\")\n"
                      "(leaf 樹木 :doc \"UTF-8 <group>\")\n"))
            (leaf-browser-open)
            (let* ((home (decode-coding-string
                          (leaf-browser-test--request "/leaf-browser") 'utf-8))
                   (plus-path (concat "/leaf-browser/group/" (url-hexify-string "dired+")))
                   (utf8-path (concat "/leaf-browser/group/" (url-hexify-string "樹木")))
                   (plus (decode-coding-string
                          (leaf-browser-test--request plus-path) 'utf-8))
                   (utf8 (decode-coding-string
                          (leaf-browser-test--request utf8-path) 'utf-8)))
              (should-not (leaf-browser-test--contains "/leaf-browser/group/nil\"" home))
              (should (leaf-browser-test--contains plus-path home))
              (should (leaf-browser-test--contains utf8-path home))
              (should (string-prefix-p "HTTP/1.1 200" plus))
              (should (leaf-browser-test--contains "Plus &lt;group&gt;" plus))
              (should (string-prefix-p "HTTP/1.1 200" utf8))
              (should (leaf-browser-test--contains "UTF-8 &lt;group&gt;" utf8))))
        (delete-file file)))))

(ert-deftest leaf-browser-test-groups-filter-as-literal-text ()
  (should (equal (leaf-browser--filter-groups '(apple Red.Apple RedXApple cherries) "red.")
                 '(Red.Apple)))
  (leaf-browser-test--with-session
    (leaf-browser-open)
    (let ((matched (leaf-browser-test--request "/leaf-browser?q=ORCHARD"))
          (empty (leaf-browser-test--request "/leaf-browser?q=%22%3Ctag%3E%26")))
      (should (string-prefix-p "HTTP/1.1 200" matched))
      (should (leaf-browser-test--contains "/leaf-browser/group/leaf-browser-test-orchard" matched))
      (should-not (leaf-browser-test--contains "/leaf-browser/group/leaf-browser-tests-extra" matched))
      (should (leaf-browser-test--contains "Clear filter" matched))
      (should (leaf-browser-test--contains "No matching groups." empty))
      (should (leaf-browser-test--contains "value=\"&quot;&lt;tag&gt;&amp;\"" empty)))))

(ert-deftest leaf-browser-test-local-assets-and-routes ()
  (leaf-browser-test--with-session
    (leaf-browser-open)
    (let ((home (leaf-browser-test--request "/leaf-browser"))
          (css (leaf-browser-test--request "/leaf-browser/sources/main.css"))
          (svg (leaf-browser-test--request "/leaf-browser/sources/splash.svg")))
      (should (string-prefix-p "HTTP/1.1 200" home))
      (should (leaf-browser-test--contains "frame-ancestors 'none'" home))
      (should (leaf-browser-test--contains "Referrer-Policy: no-referrer" home))
      (should (leaf-browser-test--contains "Cache-Control: no-store" home))
      (should-not (string-match-p "\\(?:src\\|rel=\"stylesheet\" href\\)=\"https?:" home))
      (should (string-prefix-p "HTTP/1.1 200" css))
      (should (leaf-browser-test--contains "Content-Type: text/css" css))
      (should (string-prefix-p "HTTP/1.1 200" svg))
      (should (leaf-browser-test--contains "Content-Type: image/svg+xml" svg)))
    (dolist (route '("info" "loadpath" "playground" "ajax"))
      (should (string-prefix-p "HTTP/1.1 200"
                               (leaf-browser-test--request (concat "/leaf-browser/" route)))))
    (dolist (route '("unknown" "sources/missing.css"))
      (should (string-prefix-p "HTTP/1.1 404"
                               (leaf-browser-test--request (concat "/leaf-browser/" route)))))
    (let ((resp (leaf-browser-test--request "/leaf-browser" "POST")))
      (should (string-prefix-p "HTTP/1.1 405" resp))
      (should (leaf-browser-test--contains "Allow: GET, HEAD" resp)))))

(ert-deftest leaf-browser-test-load-path-tolerates-default-directory-entry ()
  (leaf-browser-test--with-session
    (let ((load-path (append load-path '("/example/<tree>&" nil))))
      (leaf-browser-open)
      (let ((response (leaf-browser-test--request "/leaf-browser/loadpath")))
        (should (string-prefix-p "HTTP/1.1 200" response))
        (should (leaf-browser-test--contains "/example/&lt;tree&gt;&amp;" response))))))

(ert-deftest leaf-browser-test-head-keeps-byte-length-and-omits-body ()
  (leaf-browser-test--with-session
    (leaf-browser-open)
    (dolist (path '("/leaf-browser/group/leaf-browser-test-orchard"
                    "/leaf-browser/sources/main.css" "/leaf-browser/missing"))
      (pcase-let ((`(,get-headers ,get-body)
                   (leaf-browser-test--response-parts (leaf-browser-test--request path)))
                  (`(,head-headers ,head-body)
                   (leaf-browser-test--response-parts (leaf-browser-test--request path "HEAD"))))
        (should (= (length get-body)
                   (leaf-browser-test--content-length get-headers)
                   (leaf-browser-test--content-length head-headers)))
        (should (string-empty-p head-body))
        (should (equal (car (split-string get-headers "\r\n"))
                       (car (split-string head-headers "\r\n"))))))))

(ert-deftest leaf-browser-test-status-json-is-decodable ()
  (leaf-browser-test--with-session
    (leaf-browser-open)
    (pcase-let ((`(,headers ,body)
                 (leaf-browser-test--response-parts
                  (leaf-browser-test--request "/leaf-browser/ajax/status"))))
      (should (string-prefix-p "HTTP/1.1 200" headers))
      (should (leaf-browser-test--contains "Content-Type: application/json; charset=utf-8" headers))
      (let ((result (json-parse-string body :object-type 'alist)))
        (should (equal (alist-get 'status result) "ok"))
        (should (equal (alist-get 'message result) "HTTP request received."))))))

(ert-deftest leaf-browser-test-host-validation ()
  (leaf-browser-test--with-session
    (leaf-browser-open)
    (should (string-prefix-p
             "HTTP/1.1 200"
             (leaf-browser-test--request "/leaf-browser" "GET"
                                         (lambda (p) (format "host: LOCALHOST:%d \r\n" p)))))
    (should (string-prefix-p
             "HTTP/1.1 400"
             (leaf-browser-test--request "/leaf-browser" "GET" (lambda (_) ""))))
    (should (string-prefix-p
             "HTTP/1.1 400"
             (leaf-browser-test--request
              "/leaf-browser" "GET"
              (lambda (p) (format "Host: localhost:%d\r\nHost: localhost:%d\r\n" p p)))))
    (should (string-prefix-p
             "HTTP/1.1 403"
             (leaf-browser-test--request "/leaf-browser" "GET"
                                         (lambda (p) (format "Host: example.invalid:%d\r\n" p)))))))

(ert-deftest leaf-browser-test-open-is-idempotent-and-close-releases-processes ()
  (leaf-browser-test--with-session
    (let* ((url (leaf-browser-open))
           (server (get-process "httpd"))
           (port (process-contact server :service))
           (client (make-network-process :name "leaf-browser-test-idle"
                                         :host "127.0.0.1" :service port
                                         :family 'ipv4 :noquery t)))
      (unwind-protect
          (progn
            (accept-process-output nil 0.05)
            (should (leaf-browser--local-listener-p server))
            (should (equal (leaf-browser-open) url))
            (should (eq (get-process "httpd") server))
            (leaf-browser-close)
            (should-not (httpd-running-p))
            (accept-process-output client 0.25)
            (should-not (process-live-p client))
            (let ((httpd-port port))
              (should (equal (leaf-browser-open) url))))
        (delete-process client)))))

(ert-deftest leaf-browser-test-keeps-existing-loopback-server ()
  (leaf-browser-test--with-session
    (httpd-start)
    (let ((server (get-process "httpd")))
      (leaf-browser-open)
      (should (string-prefix-p "HTTP/1.1 200" (leaf-browser-test--request "/leaf-browser")))
      (leaf-browser-close)
      (should (eq (get-process "httpd") server))
      (should (string-prefix-p "HTTP/1.1 404" (leaf-browser-test--request "/leaf-browser"))))))

(ert-deftest leaf-browser-test-rejects-an-ineligible-listener ()
  (leaf-browser-test--with-session
    (httpd-start)
    (cl-letf (((symbol-function 'leaf-browser--local-listener-p) (lambda (_) nil)))
      (should-error (leaf-browser-open) :type 'user-error))
    (should (httpd-running-p))))

;;; leaf-browser-test.el ends here
