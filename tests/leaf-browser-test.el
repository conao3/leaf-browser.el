;;; leaf-browser-test.el ---                          -*- lexical-binding: t; -*-

;; Copyright (C) 2018  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/leaf-browser.el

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

;;

;;; Code:
(require 'buttercup)
(require 'leaf-browser)

(defgroup leaf-browser-test-orchard nil
  "Test the orchard browser."
  :group 'emacs)

(defgroup leaf-browser-test-display nil
  "Test the child group."
  :group 'leaf-browser-test-orchard)

(defcustom leaf-browser-test-label "樹木 & <seed>"
  "Name to display in the test orchard."
  :type 'string
  :group 'leaf-browser-test-orchard)

(defun leaf-browser-test--request (path &optional method)
  "Return the decoded HTTP response for PATH and METHOD."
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
           (format "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n\r\n"
                   (or method "GET") path port))
          (while (and (process-live-p client) (< (float-time) deadline))
            (accept-process-output nil 0.05))
          (decode-coding-string response 'utf-8))
      (when (process-live-p client)
        (delete-process client)))))

(describe "Reading the Emacs configuration"
  (it "finds actual leaf forms in order without running the file"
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
            (expect (leaf-browser--leaf-forms)
                    :to-equal '((leaf orchard :custom ((label . "樹木")))
                                (leaf trees :config (leaf plums))
                                (leaf plums)))
            (expect leaf-browser-test-label :to-equal "unchanged"))
        (delete-file file))))

  (it "uses the init file and tolerates a missing file"
    (let ((user-init-file (make-temp-file "leaf-browser-init" nil ".el"))
          (leaf-browser-configuration-files nil))
      (unwind-protect
          (progn
            (with-temp-file user-init-file (insert "(leaf orchard)"))
            (expect (leaf-browser--leaf-forms) :to-equal '((leaf orchard)))
            (delete-file user-init-file)
            (expect (leaf-browser--leaf-forms) :to-be nil))
        (when (file-exists-p user-init-file)
          (delete-file user-init-file))))))

(describe "Serving the browser over HTTP"
  :var (saved-settings)
  (before-each
    (setq saved-settings (list httpd-port httpd-host httpd-ip-family
                               leaf-browser-configuration-files user-init-file)
          httpd-port 0
          httpd-host nil
          httpd-ip-family 'ipv4
          leaf-browser-configuration-files nil
          user-init-file nil))

  (after-each
    (leaf-browser-close)
    (httpd-stop)
    (setq httpd-port (nth 0 saved-settings)
          httpd-host (nth 1 saved-settings)
          httpd-ip-family (nth 2 saved-settings)
          leaf-browser-configuration-files (nth 3 saved-settings)
          user-init-file (nth 4 saved-settings)))

  (it "serves the homepage, a real declaration, child navigation and current values"
    (let* ((file (make-temp-file "leaf-browser-test" nil ".el"))
           (leaf-browser-configuration-files (list file)))
      (unwind-protect
          (progn
            (with-temp-file file
              (insert "(leaf leaf-browser-test-orchard :doc \"Orchard fixture\")"))
            (leaf-browser-open)
            (let ((home (leaf-browser-test--request "/leaf-browser/"))
                  (group (leaf-browser-test--request "/leaf-browser/group/leaf-browser-test-orchard")))
              (expect home :to-match "^HTTP/1.1 200")
              (expect home :to-match "/leaf-browser/group/leaf-browser-test-orchard")
              (expect group :to-match "^HTTP/1.1 200")
              (expect group :to-match "Orchard fixture")
              (expect group :to-match "樹木 &amp; &lt;seed&gt;")
              (expect group :to-match "/leaf-browser/group/leaf-browser-test-display")))
        (delete-file file))))

  (it "serves static assets and returns appropriate statuses for unavailable routes"
    (leaf-browser-open)
    (let ((css (leaf-browser-test--request "/leaf-browser/sources/main.css")))
      (expect css :to-match "^HTTP/1.1 200")
      (expect css :to-match "Content-Type: text/css"))
    (expect (leaf-browser-test--request "/leaf-browser/unknown") :to-match "^HTTP/1.1 404")
    (expect (leaf-browser-test--request "/leaf-browser/sources/missing.css")
            :to-match "^HTTP/1.1 404")
    (expect (leaf-browser-test--request "/leaf-browser" "POST") :to-match "^HTTP/1.1 405"))

  (it "opens idempotently and releases the owned listener and its clients"
    (let* ((url (leaf-browser-open))
           (server (get-process "httpd"))
           (port (process-contact server :service))
           (client (make-network-process :name "leaf-browser-test-idle"
                                         :host "127.0.0.1" :service port
                                         :family 'ipv4 :noquery t)))
      (unwind-protect
          (progn
            (accept-process-output nil 0.05)
            (expect (leaf-browser--local-listener-p server) :to-be-truthy)
            (expect (leaf-browser-open) :to-equal url)
            (expect (get-process "httpd") :to-be server)
            (leaf-browser-close)
            (expect (httpd-running-p) :to-be nil)
            (accept-process-output client 0.25)
            (expect (process-live-p client) :to-be nil)
            (let ((httpd-port port))
              (expect (leaf-browser-open) :to-equal url)))
        (delete-process client))))

  (it "keeps an existing loopback HTTP server running when closed"
    (let ((httpd-host "127.0.0.1"))
      (httpd-start))
    (let ((server (get-process "httpd")))
      (leaf-browser-open)
      (expect (leaf-browser-test--request "/leaf-browser") :to-match "^HTTP/1.1 200")
      (leaf-browser-close)
      (expect (get-process "httpd") :to-be server)
      (expect (leaf-browser-test--request "/leaf-browser") :to-match "^HTTP/1.1 404")))

  (it "does not attach to an existing non-loopback listener"
    (let ((httpd-host "0.0.0.0"))
      (httpd-start))
    (expect (leaf-browser-open) :to-throw 'user-error)
    (expect (httpd-running-p) :to-be-truthy)))

;;; leaf-browser-test.el ends here
