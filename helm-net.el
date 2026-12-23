;;; helm-net.el --- helm browse url and search web. -*- lexical-binding: t -*-

;; Copyright (C) 2012 ~ 2026 Thierry Volpiatto

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Code:

(require 'cl-lib)
(require 'helm)
(require 'helm-help)
(require 'url)
(require 'xml)
(require 'browse-url)

(declare-function helm-comp-read "helm-mode")


(defgroup helm-net nil
  "Net related applications and libraries for Helm."
  :group 'helm)

(defcustom helm-google-suggest-default-browser-function nil
  "The browse url function you prefer to use with Google suggest.
When nil, use the first browser function available
See `helm-browse-url-default-browser-alist'."
  :group 'helm-net
  :type 'symbol)

(defcustom helm-home-url "https://www.google.com"
  "Default url to use as home url."
  :group 'helm-net
  :type 'string)

(defcustom helm-surfraw-default-browser-function nil
  "The browse url function you prefer to use with surfraw.
When nil, fallback to `browse-url-browser-function'."
  :group 'helm-net
  :type 'symbol)

(defcustom helm-google-suggest-url
  "https://encrypted.google.com/complete/search?output=toolbar&q=%s"
  "URL used for looking up Google suggestions.
This is a format string, don't forget the `%s'."
  :type 'string
  :group 'helm-net)

(defcustom helm-google-suggest-search-url
  "https://encrypted.google.com/search?ie=utf-8&oe=utf-8&q=%s"
  "URL used for Google searching.
This is a format string, don't forget the `%s'."
  :type 'string
  :group 'helm-net)

(defvaralias 'helm-google-suggest-use-curl-p 'helm-net-prefer-curl)
(make-obsolete-variable 'helm-google-suggest-use-curl-p 'helm-net-prefer-curl "1.7.7")

(defcustom helm-net-prefer-curl nil
  "When non--nil use CURL external program to fetch data.
Otherwise `url-retrieve-synchronously' is used."
  :type 'boolean
  :group 'helm-net)

(defcustom helm-surfraw-duckduckgo-url
  "https://duckduckgo.com/lite/?q=%s&kp=1"
  "The Duckduckgo url.
This is a format string, don't forget the `%s'.
If you have personal settings saved on duckduckgo you should have
a personal url, see your settings on duckduckgo."
  :type 'string
  :group 'helm-net)

(defcustom helm-search-suggest-action-wikipedia-url
  "https://en.wikipedia.org/wiki/Special:Search?search=%s"
  "The Wikipedia search url.
This is a format string, don't forget the `%s'."
  :type 'string
  :group 'helm-net)

(defcustom helm-search-suggest-action-youtube-url
  "https://www.youtube.com/results?aq=f&search_query=%s"
  "The Youtube search url.
This is a format string, don't forget the `%s'."
  :type 'string
  :group 'helm-net)

(defcustom helm-search-suggest-action-imdb-url
  "http://www.imdb.com/find?s=all&q=%s"
  "The IMDb search url.
This is a format string, don't forget the `%s'."
  :type 'string
  :group 'helm-net)

(defcustom helm-search-suggest-action-google-maps-url
  "https://maps.google.com/maps?f=q&source=s_q&q=%s"
  "The Google Maps search url.
This is a format string, don't forget the `%s'."
  :type 'string
  :group 'helm-net)

(defcustom helm-search-suggest-action-google-news-url
  "https://www.google.com/search?safe=off&prmd=nvlifd&source=lnms&tbs=nws:1&q=%s"
  "The Google News search url.
This is a format string, don't forget the `%s'."
  :type 'string
  :group 'helm-net)

(defcustom helm-google-suggest-actions
  (helm-make-actions
   "Google Search" 'helm-google-suggest-action
   "Wikipedia" (lambda (candidate)
                 (helm-search-suggest-perform-additional-action
                  helm-search-suggest-action-wikipedia-url
                  candidate))
   "Youtube" (lambda (candidate)
               (helm-search-suggest-perform-additional-action
                helm-search-suggest-action-youtube-url
                candidate))
   "IMDb" (lambda (candidate)
            (helm-search-suggest-perform-additional-action
             helm-search-suggest-action-imdb-url
             candidate))
   "Google Maps" (lambda (candidate)
                   (helm-search-suggest-perform-additional-action
                    helm-search-suggest-action-google-maps-url
                    candidate))
   "Google News" (lambda (candidate)
                   (helm-search-suggest-perform-additional-action
                    helm-search-suggest-action-google-news-url
                    candidate)))
  "List of actions for google suggest sources."
  :group 'helm-net
  :type '(alist :key-type string :value-type function))

(defcustom helm-browse-url-firefox-new-window "--new-tab"
  "Allow choosing to browse url in new window or new tab.
Can be \"--new-tab\" (default), \"--new-window\" or \"--private-window\"."
  :group 'helm-net
  :type '(radio
          (const :tag "New tab" "--new-tab")
          (const :tag "New window" "--new-window")
          (const :tag "New private window" "--private-window")))

(defcustom helm-net-curl-switches '("-sS" "-i" "-L" "--http1.1" "--compressed")
  "Arguments list passed to curl when using `helm-net-prefer-curl'."
  :group 'helm-net
  :type '(repeat string))

;;; Additional actions for search suggestions
;;
;;
;; Internal
(defvar helm-net-curl-log-file (expand-file-name "helm-curl.log" user-emacs-directory))
(defun helm-search-suggest-perform-additional-action (url query)
  "Perform the search via URL using QUERY as input."
  (browse-url (format url (url-hexify-string query))))

(defun helm-net--url-retrieve-sync (request parser)
  (if helm-net-prefer-curl
      (with-temp-buffer
        ;; The default arguments used in `helm-net-curl-switches' should ensure
        ;; a similar output as `url-retrieve'. This allows the PARSER working
        ;; with both `url-retrieve' and `curl'.
        (apply #'call-process "curl"
               nil `(t ,helm-net-curl-log-file) nil
               (append helm-net-curl-switches (list request)))
        (encode-coding-region
         (point-min) (point-max)
         (select-safe-coding-system (point-min) (point-max)))
        (goto-char (point-min))
        (while (re-search-forward "$" nil t)
          (replace-match ""))
        (funcall parser))
      (with-current-buffer (url-retrieve-synchronously request)
        (funcall parser))))


;;; Google Suggestions
;;
;;
(defun helm-google-suggest-parser ()
  (cl-loop
   with result-alist = (xml-get-children
                        (car (xml-parse-region
                              (point-min) (point-max)))
                        'CompleteSuggestion)
   for i in result-alist collect
   (cdr (cl-caadr (assq 'suggestion i)))))

(defun helm-google-suggest-fetch (input)
  "Fetch suggestions for INPUT from XML buffer."
  (let ((request (format helm-google-suggest-url
                         (url-hexify-string input))))
    (helm-net--url-retrieve-sync
     request #'helm-google-suggest-parser)))

(defun helm-google-suggest-set-candidates (&optional request-prefix)
  "Set candidates with result and number of Google results found."
  (let ((suggestions (helm-google-suggest-fetch
                      (or (and request-prefix
                               (concat request-prefix
                                       " " helm-pattern))
                          helm-pattern))))
    (if (member helm-pattern suggestions)
        suggestions
        ;; if there is no suggestion exactly matching the input then
        ;; prepend a Search on Google item to the list
        (append
         suggestions
         (list (cons (format "Search for '%s' on Google" helm-input)
                     helm-input))))))

(defun helm-google-suggest-action (candidate)
  "Default action to jump to a Google suggested candidate."
  (let ((arg (format helm-google-suggest-search-url
                     (url-hexify-string candidate))))
    (helm-aif helm-google-suggest-default-browser-function
        (funcall it arg)
      (helm-browse-url arg))))

(defvar helm-google-suggest-default-function
  'helm-google-suggest-set-candidates
  "Default function to use in `helm-google-suggest'.")

(defvar helm-source-google-suggest
  (helm-build-sync-source "Google Suggest"
    :candidates (lambda ()
                  (funcall helm-google-suggest-default-function))
    :action 'helm-google-suggest-actions
    :match-dynamic t
    :keymap 'helm-map
    :requires-pattern 3))


;;; Duckduckgo suggestions
;;
(defvar helm--duckduckgo-suggestions-cache (make-hash-table :test 'equal))
(defvar helm-duckduckgo-suggestions-url "https://duckduckgo.com/ac/?q=%s&type=list"
  "The url to get suggestions provided by duckduckgo API.
Its free and no API key is needed.")

(defun helm-net-duckduckgo-parse-suggestions ()
  "Parse duckduckgo suggestions and return a list of candidates.
Each list once fetched is cached in `helm--duckduckgo-suggestions-cache'."
  (goto-char (point-min))
  (when (re-search-forward "^$" nil t)
    (forward-line 1)
    (puthash helm-pattern
             (helm-fast-remove-dups
              (helm-flatten-list
               ;; The result is a vector like:
               ;; ["foo" ["bar" "baz"]] where "foo" is the query and the
               ;; next vector contains the results.
               (json-parse-string
                (buffer-substring (pos-bol) (pos-eol))))
              :test 'equal)
             helm--duckduckgo-suggestions-cache)))

(defun helm-net-get-duckduckgo-suggestions (&optional pattern)
  "Get duckduckgo suggestions from `helm-duckduckgo-suggestions-url'.
PATTERN is only here for debugging purpose."
  (unless pattern (setq pattern helm-pattern))
  (unless (string= pattern "")
    (or (gethash pattern helm--duckduckgo-suggestions-cache)
        (let ((buf (ignore-errors
                     (url-retrieve-synchronously
                      (format helm-duckduckgo-suggestions-url
                              (url-hexify-string pattern))
                      nil t 2))))
          (when buf
            (with-current-buffer buf
              (when (> (point-max) (point-min))
                (helm-net-duckduckgo-parse-suggestions)))))
        (list pattern))))

(defvar helm-source-duckduckgo-suggestions
  (helm-build-sync-source "duckduckgo suggestions"
    :candidates #'helm-net-get-duckduckgo-suggestions
    :match-dynamic t
    :requires-pattern 3
    :action (lambda (candidate)
              (helm-browse-url
               (format helm-surfraw-duckduckgo-url
                       (url-hexify-string candidate)))))
  "Helm source for DuckDuckGo suggestions.")

;;; Web browser functions.
;;
;;
;; If default setting of `w3m-command' is not
;; what you want and you modify it, you will have to reeval
;; also `helm-browse-url-default-browser-alist'.

(defvar helm-browse-url-chromium-program "chromium")
(defvar helm-browse-url-brave-program "brave")
(defvar helm-browse-url-mullvad-program "mullvad")
(defvar helm-browse-url-uzbl-program "uzbl")
(defvar helm-browse-url-nyxt-program "nyxt")
(defvar helm-browse-url-conkeror-program "conkeror")
(defvar helm-browse-url-opera-program "opera")
(defvar helm-browse-url-w3m-program (or (and (boundp 'w3m-command) w3m-command)
                                        (executable-find "w3m")))
(defvar helm-browse-url-default-browser-alist
  '((helm-browse-url-w3m-program . w3m-browse-url)
    (browse-url-firefox-program . browse-url-firefox)
    (helm-browse-url-chromium-program . helm-browse-url-chromium)
    (helm-browse-url-brave-program . helm-browse-url-brave)
    (helm-browse-url-mullvad-program . helm-browse-url-mullvad)
    (helm-browse-url-conkeror-program . helm-browse-url-conkeror)
    (helm-browse-url-opera-program . helm-browse-url-opera)
    (helm-browse-url-uzbl-program . helm-browse-url-uzbl)
    (helm-browse-url-nyxt-program . helm-browse-url-nyxt)
    (browse-url-kde-program . browse-url-kde)
    (browse-url-gnome-moz-program . browse-url-gnome-moz)
    (browse-url-mozilla-program . browse-url-mozilla)
    (browse-url-galeon-program . browse-url-galeon)
    (browse-url-netscape-program . browse-url-netscape)
    (browse-url-xterm-program . browse-url-text-xterm)
    ("emacs" . eww-browse-url))
  "Alist of (browse_url_variable . function) to try to find a suitable url browser.")

(defun helm-generic-browser (url cmd-name &rest args)
  "Browse URL with NAME browser."
  (let ((proc (concat cmd-name " " url)))
    (message "Starting %s..." cmd-name)
    (apply 'start-process proc nil cmd-name
           (append args (list url)))
    (set-process-sentinel
     (get-process proc)
     (lambda (process event)
         (when (string= event "finished\n")
           (message "%s process %s" process event))))))

(defun helm-browse-url-detached (cmd url &optional new-tab)
  "Browse URL with browser CMD and detach it from Emacs.

NEW-TAB is the command line argument supported by CMD e.g. \"--new-tab\".

So when you quit Emacs you can keep your browser session open and
not be prompted to kill the browser process.

NOTE: Probably not supported on some systems (e.g., Windows)."
  (setq url (browse-url-encode-url url))
  (setq new-tab (if (stringp new-tab)
                       (concat " " (replace-regexp-in-string
                                    " " "" new-tab))
                     ""))
  (let ((process-environment (browse-url-process-environment)))
    (call-process-shell-command
     (format "(%s%s %s &)" cmd new-tab (shell-quote-argument url)))))

(defun helm--browse-url-with-browser (browser var url &optional detached)
  "Browse URL with browser BROWSER."
  (let ((exe (helm-executable-find browser var))
        (fn (if detached #'helm-browse-url-detached #'helm-generic-browser)))
    (cl-assert exe nil "couldn't find %s executable"
               (symbol-value var))
    (funcall fn exe url)))

;;;###autoload
(defun helm-browse-url-firefox (url &optional _ignore)
  "Same as `browse-url-firefox' but detach from Emacs.

So when you quit Emacs you can keep your Firefox session open and
not be prompted to kill the Firefox process.

NOTE: Probably not supported on some systems (e.g., Windows)."
  (interactive (list (read-string "URL: " (browse-url-url-at-point))
                     nil))
  (helm--browse-url-with-browser
   browse-url-firefox-program 'browse-url-firefox-program url t))

;;;###autoload
(defun helm-browse-url-opera (url &optional _ignore)
  "Browse URL with Opera browser and detach from Emacs.

So when you quit Emacs you can keep your Opera session open and
not be prompted to kill the Opera process.

NOTE: Probably not supported on some systems (e.g., Windows)."
  (interactive (list (read-string "URL: " (browse-url-url-at-point))
                     nil))
  (helm--browse-url-with-browser
   helm-browse-url-opera-program 'helm-browse-url-opera-program url t))

;;;###autoload
(defun helm-browse-url-chromium (url &optional _ignore)
  "Same as `browse-url-chromium' but detach from emacs.

So when you quit Emacs you can keep your Chromium session open and
not be prompted to kill the Chromium process.

NOTE: Probably not supported on some systems (e.g., Windows)."
  (interactive (list (read-string "URL: " (browse-url-url-at-point))
                     nil))
  (helm--browse-url-with-browser
   helm-browse-url-chromium-program 'helm-browse-url-chromium-program url t))

;;;###autoload
(defun helm-browse-url-brave (url &optional _ignore)
  "Browse URL with Brave browser and detach from emacs.

Brave browser executable is determined by `helm-browse-url-brave-program'.

So when you quit Emacs you can keep your Brave session open and
not be prompted to kill the Brave process.

NOTE: Probably not supported on some systems (e.g., Windows)."
  (interactive (list (read-string "URL: " (browse-url-url-at-point))
                     nil))
  (helm--browse-url-with-browser
   helm-browse-url-brave-program 'helm-browse-url-brave-program url t))

;;;###autoload
(defun helm-browse-url-mullvad (url &optional _ignore)
  "Browse URL with Mullvad browser and detach from emacs.

Brave browser executable is determined by `helm-browse-url-mullvad-program'.

So when you quit Emacs you can keep your Mullvad session open and
not be prompted to kill the Mullvad process.

NOTE: Probably not supported on some systems (e.g., Windows)."
  (interactive (list (read-string "URL: " (browse-url-url-at-point))
                     nil))
  (helm--browse-url-with-browser
   helm-browse-url-mullvad-program 'helm-browse-url-mullvad-program url t))

;;;###autoload
(defun helm-browse-url-uzbl (url &optional _ignore)
  "Browse URL with uzbl browser."
  (interactive "sURL: ")
  (helm--browse-url-with-browser
   helm-browse-url-uzbl-program 'helm-browse-url-uzbl-program url))

;;;###autoload
(defun helm-browse-url-conkeror (url &optional _ignore)
  "Browse URL with conkeror browser."
  (interactive "sURL: ")
  (helm--browse-url-with-browser
   helm-browse-url-conkeror-program 'helm-browse-url-conkeror-program url))

;;;###autoload
(defun helm-browse-url-nyxt (url &optional _ignore)
  "Browse URL with nyxt browser."
  (interactive "sURL: ")
  (helm--browse-url-with-browser
   helm-browse-url-nyxt-program 'helm-browse-url-nyxt-program url))

(defun helm-browse-url-default-browser (url &rest args)
  "Find the first available browser and ask it to load URL."
  (let ((default-browser-fn
         (cl-loop for (var . fn) in helm-browse-url-default-browser-alist
                  for exe = (if (stringp var)
                                var
                              (and (boundp var) (symbol-value var)))
                  thereis (and exe (helm-executable-find exe var)
                               (fboundp fn) fn))))
    (if default-browser-fn
        (apply default-browser-fn url args)
      (error "No usable browser found"))))

(defun helm-browse-url (url &rest args)
  "Default command to browse URL."
  (if browse-url-browser-function
      (browse-url url args)
    (helm-browse-url-default-browser url args)))


;;; Surfraw
;;
;; Need external program surfraw.
;; <http://surfraw.alioth.debian.org/>

;; Internal
(defvar helm-surfraw-engines-history nil)
(defvar helm-surfraw-input-history nil)
(defvar helm-surfraw--elvi-cache nil)

(defun helm-build-elvi-list ()
  "Return list of all engines and descriptions handled by surfraw."
  (or helm-surfraw--elvi-cache
      (setq helm-surfraw--elvi-cache
            (cdr (with-temp-buffer
                   (call-process "surfraw" nil t nil "-elvi")
                   (split-string (buffer-string) "\n"))))))

;;;###autoload
(defun helm-surfraw (pattern engine)
  "Preconfigured `helm' to search PATTERN with search ENGINE."
  (interactive
   (list
    (let* ((default (if (use-region-p)
                        (buffer-substring-no-properties
                         (region-beginning) (region-end))
                      (thing-at-point 'symbol)))
           (prompt (if default
                       (format "SearchFor (default %s): " default)
                     "SearchFor: ")))
      (read-string prompt nil 'helm-surfraw-input-history default))
    (helm-comp-read
     "Engine: "
     (helm-build-elvi-list)
     :must-match t
     :name "Surfraw Search Engines"
     :history 'helm-surfraw-engines-history)))
  (let* ((engine-nodesc (car (split-string engine)))
         (url (if (string= engine-nodesc "duckduckgo")
                  ;; "sr duckduckgo -p foo" is broken, workaround.
                  (format helm-surfraw-duckduckgo-url
                          (url-hexify-string pattern))
                (with-temp-buffer
                  (apply 'call-process "surfraw" nil t nil
                         (append  (list engine-nodesc "-p") (split-string pattern)))
                  (replace-regexp-in-string
                   "\n" "" (buffer-string)))))
         (browse-url-browser-function (or helm-surfraw-default-browser-function
                                          browse-url-browser-function)))
    (if (string= engine-nodesc "W")
        (helm-browse-url helm-home-url)
      (helm-browse-url url))))

;;;###autoload
(defun helm-google-suggest ()
  "Preconfigured `helm' for Google search with Google suggest."
  (interactive)
  (helm :sources 'helm-source-google-suggest :buffer "*helm google*"))

(provide 'helm-net)

;;; helm-net.el ends here
