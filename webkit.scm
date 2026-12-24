;;; webkit.scm --- the web itself, in a native WebKit view.
;;
;; browse reads a page: it fetches the html, applies the site's reader and
;; shows the text. webkit is the page itself: the desktop app lays a real
;; WebKit view over the buffer's window, and no site can refuse it as sites
;; refuse a frame. browse's R shows the webkit buffer of its page; webkit's
;; R goes back to the reading.
;;
;; An agent drives a webkit buffer as it drives Chrome, with no extension:
;; webkit-page reads it as numbered elements, webkit-click! and webkit-type!
;; act on a number, and the clicks and keys are native macOS events, which
;; the page takes as the user's. Every call is asynchronous: K gets the
;; answer, or (error TEXT). BUF is a webkit buffer; #f takes the first view.

(domain! 'web)
(effects! '(read))

;; --- the desktop app -------------------------------------------------------

;; the frames the desktop app draws: the shell says so when it connects
;; (EditorLive mount), kept across a reload of this file
(define *web--native-frames*
  (if (boundp '*web--native-frames*) *web--native-frames* '()))

(effects! '(write))

(define (web-native-frame! frame)
  (unless (member frame *web--native-frames*)
    (set! *web--native-frames* (cons frame *web--native-frames*))))

(effects! '(read))

;; webkit-frame? — FRAME, else the selected one, is the desktop app's
(define (webkit-frame? &optional frame)
  (and (member (or frame (selected-frame)) *web--native-frames*) #t))
(public! 'webkit-frame?
  "(webkit-frame? [FRAME]) - #t when FRAME, else the selected frame, is drawn by the desktop app")

;; the desktop app's frame that has a client now, or #f
(define (web--native-frame)
  (find (lambda (f) (> (frame-clients f) 0)) *web--native-frames*))

;; --- the requests ----------------------------------------------------------

(define *web--native-ops*
  (if (boundp '*web--native-ops*) *web--native-ops* '()))
(define *web--native-req*
  (if (boundp '*web--native-req*) *web--native-req* 0))

(effects! '(write external))

;; webkit-op — send OP with the plist ARGS to the desktop app; K gets the
;; parsed answer or (error TEXT)
(define (webkit-op op args k)
  (let ((frame (web--native-frame)))
    (if (not frame)
        (k (list 'error "no desktop app is connected"))
        (begin
          (set! *web--native-req* (+ *web--native-req* 1))
          (let ((req *web--native-req*))
            (set! *web--native-ops* (cons (cons req k) *web--native-ops*))
            (when (= 0 (client-push! frame "native-web-op"
                                     (json-encode (list 'req req 'op op 'args (if (null? args) (list 'none #t) args)))))
              (web-native--reply! req #f "no desktop app is connected")))))))

;; the shell's answer to request REQ (EditorLive native_web_reply)
(define (web-native--reply! req ok value)
  (let ((hit (assv req *web--native-ops*)))
    (when hit
      (set! *web--native-ops* (filter (lambda (p) (not (eqv? (car p) req))) *web--native-ops*))
      ((cdr hit) (if ok (json-parse value) (list 'error value))))))

;; a view finished loading a page (EditorLive native_web_loaded): the buffer
;; follows it, and keeps the address for the next time its window shows
(define (web-native--loaded! buf url title)
  (when (and (buffer-exists? buf) (string? url))
    (buffer-set-locals! buf (list 'web-url url 'webkit-url url 'webkit-title (or title "")))
    ;; a browse page the view left: browse-url names where it is, and the
    ;; reader fetches it when it shows again (web--reader-follow!)
    (let ((was (buffer-local-value 'browse-url buf)))
      (when (and (buffer-local-value 'browse-page buf) was (not (equal? was url)))
        (buffer-set-local! buf 'browse-reader-stale url)
        (buffer-set-local! buf 'browse-url url)
        (web--update-modeline! buf)))))

(define (web--nargs buf . more)
  (append (cond ((and (pair? buf) (eq? (car buf) 'popup)) (list 'view (cadr buf)))
                (buf (list 'buffer buf))
                (else '()))
          more))

;; --- reading the page ------------------------------------------------------

(effects! '(read external))

(define (webkit-views k) (webkit-op "views" '() k))

;; webkit-popups — the windows pages opened, such as a sign-in: (id url)
;; plists. Drive one by passing (list 'popup ID) as BUF.
(define (webkit-popups k) (webkit-op "popups" '() k))

;; webkit-read — K gets a plist: url, title, scroll, height, viewport, text,
;; and elements, each with ref, tag, name and, when they apply, role, type,
;; href, value, checked, disabled, visible
(define (webkit-read buf k) (webkit-op "read" (web--nargs buf) k))

;; webkit-page — the page as text for an agent: title, URL, the numbered
;; elements one per line, then the page text
(define (webkit-page buf k)
  (webkit-read buf
    (lambda (r)
      (if (or (not (pair? r)) (eq? (car r) 'error))
          (k r)
          (k (webkit--page-text r))))))

(effects! '(pure))

(define (webkit--page-text r)
  (let ((line (lambda (e)
                (string-append
                  "[" (number->string (plist-get e 'ref)) "] "
                  (plist-get e 'tag)
                  (let ((t (or (plist-get e 'role) (plist-get e 'type)))) (if t (string-append ":" t) ""))
                  " \"" (or (plist-get e 'name) "") "\""
                  (let ((v (plist-get e 'value))) (if v (string-append " value=\"" v "\"") ""))
                  (if (plist-get e 'checked) " checked" "")
                  (if (plist-get e 'disabled) " disabled" "")
                  (if (plist-get e 'visible) "" " (offscreen)")
                  (let ((h (plist-get e 'href))) (if h (string-append " -> " h) ""))))))
    (string-append
      "# " (or (plist-get r 'title) "") "\n" (or (plist-get r 'url) "") "\n"
      "scroll " (number->string (or (plist-get r 'scroll) 0)) " of " (number->string (or (plist-get r 'height) 0)) "\n\n"
      (string-join (map line (or (plist-get r 'elements) '())) "\n")
      "\n\n" (or (plist-get r 'text) ""))))

(effects! '(read external))

;; webkit-wait — K gets #t once an element matches SELECTOR (a string), or
;; the page shows TEXT ('text "..."), else #f after MS
(define (webkit-wait buf what ms k)
  (webkit-op "wait"
    (append (web--nargs buf 'ms (or ms 10000))
            (if (string? what) (list 'selector what) what))
    k))

;; webkit-snapshot — a PNG of the view as it is on screen; K gets its path
(define (webkit-snapshot buf k)
  (webkit-op "snapshot"
    (web--nargs buf 'path (string-append "/tmp/compos-webkit-" (number->string (abs (monotonic-ms))) ".png"))
    k))

;; --- acting on it ----------------------------------------------------------
;; Each answers once the page settled: no request in flight and no change
;; for a moment, or the next page loaded.

(effects! '(write external))

;; webkit-click! — click element REF of the last read; K gets the point
;; clicked and the page's url and title after
(define (webkit-click! buf ref k)
  (webkit-op "click" (web--nargs buf 'ref ref) k))

;; webkit-click-at! — click at X Y, CSS pixels from the page's top left
(define (webkit-click-at! buf x y k)
  (webkit-op "click" (web--nargs buf 'x x 'y y) k))

;; webkit-type! — click element REF (#f: where focus is), type TEXT; OPTS:
;; 'clear #t empties the field first, 'submit #t presses Enter after
(define (webkit-type! buf ref text k . opts)
  (webkit-op "type"
    (append (web--nargs buf 'text text) (if ref (list 'ref ref) '()) (if (pair? opts) (car opts) '()))
    k))

;; webkit-key! — press KEY: Enter, Tab, Escape, Backspace, Delete,
;; ArrowUp/Down/Left/Right, Home, End, PageUp, PageDown, or one character;
;; MODS a list of "cmd" "ctrl" "alt" "shift"
(define (webkit-key! buf key k . mods)
  (webkit-op "key" (web--nargs buf 'key key 'mods (if (pair? mods) (car mods) '())) k))

;; webkit-scroll! — by DY pixels, or to 'top or 'bottom; #f scrolls a screen
(define (webkit-scroll! buf dy k)
  (webkit-op "scroll"
    (web--nargs buf (if (symbol? dy) 'to 'dy) (if (symbol? dy) (symbol->string dy) (or dy 0)))
    k))

;; webkit-goto! — load URL in BUF's view; a bare host gets https:// and
;; words a search, as in the address bar (web--target)
(define (webkit-goto! buf url k) (webkit-op "goto" (web--nargs buf 'url (web--target url)) k))
(define (webkit-back! buf k) (webkit-op "back" (web--nargs buf) k))
(define (webkit-forward! buf k) (webkit-op "forward" (web--nargs buf) k))
(define (webkit-reload! buf k) (webkit-op "reload" (web--nargs buf) k))

(effects! '(write external execute))

;; webkit-eval! — evaluate the expression JS in the page; K gets its value
(define (webkit-eval! buf js k) (webkit-op "eval" (web--nargs buf 'js js) k))

;; webkit-run! — run BODY, the body of an async function, in the page; it
;; may await, and K gets what it returns
(define (webkit-run! buf body k) (webkit-op "run" (web--nargs buf 'body body) k))

;; --- signing in with Chrome's cookies ---------------------------------------

(defcustom 'webkit-cookie-profile ""
  "The Chrome profile, by its email, whose cookies sign in a webkit page. Empty means the group's pinned profile, else none."
  'group 'web 'type 'string)

(defcustom 'webkit-cookie-skip '("linkedin.com")
  "Sites whose cookies never go to webkit on their own: a site that ties a session to one browser signs it out when another uses it. M-x webkit-cookies still copies them."
  'group 'web 'type 'list)

;; the (FRAME HOST) pairs whose cookies came over this session
(define *web--native-cookie-hosts*
  (if (boundp '*web--native-cookie-hosts*) *web--native-cookie-hosts* '()))

(effects! '(read))

(define (web--native-cookie-skip? host)
  (let ((h (string-downcase host)))
    (any (lambda (s) (or (equal? h s) (string-suffix? (string-append "." s) h)))
         (or webkit-cookie-skip '()))))

(define (web--native-cookie-profile)
  (if (and (string? webkit-cookie-profile) (not (equal? webkit-cookie-profile "")))
      webkit-cookie-profile
      (chrome-group-profile)))

(effects! '(write external))

;; web-native-import-cookies! — copy the cookies Chrome profile EMAIL (or
;; id) holds for URLS into FRAME's webkit views. Chrome's DevTools reads them
;; through any tab of that profile, the HttpOnly ones too. K gets the count.
(define (web-native-import-cookies! email urls frame k)
  (let* ((p (find (lambda (p) (or (equal? (plist-get p 'email) email) (equal? (plist-get p 'id) email)))
                  (browser-profiles)))
         (id (and p (plist-get p 'id))))
    (if (not id)
        (k (list 'error (string-append "no connected Chrome profile " email)))
        (browser-tab-memory id
          (lambda (r)
            (let ((tab (and (pair? r) (pair? (plist-get r 'tabs)) (car (plist-get r 'tabs)))))
              (if (not tab)
                  (k (list 'error (string-append email " has no open tab to read cookies through")))
                  (browser-call "cdp"
                    (list 'profile id 'tab (plist-get tab 'id)
                          'method "Network.getCookies" 'params (list 'urls urls))
                    (lambda (r)
                      (let* ((res (or (and (pair? r) (plist-get r 'result)) r))
                             (cs (and (pair? res) (plist-get res 'cookies))))
                        (if (not (pair? cs))
                            (k (list 'error "Chrome gave no cookies"))
                            (begin
                              (client-push! frame "native-web-cookies" (json-encode cs))
                              (k (length cs))))))))))))))

;; web--native-cookies! — the cookies for URL's site into FRAME's views,
;; once per site unless AGAIN?; K, when given, gets the count or (error TEXT)
(define (web--native-cookies! url frame again? k)
  (let* ((host (web--host url))
         (key (list frame host))
         (profile (web--native-cookie-profile)))
    (cond ((not (webkit-frame? frame))
           (when k (k (list 'error "this frame is not the desktop app"))))
          ((not profile)
           (when k (k (list 'error "no Chrome profile: set webkit-cookie-profile"))))
          ((not (browser-connected?))
           (when k (k (list 'error "the Chrome extension is not connected"))))
          ((and (not again?) (member key *web--native-cookie-hosts*)) #f)
          ((and (not again?) (web--native-cookie-skip? host)) #f)
          (else
           (set! *web--native-cookie-hosts* (cons key *web--native-cookie-hosts*))
           (web-native-import-cookies! profile (list url (string-append "https://" host "/")) frame
             (lambda (r)
               (when (pair? r)
                 (set! *web--native-cookie-hosts*
                       (filter (lambda (x) (not (equal? x key))) *web--native-cookie-hosts*)))
               (if k (k r)
                   (when (pair? r) (message (string-append "webkit: " (cadr r)))))))))))

;; --- browse's backend -------------------------------------------------------
;; A browse buffer's page view is this native view in the desktop app: browse's
;; own keys go back, forward, refresh and to an address there (web.scm,
;; web--native-page?). This file is the view and its driving; it has no
;; buffers or commands of its own beyond browse-cookies.

(effects! '(write external))

(define (webkit--say r)
  (when (and (pair? r) (eq? (car r) 'error)) (message (string-append "webkit: " (cadr r)))))

(define-command "browse-cookies" "Sign this page in again with the Chrome profile's cookies"
  (lambda ()
    (let* ((buf (current-buffer))
           (url (or (buffer-local-value 'web-url buf) (buffer-local-value 'browse-url buf))))
      (if (not url)
          (message "no page here")
          (web--native-cookies! url (selected-frame) #t
            (lambda (r)
              (if (number? r)
                  (message (string-append "webkit: " (number->string r) " cookies from Chrome"))
                  (webkit--say r)))))))
  'modes '(browse-mode))

(mode-keys! "browse-mode" '(("c" "browse-cookies")))

(provide 'webkit)
