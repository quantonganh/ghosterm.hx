(require "helix/editor.scm")
(require "helix/configuration.scm")
(require "helix/misc.scm")
(require "helix/components.scm")
(require (prefix-in helix. "helix/commands.scm"))
(require (prefix-in helix.static. "helix/static.scm"))
(require "expansions/expansions.scm")

(#%require-dylib "libghosterm"
                 (only-in default-shell
                          session-advance-bytes
                          session-alive?
                          session-attach
                          session-create
                          session-list
                          session-set-layout
                          session-current?
                          session-cursor-visible?
                          session-cursor-x
                          session-cursor-y
                          session-destroy
                          session-foreground-shell?
                          session-foreground-title
                          session-mouse-event
                          session-paste
                          session-pwd
                          session-read
                          session-render-runs
                          session-resize
                          session-row-text
                          session-screen-row-text
                          session-scroll-bottom
                          session-scroll-down
                          session-scroll-offset
                          session-scroll-prompt-down
                          session-scroll-prompt-up
                          session-scroll-top
                          session-scroll-up
                          session-title
                          session-write
                          layout-list
                          layout-set-group
                          layout-remove-group
                          virtual-terminal
                          vte/advance-bytes
                          vte/resize
                          vte/reset-iterator!
                          vte/advance-iterator!
                          vte/iter-x
                          vte/iter-y
                          vte/iter-cell-str
                          vte/iter-cell-fg
                          vte/iter-cell-bg
                          vte/iter-cell-attrs
                          vte/render-runs
                          ghosterm-frame-ready?
                          vte/title
                          vte/pwd
                          vte/at-prompt?
                          vte/paste
                          vte/mouse-event
                          vte/scroll-offset
                          vte/screen-row-text
                          vte/scroll-up
                          vte/scroll-down
                          vte/scroll-top
                          vte/scroll-bottom
                          vte/scroll-prompt-up
                          vte/scroll-prompt-down))

(provide term
         terminal
         terminal-send-text
         terminal-cycle
         terminal-focus
         terminal-toggle
         terminal-copy-mode
         terminal-bottom-dock-size
         terminal-right-dock-size
         ghosterm
         ghosterm-restore!)

(define *terminal-message* "")
(define *terminal-message-generation* 0)

(define (expire-terminal-message! generation)
  (when (= generation *terminal-message-generation*)
    (set! *terminal-message* "")
    (set-status! "")
    (helix.redraw)))

(define (set-terminal-message! message)
  (set! *terminal-message* (if message message ""))
  (set! *terminal-message-generation* (+ *terminal-message-generation* 1))
  (let ([generation *terminal-message-generation*])
    (enqueue-thread-local-callback-with-delay
     2500
     (lambda () (expire-terminal-message! generation)))
    (helix.redraw)))

(define *terminal-shell* (default-shell))

;; Each terminal placement owns a group of terminal tabs.
(define *terminals* (hash))
(define *last-direction* 'bottom)
(define *focused-direction* #f)
(define *switch-back-direction* #f)

;; Bottom pane dock size as a ratio of the full editor height (dock . total).
(define *terminal-height-ratio* (cons 1 2))

;; Number of text columns the right pane occupies (the left border is extra).
;; #f means "30% of the full editor width", recomputed on every render.
(define *terminal-width* #f)

;; Float pane size specs. #f means "90% of the editor", "<n>%" is a
;; percentage, and "<n>" is an absolute number of cells.
(define *float-width* #f)
(define *float-height* #f)

(define (default-terminal-height)
  (let ([area (editor-focused-buffer-area)])
    (if area
        (max 1 (quotient (area-height area) 2))
        24)))

(define (default-terminal-width-from editor-width)
  (max 1 (quotient (* editor-width 3) 10)))

(define (default-terminal-width)
  (let ([area (editor-focused-buffer-area)])
    (if area
        (default-terminal-width-from (area-width area))
        30)))

(define (right-dock-size-from editor-width)
  (max 2 (+ 1 (or *terminal-width* (default-terminal-width-from editor-width)))))

(define (default-editor-height)
  (let ([area (editor-focused-buffer-area)])
    (if area (area-height area) 24)))

(define (bottom-dock-size-from editor-height)
  (max 2 (quotient (* editor-height (car *terminal-height-ratio*))
                   (cdr *terminal-height-ratio*))))

(define (terminal-dock-size direction)
  (if (eq? direction 'right)
      (max 2 (+ 1 (or *terminal-width* (default-terminal-width))))
      (bottom-dock-size-from (+ (default-editor-height) 1))))

(define (terminal . args)
  (terminal-dispatch terminal-run-in args))

(define term terminal)

(define (terminal-send-text . args)
  (terminal-dispatch terminal-send-text-in args))

(define (ghosterm . args)
  (define requested (if (null? args) #f (car args)))
  (define lines (ghosterm-help-lines requested))
  (if lines
      (show-ghosterm-help! lines)
      (set-terminal-message!
       (string-append "ghosterm: unknown command "
                      (cond
                        [(string? requested) requested]
                        [else ""])))))

(define *ghosterm-help-lines*
  (list
   "Ghosterm commands"
   ""
   ":ghosterm                            Show this help"
   ":term [bottom|right|float] [cmd...]  Open terminal (and run command)"
   ":terminal ...                        Alias of :term"
   ":terminal-send-text [dir] <text>     Paste text into terminal"
   ":terminal-focus [dir]                Focus/unfocus terminal"
   ":terminal-toggle [dir]               Toggle terminal"
   ":terminal-cycle                      Cycle terminal tabs"
   ":terminal-copy-mode [dir]            Enter/exit copy mode"
   ":terminal-bottom-dock-size           Return bottom dock size"
   ":terminal-right-dock-size            Return right dock size"
   ""
   "Keys (global)"
   "Ctrl+/           Toggle bottom terminal"
   "Ctrl+\\           Toggle right terminal"
   "Ctrl+f           Toggle float terminal"
   "Ctrl+] / Ctrl+5  Cycle to next visible terminal"
   "Ctrl+[           Cycle to previous visible terminal"
   "Ctrl+- / Ctrl++  Resize focused (bottom/right) terminal"
   "Ctrl+t           New float tab (when float focused)"
   ""
   "Keys (inside terminal)"
   "Alt+n / Alt+p Next/prev tab"
   "Alt+1..9      Select tab"
   "Ctrl+x        Copy mode (hjkl, v/V, y, Esc)"
   "Mouse         Click focuses; click file:line opens in editor"))

(define (ghosterm-help-lines requested)
  (cond
    [(not requested) *ghosterm-help-lines*]
    [(or (equal? requested "help") (equal? requested "commands"))
     *ghosterm-help-lines*]
    [else #f]))

(define (show-ghosterm-help! lines)
  (push-component! (ghosterm-help-popup lines)))

(define (ghosterm-help-popup lines)
  (new-component!
   "ghosterm-help"
   lines
   (lambda (lines rect frame)
     (define max-width (max 1 (- (area-width rect) 6)))
     (define width (min max-width (+ 2 (ghosterm-max-line-width lines))))
     (define max-height (max 3 (- (area-height rect) 4)))
     (define height (min max-height (+ 2 (length lines))))
     (define x (max (area-x rect) (+ (area-x rect) (quotient (- (area-width rect) width) 2))))
     (define y (max (area-y rect) (+ (area-y rect) (quotient (- (area-height rect) height) 2))))
     (define pane (area x y width height))
     (buffer/clear frame pane)
     (block/render frame
                   pane
                   (make-block (theme->bg *helix.cx*)
                               (terminal-border-active-style)
                               "all"
                               "rounded"))
     (frame-set-string! frame
                        (+ x 1)
                        y
                        " Ghosterm "
                        (terminal-border-active-style))
     (render-ghosterm-help-lines! frame
                                  (+ x 1)
                                  (+ y 1)
                                  (max 1 (- width 2))
                                  (max 1 (- height 2))
                                  lines))
   (hash "handle_event"
         (lambda (_lines event)
           (cond
             [(key-event? event)
              (pop-last-component-by-name! "ghosterm-help")
              event-result/consume]
             [(mouse-event? event)
              (pop-last-component-by-name! "ghosterm-help")
              event-result/consume]
             [else event-result/ignore])))))

(define (render-ghosterm-help-lines! frame x y width height lines)
  (define style (style-fg (theme->bg *helix.cx*) (or (style->fg (theme->fg *helix.cx*)) Color/White)))
  (let loop ([remaining lines]
             [row y]
             [count height])
    (when (and (pair? remaining) (> count 0))
      (frame-set-string! frame x row (ghosterm-fit-line (car remaining) width) style)
      (loop (cdr remaining) (+ row 1) (- count 1)))))

(define (ghosterm-fit-line line width)
  (let ([text (if (string? line) line "")])
    (if (<= (string-length text) width)
        text
        (substring text 0 width))))

(define (ghosterm-max-line-width lines)
  (let loop ([remaining lines] [best 0])
    (if (null? remaining)
        best
        (loop (cdr remaining)
              (max best (string-length (if (string? (car remaining)) (car remaining) "")))))))

(define (terminal-dispatch action args)
  (define direction (direction-argument args 'bottom))
  (define rest (command-arguments args))
  (if (eq? direction 'float)
      (let* ([options (parse-size-options rest)]
             [width (list-ref options 0)]
             [height (list-ref options 1)]
             [command-args (list-ref options 2)])
        (when width (set! *float-width* width))
        (when height (set! *float-height* height))
        (if (null? command-args)
            (show-terminal direction)
            (action direction (terminal-join-command command-args))))
      (if (null? rest)
          (show-terminal direction)
          (action direction (terminal-join-command rest)))))

(define (parse-size-options args)
  (let loop ([args args] [width #f] [height #f])
    (cond
      [(null? args) (list width height '())]
      [(equal? (car args) "-w")
       (if (null? (cdr args))
           (list width height args)
           (loop (cddr args) (cadr args) height))]
      [(equal? (car args) "-h")
       (if (null? (cdr args))
           (list width height args)
           (loop (cddr args) width (cadr args)))]
      [else (list width height args)])))

(define (terminal-toggle . args)
  (toggle-terminal (direction-argument args (terminal-default-direction))))

(define (terminal-copy-mode . args)
  (define direction (direction-argument args (terminal-default-direction)))
  (define state (terminal-active-term direction))
  (when (and state (unbox (Terminal-active state)))
    (if (copy-mode-active? state)
        (exit-copy-mode! state #t)
        (enter-copy-mode! state))))

(define (direction-name direction)
  (cond
    [(eq? direction 'right) "right"]
    [(eq? direction 'float) "float"]
    [else "bottom"]))

(define (component-name direction)
  (string-append "ghosterm-" (direction-name direction)))

(define (parse-direction value)
  (cond
    [(not value) #f]
    [(equal? value "right") 'right]
    [(equal? value "bottom") 'bottom]
    [(equal? value "float") 'float]
    [else #f]))

(define (terminal-get direction)
  (hash-try-get *terminals* direction))

(define (terminal-put! direction term)
  (set! *terminals* (hash-insert *terminals* direction term)))

(define (direction-id direction)
  (cond
    [(eq? direction 'bottom) 0]
    [(eq? direction 'right) 1]
    [(eq? direction 'float) 2]
    [else 0]))

(define (save-terminal-group! group)
  (define direction (TerminalTabs-direction group))
  (define tabs (terminal-tabs-list group))

  ;; Persist tab order.
  (let loop ([remaining tabs] [index 0])
    (unless (null? remaining)
      (session-set-layout
       (Terminal-session-id (car remaining))
       (direction-id direction)
       index)
      (loop (cdr remaining) (+ index 1))))

  ;; Persist group state.
  (layout-set-group
   (direction-id direction)
   (terminal-tabs-active-index group)
   (and (terminal-active-term direction)
        (unbox (Terminal-active (terminal-active-term direction))))
   (unbox (TerminalTabs-dock-size group))))

(define (save-all-terminal-layout!)
  (for-each
   (lambda (direction)
     (define group (terminal-get direction))
     (when group
       (save-terminal-group! group)))
   '(bottom right float)))

(define (terminal-remove! direction)
  (set! *terminals* (hash-remove *terminals* direction)))

(define (terminal-default-direction)
  (if (and *focused-direction* (terminal-get *focused-direction*))
      *focused-direction*
      *last-direction*))

(define (direction-argument args fallback)
  (or (and (pair? args) (parse-direction (car args))) fallback))

(define (command-arguments args)
  (if (and (pair? args) (parse-direction (car args)))
      (cdr args)
      args))

(struct TerminalTabs (direction tabs active pushed? dock-size))

(define (terminal-tabs-list group)
  (unbox (TerminalTabs-tabs group)))

(define (terminal-tabs-active-index group)
  (unbox (TerminalTabs-active group)))

(define (terminal-tabs-active-term group)
  (define tabs (terminal-tabs-list group))
  (define index (terminal-tabs-active-index group))
  (if (or (null? tabs) (>= index (length tabs)))
      #f
      (list-ref tabs index)))

(define (terminal-active-term direction)
  (define group (terminal-get direction))
  (and group (terminal-tabs-active-term group)))

(define (spawn-terminal-tab direction)
  (define rows
    (if (or (eq? direction 'right) (eq? direction 'float))
        24
        (max 1 (- (terminal-dock-size direction) 1))))
  (define term (make-terminal direction *terminal-shell* rows 80))
  (terminal-loop term)
  term)

(define (append-terminal-tab! group term)
  (define tabs (terminal-tabs-list group))
  (set-box! (TerminalTabs-tabs group) (append tabs (list term)))
  (set-box! (TerminalTabs-active group) (length tabs))
  (set-box! (Terminal-active term) #t)
  (save-terminal-group! group))

(define (replace-terminal-tab! group index term)
  (set-box! (TerminalTabs-tabs group)
            (replace-list-at (terminal-tabs-list group) index term)))

(define (replace-list-at items index value)
  (cond
    [(null? items) (list value)]
    [(= index 0) (cons value (cdr items))]
    [else (cons (car items)
                (replace-list-at (cdr items) (- index 1) value))]))

(define (remove-list-at items index)
  (cond
    [(null? items) '()]
    [(= index 0) (cdr items)]
    [else (cons (car items) (remove-list-at (cdr items) (- index 1)))]))

(struct Terminal
          (direction cursor session-id size focused? active kill-switch area
                cursor-shown? selection copy-mode? copy-cursor copy-anchor
                copy-selection-mode))

(define (terminal-from-session direction session-id)
  (Terminal direction
            (position 0 0)
            session-id
             (box #f)
             (box #f)
             (box #f)
             (box #f)
             (box #f)
              (box #f)
              (box #f)
              (box #f)
              (position 0 0)
              (position 0 0)
              (box 'none)))

(define (restore-terminal-session direction session-id)
  (define term (terminal-from-session direction session-id))
  (set-box! (Terminal-active term) #f)
  term)

(define (restore-terminal-group! direction sessions group-info)
  (define active-index (list-ref group-info 1))
  (define visible? (= (list-ref group-info 2) 1))
  (define dock-size (list-ref group-info 3))

  (define tabs
    (map
     (lambda (session)
       (restore-terminal-session
        direction
        (list-ref session 0)))
     sessions))

  (when (pair? tabs)
    (define safe-active-index
      (min (max 0 active-index) (- (length tabs) 1)))

    (define group
      (TerminalTabs
       direction
       (box tabs)
       (box safe-active-index)
       (box #f)
       (box (max 2 dock-size))))

    (terminal-put! direction group)

    ;; Only the selected tab is active.
    (for-each
     (lambda (term)
       (set-box! (Terminal-active term) #f))
     tabs)

    (define active-term (terminal-tabs-active-term group))
    (set-box! (Terminal-active active-term) visible?)

    ;; Start a new reader generation for every surviving session.
    (for-each terminal-loop tabs)

    ;; Recreate the compositor component only if the group was visible.
    (when visible?
      (set-box! (TerminalTabs-pushed? group) #t)
      (push-component!
       (new-component!
        (component-name direction)
        group
        terminal-render
        (component-functions group))))))

(define (restore-ghosterm!)
  (define sessions (session-list))
  (define groups (layout-list))

  ;; Remove any stale UI components before rebuilding.
  (for-each (lambda (direction) (pop-last-component-by-name! (component-name direction)))
            '(bottom right float))
  (pop-last-component-by-name! "ghosterm-global-keys")

  (set! *terminals* (hash))

  (set! *focused-direction* #f)
  (set! *switch-back-direction* #f)

  (for-each
   (lambda (group-info)
     (define direction
       (case (list-ref group-info 0)
         [(0) 'bottom]
         [(1) 'right]
         [(2) 'float]
         [else #f]))

     (when direction
       (define group-sessions
         (sort
          (filter
           (lambda (session)
             (and (= (list-ref session 1)
                     (direction-id direction))
                  (session-alive? (list-ref session 0))))
           sessions)
          (lambda (a b) (< (list-ref a 2) (list-ref b 2)))))

       (restore-terminal-group!
        direction
        group-sessions
        group-info)))
   groups)

  (helix.redraw))

(define (make-terminal direction shell rows cols)
  (terminal-from-session direction (session-create shell rows cols)))

(define (terminal-reveal-prompt! term)
  (when term
    (session-scroll-bottom (Terminal-session-id term))
    (helix.redraw)))

(define (set-terminal-focused! term focused?)
  (when term
    (unless (eq? (unbox (Terminal-focused? term)) focused?)
      (set-box! (Terminal-focused? term) focused?)
      (when focused?
        (reset-copy-mode! term)
        (session-scroll-bottom (Terminal-session-id term))))))

(define (new-terminal-tab direction)
  (if (not (terminal-get direction))
      (show-terminal direction)
      (let* ([group (terminal-get direction)]
             [old (terminal-tabs-active-term group)]
             [was-focused? (and old (unbox (Terminal-focused? old)))]
             [term (spawn-terminal-tab direction)])
        (when old
          (set-terminal-focused! old #f))
        (append-terminal-tab! group term)
        (set-box! (Terminal-active term) #t)
        (when was-focused?
          (set-terminal-focused! term #t))
        (helix.redraw))))

(define (switch-terminal-tab! direction index)
  (define group (terminal-get direction))
  (when group
    (let* ([tabs (terminal-tabs-list group)]
           [count (length tabs)])
      (when (and (>= index 0) (< index count))
        (let* ([old (terminal-tabs-active-term group)]
               [was-focused? (and old (unbox (Terminal-focused? old)))])
          (when old
            (set-terminal-focused! old #f))
          (set-box! (TerminalTabs-active group) index)
          (let ([term (terminal-tabs-active-term group)])
            (set-box! (Terminal-active term) #t)
            (when was-focused?
              (set-terminal-focused! term #t))
            (save-terminal-group! group)
            (helix.redraw)))))))

(define (switch-terminal-tab-relative direction delta)
  (define group (terminal-get direction))
  (when group
    (let ([count (length (terminal-tabs-list group))])
      (when (> count 0)
        (switch-terminal-tab!
         direction
         (modulo (+ (terminal-tabs-active-index group) delta) count))))))

(define (show-terminal direction)
  (when (and (not (eq? direction 'float))
             (terminal-visible? 'float))
    (hide-terminal 'float #f))

  (define group (terminal-get direction))

  (unless group
    (set! group
          (TerminalTabs direction
                        (box '())
                        (box 0)
                        (box #f)
                        (box (terminal-dock-size direction))))
    (terminal-put! direction group))

  (when (null? (terminal-tabs-list group))
    (append-terminal-tab! group (spawn-terminal-tab direction)))

  (define term (terminal-tabs-active-term group))

  (unless (terminal-loop-alive? term)
    (replace-terminal-tab! group (terminal-tabs-active-index group)
                           (spawn-terminal-tab direction))
    (set! term (terminal-tabs-active-term group)))

  (set-box! (Terminal-active term) #t)
  (save-terminal-group! group)
  (focus-terminal! direction)

  (define was-pushed? (unbox (TerminalTabs-pushed? group)))

  (unless was-pushed?
    (set-box! (TerminalTabs-pushed? group) #t)
    (push-component!
     (new-component! (component-name direction)
                     group
                     terminal-render
                     (component-functions group))))

  (raise-terminal-components!)

  (helix.redraw))

(define (terminal-placement group)
  (define direction (TerminalTabs-direction group))
  (cond
    ;; Right first (order 0), bottom second (order 1) so bottom docks left of right.
    [(eq? direction 'right)
     (dock 'right (max 2 (unbox (TerminalTabs-dock-size group))))]
    [(eq? direction 'bottom)
     (dock 'bottom (max 2 (unbox (TerminalTabs-dock-size group))) #:order 1)]
    [else #f]))

(define (component-functions _group)
  (hash "handle_event" terminal-event-handler
        "cursor" terminal-cursor-handler
        "placement" terminal-placement
        "restore" 'ghosterm-restore!))

(define (terminal-loop-alive? term)
  (and term (not (unbox (Terminal-kill-switch term)))))

(define (terminal-visible? direction)
  (define term (terminal-active-term direction))
  (and term
       (unbox (Terminal-active term))
       (terminal-loop-alive? term)))

(define *terminal-redraw-scheduled?* #f)

(define (schedule-terminal-redraw!)
  (unless *terminal-redraw-scheduled?*
    (set! *terminal-redraw-scheduled?* #t)
    (enqueue-thread-local-callback-with-delay
     24
     (lambda ()
       (set! *terminal-redraw-scheduled?* #f)
       (helix.redraw)))))

(define (request-terminal-redraw!)
  (if (ghosterm-frame-ready?)
      (helix.redraw)
      (schedule-terminal-redraw!)))

(define (raise-terminal-components!)
  (for-each
   (lambda (direction)
     (define group (terminal-get direction))
     (define term (terminal-active-term direction))
     (when (and group
                (unbox (TerminalTabs-pushed? group))
                term
                (unbox (Terminal-active term)))
       (pop-last-component! (component-name direction))
       (push-component!
        (new-component! (component-name direction)
                        group
                        terminal-render
                        (component-functions group)))))
   '(bottom right float)))

(define terminal-cycle-order '(#f right bottom))

(define (terminal-cycle-index direction)
  (let loop ([directions terminal-cycle-order]
             [index 0])
    (cond
      [(null? directions) -1]
      [(eq? (car directions) direction) index]
      [else (loop (cdr directions) (+ index 1))])))

(define (terminal-cycle-step delta)
  (define count (length terminal-cycle-order))
  (define current (terminal-cycle-index *focused-direction*))
  (let loop ([offset 1])
    (if (> offset count)
        (set-terminal-message! "No terminal is open")
        (let* ([index (modulo (+ current (* delta offset)) count)]
               [direction (list-ref terminal-cycle-order index)])
          (cond
            [(not direction)
             (if *focused-direction*
                 (blur-terminal!)
                 (set-terminal-message! "No terminal is open"))]
            [(terminal-visible? direction)
             (focus-terminal! direction)
             (helix.redraw)]
            [else (loop (+ offset 1))])))))

(define (terminal-cycle)
  (terminal-cycle-step 1))

(define (terminal-cycle-prev)
  (terminal-cycle-step -1))

(define (terminal-resize-limit direction fallback)
  (let ([area (editor-focused-buffer-area)])
    (if area
        (max 1 (- (if (eq? direction 'bottom)
                      (area-height area)
                      (area-width area))
                  2))
        fallback)))

(define (terminal-resize-focused delta)
  (define direction
    (cond
      [(or (eq? *focused-direction* 'bottom)
           (eq? *focused-direction* 'right))
       *focused-direction*]
      [(or (eq? *last-direction* 'bottom)
           (eq? *last-direction* 'right))
       *last-direction*]
      [else 'bottom]))
  (define current-dock (terminal-current-dock-size direction))
  (define current-size (max 1 (- current-dock 1)))
  (define limit (terminal-resize-limit direction
                                       (if (eq? direction 'bottom) 24 80)))
  (define resized (min limit (max 1 (+ current-size delta))))
  (if (eq? direction 'bottom)
      (let* ([dock-size (+ resized 1)]
             [total-height (max dock-size
                                  (+ (default-editor-height) 1
                                      (if (terminal-visible? 'bottom) current-dock 0)))])

        (set! *terminal-height-ratio* (cons dock-size total-height)))
      (set! *terminal-width* resized))
  (let ([group (terminal-get direction)])
    (when group
      (set-box! (TerminalTabs-dock-size group)
                (if (eq? direction 'bottom)
                    (+ resized 1)
                    (terminal-dock-size direction)))
      (save-terminal-group! group)))
  (helix.redraw))

(define (terminal-focus . args)
  (define direction (or (direction-argument args #f)
                        (switch-back-terminal-direction)
                        (terminal-default-direction)))
  (define term (terminal-active-term direction))
  (cond
    [(and term (unbox (Terminal-focused? term)))
      (blur-terminal!)]
    [(and term
          (unbox (Terminal-active term))
          (terminal-loop-alive? term))
      (focus-terminal! direction)
      (helix.redraw)]
    [else (show-terminal direction)]))

(define (focus-terminal! direction . maybe-keep-switch-back?)
  (define keep-switch-back?
    (and (pair? maybe-keep-switch-back?) (car maybe-keep-switch-back?)))
  (define term (terminal-active-term direction))
  (when term
    (unless keep-switch-back?
      (set! *switch-back-direction* *focused-direction*))
    (for-each
      (lambda (other)
        (define other-term (terminal-active-term other))
        (when (and other-term (not (eq? other direction)))
          (set-terminal-focused! other-term #f)))
      (list 'bottom 'right 'float))
    (set-terminal-focused! term #t)
    (set! *focused-direction* direction)
    (set! *last-direction* direction)
    (auto-save-editor!)
    (save-editor-cursor-shapes!)
    (hide-editor-cursor!)))

(define (blur-terminal!)
  (define direction *focused-direction*)
  (when direction
    (define term (terminal-active-term direction))
    (when term
      (set-terminal-focused! term #f))
    (unless (eq? direction 'float)
      (set! *switch-back-direction* direction))
    (set! *focused-direction* #f)
    (restore-editor-cursor!)
    (auto-reload-editor!)
    (helix.redraw)))

(define (switch-back-terminal-direction)
  (define direction *switch-back-direction*)
  (and direction
       (not (eq? direction *focused-direction*))
       (terminal-visible? direction)
       direction))

(define (restore-switch-back-terminal!)
  (define direction (switch-back-terminal-direction))
  (when direction
    (focus-terminal! direction #t)
    (helix.redraw))
  direction)

(define (terminal-loop term)
  (define session-id (Terminal-session-id term))
  (define generation (session-attach session-id))
  (terminal-loop/read term session-id generation))

(define (terminal-loop/read term session-id generation)
  (define kill-switch (Terminal-kill-switch term))
  (if (or (unbox kill-switch)
          (not (session-current? session-id generation)))
      void
      (helix-await-callback
       (session-read session-id)
       (lambda (bytes)
         (cond
           [(not (session-current? session-id generation)) void]
           [bytes
            (when (copy-mode-active? term)
              (set! *terminal-message* "")
              (helix.redraw))
            (reset-copy-mode! term)
            (session-advance-bytes session-id bytes)
            (request-terminal-redraw!)
            ;; Yield so a flooding process cannot starve Helix input/render.
            (enqueue-thread-local-callback
             (lambda ()
               (terminal-loop/read term session-id generation)))]
           [(session-alive? session-id)
            (enqueue-thread-local-callback
             (lambda ()
               (terminal-loop/read term session-id generation)))]
           [else
            ;; Keep the final screen visible; the next show command will
            ;; replace this component with a fresh shell.
            (let ([was-focused? (unbox (Terminal-focused? term))])
              (set-box! kill-switch #t)
              (set-box! (Terminal-focused? term) #f)
              (when (and was-focused?
                         (eq? *focused-direction* (Terminal-direction term)))
                (set! *focused-direction* #f)
                (restore-editor-cursor!)
                (auto-reload-editor!))
              (session-destroy session-id)
              (helix.redraw))])))))

(define (terminal-render group rect frame)
  (when group
    (define direction (TerminalTabs-direction group))
    (define state (terminal-tabs-active-term group))
    (if (and state (unbox (Terminal-active state)))
        (cond
          [(eq? direction 'right) (render-right-terminal group state rect frame)]
          [(eq? direction 'float) (render-float-terminal group state rect frame)]
          [else (render-bottom-terminal group state rect frame)])
        void)))



(define (terminal-display-cursor state session-id rows cols)
  (if (unbox (Terminal-copy-mode? state))
      (let* ([cursor (Terminal-copy-cursor state)]
             [x (position-col cursor)]
             [y (position-row cursor)])
        (and (>= x 0) (< x cols)
             (>= y 0) (< y rows)
             (list x y)))
      (let ([x (session-cursor-x session-id)]
            [y (session-cursor-y session-id)])
        (and (session-cursor-visible? session-id)
             (>= x 0) (< x cols)
             (>= y 0) (< y rows)
             (list x y)))))

(define (terminal-border-active-style)
  (style-fg (theme->bg *helix.cx*)
            (or (style->fg (theme->fg *helix.cx*)) Color/White)))

(define (terminal-border-inactive-style)
  (style-fg (theme->bg *helix.cx*) Color/Gray))

(define (terminal-visible-pane-count)
  (let loop ([directions '(bottom right float)]
             [count 0])
    (if (null? directions)
        count
        (loop (cdr directions)
              (if (terminal-visible? (car directions))
                  (+ count 1)
                  count)))))

(define (terminal-focused? direction)
  (define term (terminal-active-term direction))
  (and term (unbox (Terminal-focused? term))))

(define (terminal-current-dock-size direction)
  (define group (terminal-get direction))
  (if group
      (unbox (TerminalTabs-dock-size group))
      (terminal-dock-size direction)))

(define (terminal-bottom-dock-size)
  (if (terminal-visible? 'bottom)
      (terminal-current-dock-size 'bottom)
      0))

(define (terminal-right-dock-size)
  (if (terminal-visible? 'right)
      (terminal-current-dock-size 'right)
      0))

;; Dock placement provides the pane rect directly.

(define (bottom-border-row fallback)
  (define term (terminal-active-term 'bottom))
  (define area (and term (unbox (Terminal-area term))))
  (if area
      (area-y area)
      fallback))

(define (draw-horizontal-border! frame x y width style)
  (let loop ([column x]
             [remaining width])
    (when (> remaining 0)
      (frame-set-string! frame column y "─" style)
      (loop (+ column 1) (- remaining 1)))))

(define (draw-vertical-border! frame x y height style)
  (let loop ([row y]
             [remaining height])
    (when (> remaining 0)
      (frame-set-string! frame x row "│" style)
      (loop (+ row 1) (- remaining 1)))))

(define (render-pane-borders! frame pane direction focused)
  (when (terminal-visible? direction)
    (define active-style (terminal-border-active-style))
    (define inactive-style (terminal-border-inactive-style))
    (define editor-active? (not *focused-direction*))
    (define bottom-active? (and (terminal-visible? 'bottom)
                                (terminal-focused? 'bottom)))
    (define count (terminal-visible-pane-count))
    (define x (area-x pane))
    (define y (area-y pane))
    (define width (area-width pane))
    (define height (area-height pane))
    (cond
       [(eq? direction 'bottom)
        (define style (if (or focused editor-active?) active-style inactive-style))
        (if (> count 1)
            (draw-horizontal-border! frame x y width style)
            (let* ([midpoint (quotient width 2)]
                   [first-style (if focused inactive-style active-style)]
                   [second-style (if focused active-style inactive-style)])
              (draw-horizontal-border! frame x y midpoint first-style)
              (draw-horizontal-border! frame (+ x midpoint) y (- width midpoint) second-style)))]
       [(eq? direction 'right)
        (define top-style (if (or focused editor-active?) active-style inactive-style))
        (if (> count 1)
            (if (terminal-visible? 'bottom)
                (let* ([junction-y (bottom-border-row (- (+ y height)
                                                          (terminal-current-dock-size 'bottom)))]
                       [bottom-style (if (or focused bottom-active?)
                                         active-style
                                         inactive-style)]
                        [junction-style (if (or focused editor-active? bottom-active?)
                                            active-style
                                            inactive-style)])
                   (draw-vertical-border! frame x y (- junction-y y) top-style)
                   (draw-vertical-border! frame x (+ junction-y 1)
                                          (- (- (+ y height) junction-y) 1)
                                          bottom-style)
                   (frame-set-string! frame x junction-y "┤" junction-style))

                (draw-vertical-border! frame x y height top-style))
            (let* ([midpoint (quotient height 2)]
                   [first-style (if focused inactive-style active-style)]
                   [second-style (if focused active-style inactive-style)])
              (draw-vertical-border! frame x y midpoint first-style)
              (draw-vertical-border! frame x (+ y midpoint) (- height midpoint) second-style)))])))


(define (render-bottom-terminal group state rect frame)
  (define pane rect)

  (cond
    [(or (< (area-height pane) 2) (< (area-width pane) 1)) void]

    [else
     ;; Keep dock size in sync with actual docked area.
     (when (> (area-height pane) 0)
       (set-box! (TerminalTabs-dock-size group) (area-height pane)))

     (define session-id (Terminal-session-id state))
     (define focused (unbox (Terminal-focused? state)))

     (define text-rows (max 1 (- (area-height pane) 1)))
      (define cols (max 1 (area-width pane)))

      (set-box! (Terminal-area state) pane)

      ;; Resize only when dimensions change.

     (define target-size (list text-rows cols))
     (unless (equal? (unbox (Terminal-size state)) target-size)
        (set-box! (Terminal-size state) target-size)
                (reset-copy-mode! state)
        (session-resize session-id text-rows cols)
)

      (define theme-fg
        (or (style->fg (theme->fg *helix.cx*)) Color/White))
      (define theme-bg
        (or (style->bg (theme->bg *helix.cx*)) Color/Black))
      (define border-base (terminal-border-active-style))
      (define border-style
        (if focused border-base (terminal-border-inactive-style)))


     (buffer/clear frame pane)
      (block/render frame
                    pane
                     (make-block (theme->bg *helix.cx*)
                                 border-style
                                 ""
                                 "plain"))
       (render-pane-borders! frame pane 'bottom focused)
       (define tabs-end-x
        (render-tab-bar frame

                        pane
                        group
                        focused
                        border-base
                        border-style
                        (style-fg (theme->bg *helix.cx*) Color/Gray)))
      (render-terminal-message-at! frame pane tabs-end-x border-style)

      (define x-offset (area-x pane))
      (define y-offset (+ (area-y pane) 1))

      (render-terminal-cells! session-id frame x-offset y-offset theme-fg theme-bg
                              (unbox (Terminal-selection state)))

      (define cursor (Terminal-cursor state))

      (define cursor-pos (terminal-display-cursor state session-id text-rows cols))
      (define cursor-shown? (and focused cursor-pos))
      (set-box! (Terminal-cursor-shown? state) cursor-shown?)
      (when cursor-shown?
        (set-position-row! cursor (+ y-offset (car (cdr cursor-pos))))
        (set-position-col! cursor (+ x-offset (car cursor-pos))))]))


(define (terminal-title state)
  (define title (session-title (Terminal-session-id state)))
  (if (string=? title "")
      (session-foreground-title (Terminal-session-id state))
      title))

(define (terminal-cwd state)
  (session-pwd (Terminal-session-id state)))

(define (tab-title-label index state pane count)
  (define title (terminal-title state))
  (define width (max 3 (quotient (area-width pane) (max 1 count))))
  (fit-border-title
   (string-append " " (number->string (+ index 1)) ": " title " ")
   width))

(define (render-tab-bar frame pane group focused border-base border-style dim-style)
  (define max-x (+ (area-x pane) (area-width pane)))
  (define count (length (terminal-tabs-list group)))
  (let loop ([tabs (terminal-tabs-list group)]
             [i 0]
             [x (+ (area-x pane) 1)])
    (if (null? tabs)
        x
        (let* ([label (tab-title-label i (car tabs) pane count)]
               [style
                (cond
                  [(= i (terminal-tabs-active-index group))
                   (if focused (style-with-bold border-base) border-style)]
                  [else dim-style])]
               [after-label (+ x (string-length label))]
               [after-separator
                (if (pair? (cdr tabs))
                    (+ after-label 4)
                    after-label)])
          (when (< after-label max-x)
            (frame-set-string! frame x (area-y pane) label style))
          (when (and (pair? (cdr tabs))
                     (< (+ after-label 4) max-x))
            (frame-set-string! frame after-label (area-y pane) " | " dim-style))
          (loop (cdr tabs) (+ i 1) after-separator)))))

(define (tab-index-at-column group pane col)
  (define x (+ (area-x pane) 1))
  (define max-x (+ (area-x pane) (area-width pane)))
  (let loop ([tabs (terminal-tabs-list group)]
             [i 0])
    (cond
      [(null? tabs) #f]
      [else
       (let* ([label (tab-title-label i (car tabs) pane (length tabs))]
              [width (string-length label)])
         (if (and (>= col x)
                  (< col (+ x width))
                  (< (+ x width) max-x))
              i
              (begin
                (set! x (+ x width))
                (when (pair? (cdr tabs))
                  (set! x (+ x 4)))
                (loop (cdr tabs) (+ i 1)))))])))



(define (render-right-terminal group state rect frame)
  (define pane rect)

  (cond
    [(or (< (area-width pane) 2) (< (area-height pane) 1)) void]

    [else
     (when (> (area-width pane) 0)
       (set-box! (TerminalTabs-dock-size group) (area-width pane)))

     (define session-id (Terminal-session-id state))
     (define focused (unbox (Terminal-focused? state)))

     (define text-cols (max 1 (- (area-width pane) 1)))
      (define text-rows (max 1 (area-height pane)))

      (set-box! (Terminal-area state) pane)

      (define target-size (list text-rows text-cols))
      (unless (equal? (unbox (Terminal-size state)) target-size)
        (set-box! (Terminal-size state) target-size)
        (reset-copy-mode! state)
        (session-resize session-id text-rows text-cols))


      (define theme-fg
        (or (style->fg (theme->fg *helix.cx*)) Color/White))
      (define theme-bg
        (or (style->bg (theme->bg *helix.cx*)) Color/Black))
      (define border-base (terminal-border-active-style))
      (define border-style
        (if focused border-base (terminal-border-inactive-style)))


     (buffer/clear frame pane)
      (block/render frame
                    pane
                    (make-block (theme->bg *helix.cx*)
                                border-style
                                ""
                                 "plain"))
      (render-pane-borders! frame pane 'right focused)

       (define x-offset (+ (area-x pane) 1))

      (define y-offset (area-y pane))

      (render-terminal-cells! session-id frame x-offset y-offset theme-fg theme-bg
                              (unbox (Terminal-selection state)))

      (render-terminal-message! frame pane border-style)

      (define cursor (Terminal-cursor state))

      (define cursor-pos (terminal-display-cursor state session-id text-rows text-cols))
      (define cursor-shown? (and focused cursor-pos))
      (set-box! (Terminal-cursor-shown? state) cursor-shown?)
      (when cursor-shown?
        (set-position-row! cursor (+ y-offset (car (cdr cursor-pos))))
        (set-position-col! cursor (+ x-offset (car cursor-pos))))]))


(define (float-pane-area rect index)
  (define total-width (area-width rect))
  (define total-height (area-height rect))
  (define max-width (- total-width 2))
  (define max-height (- total-height 2))
  (if (or (< max-width 3) (< max-height 3))
      #f
      (let* ([width (resolve-size *float-width* total-width max-width 20 90)]
             [height (resolve-size *float-height* total-height max-height 5 90)]
             [stagger (min index 5)]
             [x (+ (area-x rect)
                   (quotient (- total-width width) 2)
                    (* 3 stagger))]

             [y (+ (area-y rect)
                   (quotient (- total-height height) 2)
                                       stagger)]
)
        (area (min x (+ (area-x rect) (- total-width width)))
              (min y (+ (area-y rect) (- total-height height)))
              width
              height))))

(define (resolve-size spec total max-size min-size default-percent)
  (define parsed (parse-size-spec spec))
  (define value
    (cond
      [(not parsed) (percent-of total default-percent)]
      [(eq? (car parsed) 'percent) (percent-of total (cdr parsed))]
      [else (cdr parsed)]))
  (min max-size (max min-size value)))

(define (percent-of total percent)
  (inexact->exact (floor (/ (* total percent) 100))))

(define (parse-size-spec spec)
  (and spec
       (let* ([len (string-length spec)]
              [percent? (and (> len 0)
                             (char=? (string-ref spec (- len 1)) #\%))]
              [digits (if percent? (substring spec 0 (- len 1)) spec)]
              [value (string->number digits)])
         (and value
              (cons (if percent? 'percent 'cells)
                    (inexact->exact (truncate value)))))))

(define (fit-border-title text width)
  (cond
    [(<= width 0) ""]
    [(<= (string-length text) width) text]
    [(<= width 3) (substring text 0 width)]
    [else (string-append (substring text 0 (- width 3)) "...")]))

(define (render-terminal-message! frame pane style)
  (render-terminal-message-at! frame pane (+ (area-x pane) 1) style))

(define (render-terminal-message-at! frame pane x style)
  (when (> (string-length *terminal-message*) 0)
    (define width (- (+ (area-x pane) (area-width pane)) x 1))
    (when (> width 0)
      (frame-set-string! frame
                         x
                         (area-y pane)
                         (fit-border-title *terminal-message* width)
                         style))))

(define (render-float-title! frame pane state style index)
  (define title (terminal-title state))
  (define width (max 0 (- (area-width pane) 2)))
  (define text (string-append " " (number->string (+ index 1)) ": " title " "))
  (when (> width 0)
    (frame-set-string! frame
                       (+ (area-x pane) 1)
                       (area-y pane)
                       (fit-border-title text width)
                       style))
  (+ (area-x pane) 1 (string-length (fit-border-title text width))))

(define (render-float-terminal group state rect frame)
  (define tabs (terminal-tabs-list group))
  (define active (terminal-tabs-active-index group))
  (define i 0)
  ;; Render the background floats first so the active one stays on top.
  (while (< i (length tabs))
    (unless (= i active)
      (render-float-term (list-ref tabs i) rect frame i #f))
    (set! i (+ i 1)))
  (render-float-term state rect frame active #t))

(define (render-float-term term rect frame index active?)
  (define pane (float-pane-area rect index))

  (cond
    [(not pane) void]

    [else
     (define session-id (Terminal-session-id term))
     (define focused (unbox (Terminal-focused? term)))

     (define text-rows (max 1 (- (area-height pane) 2)))
      (define text-cols (max 1 (- (area-width pane) 2)))

      (set-box! (Terminal-area term) pane)

      (define target-size (list text-rows text-cols))
      (unless (equal? (unbox (Terminal-size term)) target-size)
        (set-box! (Terminal-size term) target-size)
        (reset-copy-mode! term)
        (session-resize session-id text-rows text-cols))


     (define theme-fg
       (or (style->fg (theme->fg *helix.cx*)) Color/White))
     (define theme-bg
       (or (style->bg (theme->bg *helix.cx*)) Color/Black))
       (define border-base (terminal-border-active-style))
        (define border-style
          (if (and focused active?)
              border-base
              (style-fg (theme->bg *helix.cx*) Color/Gray)))



      (buffer/clear frame pane)

       (block/render frame
               pane
                 (make-block (theme->bg *helix.cx*)
                             border-style
                             "all"
                             "rounded"))




       (define x-offset (+ (area-x pane) 1))
       (define y-offset (+ (area-y pane) 1))

       (when active?
         (render-terminal-cells! session-id frame x-offset y-offset theme-fg theme-bg
                                 (unbox (Terminal-selection term)))

         (define cursor (Terminal-cursor term))
         (define cursor-pos (terminal-display-cursor term session-id text-rows text-cols))
         (define cursor-shown? (and focused cursor-pos))
         (set-box! (Terminal-cursor-shown? term) cursor-shown?)
         (when cursor-shown?
           (set-position-row! cursor (+ y-offset (car (cdr cursor-pos))))
           (set-position-col! cursor (+ x-offset (car cursor-pos)))))

       (unless active?
         (set-box! (Terminal-cursor-shown? term) #f))

        (define title-end-x
          (render-float-title! frame pane term border-style index))
        (render-terminal-message-at! frame pane title-end-x border-style)]))







(define (render-run! frame x-offset y-offset theme-fg theme-bg
                     x y fg bg attrs text selected)
  (define base (cell-style fg bg attrs theme-fg theme-bg))
  (define style (if (= selected 1) (style-with-reversed base) base))
  (frame-set-string! frame
                     (+ x-offset x)
                     (+ y-offset y)
                     text
                     style))

(define *render-selection-bias* 1000000)

(define (render-int value)
  (inexact->exact (truncate value)))

(define (render-terminal-cells! session-id frame x-offset y-offset theme-fg theme-bg selection)
  (define has-selection (and selection #t))
  (define x1 (+ *render-selection-bias*
                 (if selection (render-int (list-ref selection 0)) 0)))
  (define y1 (+ *render-selection-bias*
                 (if selection (render-int (list-ref selection 1)) 0)))
  (define x2 (+ *render-selection-bias*
                 (if selection (render-int (list-ref selection 2)) 0)))
  (define y2 (+ *render-selection-bias*
                 (if selection (render-int (list-ref selection 3)) 0)))
  (let loop ([values (session-render-runs session-id has-selection x1 y1 x2 y2)])
    (unless (null? values)
      (let* ([x (car values)]
             [tail1 (cdr values)]
             [y (car tail1)]
             [tail2 (cdr tail1)]
             [fg (car tail2)]
             [tail3 (cdr tail2)]
             [bg (car tail3)]
             [tail4 (cdr tail3)]
             [attrs (car tail4)]
             [tail5 (cdr tail4)]
             [text (car tail5)]
             [tail6 (cdr tail5)]
             [selected (car tail6)])
        (render-run! frame x-offset y-offset theme-fg theme-bg
                     x y fg bg attrs text selected)
        (loop (cdr tail6))))))

(define (cell-selected? selection x y)
  (and selection
       (let ([x1 (list-ref selection 0)]
             [y1 (list-ref selection 1)]
             [x2 (list-ref selection 2)]
             [y2 (list-ref selection 3)])
         (cond
           [(or (< y y1) (> y y2)) #f]
           [(= y1 y2) (and (>= x x1) (< x x2))]
           [(= y y1) (>= x x1)]
           [(= y y2) (< x x2)]
           [else #t]))))

(define (cell-style fg bg attrs theme-fg theme-bg)
  (define inverse? (ghost-bit? attrs 4))
  (define actual-fg (if (< fg 0) theme-fg (unpack-color fg)))
  (define actual-bg (if (< bg 0) theme-bg (unpack-color bg)))

  (define base (style))
  (set-style-fg! base (if inverse? actual-bg actual-fg))
  (set-style-bg! base (if inverse? actual-fg actual-bg))

  (define bold-style (if (ghost-bit? attrs 0) (style-with-bold base) base))
  (define italic-style
    (if (ghost-bit? attrs 1) (style-with-italics bold-style) bold-style))
  (define faint-style
    (if (ghost-bit? attrs 2) (style-with-dim italic-style) italic-style))
  (define crossed-style
    (if (ghost-bit? attrs 6)
        (style-with-crossed-out faint-style)
        faint-style))
  (if (ghost-bit? attrs 8)
      (style-underline-style crossed-style Underline/Line)
      crossed-style))

(define (ghost-bit? value bit)
  (odd? (quotient value (expt 2 bit))))

(define (unpack-color value)
  (Color/rgb (quotient value 65536)
             (quotient (modulo value 65536) 256)
             (modulo value 256)))

(define (terminal-event-handler group event)
  (define direction (TerminalTabs-direction group))
  (define state (terminal-tabs-active-term group))
  (define tabs? (not (eq? direction 'right)))
  (define selected-tab
    (and tabs? (key-event? event) (terminal-select-tab-index event)))
  (cond
     [(and (key-event? event)
           (terminal-toggle-trigger? event))
      (toggle-terminal 'bottom)
      event-result/consume]


    [(terminal-toggle-right-trigger? event)
     (toggle-terminal 'right)
     event-result/consume]

    [(terminal-toggle-float-trigger? event)
     (toggle-terminal 'float)
     event-result/consume]

    [(terminal-new-float-trigger? event)
     (new-floating-terminal-tab!)
     event-result/consume]

    [(not (and state (unbox (Terminal-active state))))
     event-result/ignore]

    [(mouse-event? event)
     (handle-mouse-event group event)]

    ;; Ctrl-[: previous pane; Ctrl-] / Ctrl-5: next pane.
    [(and (key-event? event)
          (terminal-cycle-prev-trigger? event))
     (terminal-cycle-prev)
     event-result/consume]

     [(and (key-event? event)
           (terminal-cycle-next-trigger? event))
      (terminal-cycle)
      event-result/consume]

     [(and (key-event? event)
           (terminal-resize-smaller-trigger? event))
      (terminal-resize-focused -1)
      event-result/consume]

     [(and (key-event? event)
           (terminal-resize-larger-trigger? event))
      (terminal-resize-focused 1)
      event-result/consume]

     [(not (unbox (Terminal-focused? state)))
      event-result/ignore]


     [(and (key-event? event)
           (terminal-copy-mode-trigger? event))
      (if (copy-mode-active? state)
          (exit-copy-mode! state #t)
          (enter-copy-mode! state))
      event-result/consume]

     [(and tabs? (terminal-new-tab-trigger? event))

     (new-terminal-tab direction)
     event-result/consume]

    [(and tabs? (terminal-next-tab-trigger? event))
     (switch-terminal-tab-relative direction 1)
     event-result/consume]

    [(and tabs? (terminal-prev-tab-trigger? event))
     (switch-terminal-tab-relative direction -1)
     event-result/consume]

    [selected-tab
     (switch-terminal-tab! direction selected-tab)
     event-result/consume]

     ;; Ctrl-D: close the active tab (and the pane when it was the last).

     [(and (key-event? event)
           (not (copy-mode-active? state))
           (let ([c (key-event-char event)])
              (and c
                   (char=? c #\d)
                   (ghost-bit? (or (key-event-modifier event) 0) 1)
                   (session-foreground-shell? (Terminal-session-id state)))))

      (close-terminal-tab direction)
     event-result/consume]

    [(key-event? event)
     (handle-key-event state event)
     event-result/consume]

     [(paste-event? event)
      (terminal-reveal-prompt! state)
      (let ([status (session-paste (Terminal-session-id state) (paste-event-string event))])
        (cond
          [(string=? status "rejected")
           (set-terminal-message! "Unsafe paste rejected")]
          [(string=? status "error")
           (set-terminal-message! "Paste failed")])
        event-result/consume)]

    [else event-result/ignore]))

(define (terminal-alt-key? event c)
  (and (key-event? event)
       (ghost-bit? (or (key-event-modifier event) 0) 2)
       (let ([actual (key-event-char event)])
         (and actual (char=? actual c)))))

(define (terminal-new-tab-trigger? event)
  (terminal-ctrl-key? event #\t))

(define (terminal-new-float-trigger? event)
  (and (key-event? event)
       (let ([mods (or (key-event-modifier event) 0)]
             [c (key-event-char event)])
         (and c
              (= (char->integer c) 20)
              (or (ghost-bit? mods 1) (= mods 0))))))

(define (terminal-next-tab-trigger? event)
  (terminal-alt-key? event #\n))

(define (terminal-prev-tab-trigger? event)
  (terminal-alt-key? event #\p))

(define (terminal-select-tab-index event)
  (define c (key-event-char event))
  (and (ghost-bit? (or (key-event-modifier event) 0) 2)
       c
       (let ([code (char->integer c)])
         (and (>= code (char->integer #\1))
              (<= code (char->integer #\9))
              (- code (char->integer #\1))))))

(define (terminal-toggle-trigger? event)
  (let ([mods (or (key-event-modifier event) 0)]
        [c (key-event-char event)])
    (and c
        (or (= (char->integer c) 7)
            (= (char->integer c) 31)
            (and (ghost-bit? mods 1)
                 (or (char=? c #\7)
                     (char=? c #\g)
                     (char=? c #\/)
                     (char=? c #\')))))))

(define (terminal-ctrl-key? event ch)
  (and (key-event? event)
       (let ([mods (or (key-event-modifier event) 0)]
             [actual (key-event-char event)])
         (and actual
              (ghost-bit? mods 1)
              (char=? actual ch)))))

(define (terminal-resize-smaller-trigger? event)
  (terminal-ctrl-key? event #\-))

(define (terminal-resize-larger-trigger? event)
  (terminal-ctrl-key? event #\+))

(define (terminal-toggle-right-trigger? event)
  (let ([mods (or (key-event-modifier event) 0)]
        [c (key-event-char event)])
    (and c
        (or (= (char->integer c) 28)
            (and (ghost-bit? mods 1)
                 (or (char=? c #\4)
                     (char=? c #\\)))))))

(define (terminal-cycle-prev-trigger? event)
  (terminal-ctrl-key? event #\[))

(define (terminal-cycle-next-trigger? event)
  (or (terminal-ctrl-key? event #\])
      (terminal-ctrl-key? event #\5)))

(define (terminal-toggle-float-trigger? event)
  (or (terminal-ctrl-key? event #\f)
      (terminal-ctrl-key? event #\`)
      (and (key-event? event)
           (ghost-bit? (or (key-event-modifier event) 0) 1)
           (let ([c (key-event-char event)])
             (and c
                  (or (= (char->integer c) 0)
                      (= (char->integer c) 32)))))))

(define (terminal-global-key-handler _ event)
  (cond
    [(terminal-toggle-trigger? event)
     (toggle-terminal 'bottom)
     event-result/consume]

    [(terminal-toggle-right-trigger? event)
     (toggle-terminal 'right)
     event-result/consume]

    [(terminal-toggle-float-trigger? event)
     (toggle-terminal 'float)
     event-result/consume]

    [(terminal-cycle-prev-trigger? event)
     (terminal-cycle-prev)
     event-result/consume]

     [(terminal-cycle-next-trigger? event)
      (terminal-cycle)
      event-result/consume]

     [(terminal-resize-smaller-trigger? event)
      (terminal-resize-focused -1)
      event-result/consume]

     [(terminal-resize-larger-trigger? event)
      (terminal-resize-focused 1)
      event-result/consume]

     [(terminal-new-float-trigger? event)

     (new-floating-terminal-tab!)
     event-result/consume]

    [else event-result/ignore]))

(define *global-keys-installed?* #f)

(define (install-global-keys!)
  (unless *global-keys-installed?*
    (set! *global-keys-installed?* #t)
    (pop-last-component-by-name! "ghosterm-global-keys")
    (push-component!
     (new-component! "ghosterm-global-keys"
                     #f
                     #f
                     (hash "handle_event" terminal-global-key-handler
                           "restore" 'ghosterm-restore!)))))

(define (terminal-copy-mode-trigger? event)
  (and (key-event? event)
       (let ([mods (or (key-event-modifier event) 0)]
             [c (key-event-char event)])
         (and c
              (ghost-bit? mods 1)
              (or (char=? c #\x)
                  (char=? c #\X))))))

(define (terminal-cursor-handler group _rect)
  (define state (terminal-tabs-active-term group))
  (if (and state
           (unbox (Terminal-active state))
           (unbox (Terminal-focused? state))
           (unbox (Terminal-cursor-shown? state)))
      (Terminal-cursor state)
      #f))

(define (copy-mode-active? state)
  (unbox (Terminal-copy-mode? state)))

(define (reset-copy-mode! state)
  (set-box! (Terminal-copy-mode? state) #f)
  (set-box! (Terminal-copy-selection-mode state) 'none)
  (set-box! (Terminal-selection state) #f))

(define (copy-mode-limit value high)
  (min (max 0 high) (max 0 value)))

(define (copy-mode-size state)
  (or (unbox (Terminal-size state)) (list 24 80)))

(define (copy-mode-position state)
  (define cursor (Terminal-copy-cursor state))
  (list (position-col cursor) (position-row cursor)))

(define (sync-copy-selection! state)
  (define mode (unbox (Terminal-copy-selection-mode state)))
  (define rows (car (copy-mode-size state)))
  (define max-row (- rows 1))
  (cond
    [(eq? mode 'cell)
     (let* ([anchor (Terminal-copy-anchor state)]
            [cursor (Terminal-copy-cursor state)]
            [ax (position-col anchor)]
            [ay (copy-mode-limit (position-row anchor) max-row)]
            [cx (position-col cursor)]
            [cy (copy-mode-limit (position-row cursor) max-row)])
        (set-box! (Terminal-selection state)
                  (cond
                    [(< cy ay) (list cx cy ax ay)]
                    [(and (= cy ay) (< cx ax)) (list cx cy ax ay)]
                    [else (list ax ay cx cy)])))]
    [(eq? mode 'line)
     (let* ([anchor (Terminal-copy-anchor state)]
            [cursor (Terminal-copy-cursor state)]
            [cols (car (cdr (copy-mode-size state)))]
            [ay (copy-mode-limit (position-row anchor) max-row)]
            [cy (copy-mode-limit (position-row cursor) max-row)])
        (set-box! (Terminal-selection state)
                  (list 0 (min ay cy) cols (max ay cy))))]
    [else
     (set-box! (Terminal-selection state) #f)]))

(define (set-copy-mode-position! state x y)

  (define size (copy-mode-size state))
  (define rows (car size))
  (define cols (car (cdr size)))
  (define cursor (Terminal-copy-cursor state))
  (set-position-col! cursor (copy-mode-limit x (- cols 1)))
  (set-position-row! cursor (copy-mode-limit y (- rows 1)))
  (sync-copy-selection! state))

(define (enter-copy-mode! state)
  (define size (copy-mode-size state))
  (define rows (car size))
  (define cols (car (cdr size)))
  (define session-id (Terminal-session-id state))
  (define anchor (Terminal-copy-anchor state))
  (set-position-col! anchor (copy-mode-limit (session-cursor-x session-id) (- cols 1)))
  (set-position-row! anchor (copy-mode-limit (session-cursor-y session-id) (- rows 1)))
  (set-box! (Terminal-copy-mode? state) #t)
  (set-box! (Terminal-copy-selection-mode state) 'none)
  (set-box! (Terminal-selection state) #f)
  (set-copy-mode-position! state (position-col anchor) (position-row anchor))
  (set-terminal-message! "Copy mode: h/j/k/l move, v select, y copy, Esc exit")
  (helix.redraw))

(define (exit-copy-mode! state scroll-bottom?)
  (when scroll-bottom?
    (session-scroll-bottom (Terminal-session-id state)))
  (reset-copy-mode! state)
  (set-terminal-message! "")
  (helix.redraw))

(define (start-copy-selection! state mode)
  (define cursor (Terminal-copy-cursor state))
  (define anchor (Terminal-copy-anchor state))
  (define current (unbox (Terminal-copy-selection-mode state)))
  (define next (if (eq? current mode) 'none mode))
  (set-position-col! anchor (position-col cursor))
  (set-position-row! anchor (position-row cursor))
  (set-box! (Terminal-copy-selection-mode state) next)
  (sync-copy-selection! state))

(define (swap-copy-ends! state)
  (define cursor (Terminal-copy-cursor state))
  (define anchor (Terminal-copy-anchor state))
  (define cx (position-col cursor))
  (define cy (position-row cursor))
  (set-position-col! cursor (position-col anchor))
  (set-position-row! cursor
                     (copy-mode-limit (position-row anchor)
                                      (- (car (copy-mode-size state)) 1)))
  (set-position-col! anchor cx)

  (set-position-row! anchor cy)
  (sync-copy-selection! state))

(define (shift-copy-positions-y! state delta)
  (unless (= delta 0)
    (define size (copy-mode-size state))
    (define rows (car size))
    (define cursor (Terminal-copy-cursor state))
    (define anchor (Terminal-copy-anchor state))
    (set-position-row! cursor (copy-mode-limit (+ (position-row cursor) delta) (- rows 1)))
    (set-position-row! anchor (+ (position-row anchor) delta))
    (sync-copy-selection! state)))

(define (copy-mode-scroll! state amount)
  (unless (= amount 0)
    (define session-id (Terminal-session-id state))
    (define before (session-scroll-offset session-id))
    (if (> amount 0)
        (session-scroll-down session-id amount)
        (session-scroll-up session-id (- amount)))
    (shift-copy-positions-y! state (- before (session-scroll-offset session-id)))))

(define (copy-mode-move-vertical! state x y)
  (define rows (car (copy-mode-size state)))
  (cond
    [(< y 0)
     (copy-mode-scroll! state -1)
     (set-copy-mode-position! state x 0)]
    [(>= y rows)
     (copy-mode-scroll! state 1)
     (set-copy-mode-position! state x (- rows 1))]
    [else
     (set-copy-mode-position! state x y)]))

(define (copy-mode-prompt-scroll! state up?)
  (define session-id (Terminal-session-id state))
  (define before (session-scroll-offset session-id))
  (if up?
      (session-scroll-prompt-up session-id)
      (session-scroll-prompt-down session-id))
  (shift-copy-positions-y! state (- before (session-scroll-offset session-id))))

(define (copy-mode-scroll-edge! state top?)
  (define session-id (Terminal-session-id state))
  (define before (session-scroll-offset session-id))
  (define size (copy-mode-size state))
  (define rows (car size))
  (if top?
      (begin
        (session-scroll-top session-id)
        (shift-copy-positions-y! state (- before (session-scroll-offset session-id)))
        (set-copy-mode-position! state (car (copy-mode-position state)) 0))
      (begin
        (session-scroll-bottom session-id)
        (shift-copy-positions-y! state (- before (session-scroll-offset session-id)))
        (set-copy-mode-position! state
                                 (car (copy-mode-position state))
                                 (- rows 1)))))

(define (copy-mode-line-text state y)
  (define cols (car (cdr (copy-mode-size state))))
  (terminal-row-text (Terminal-session-id state) y cols))

(define (line-first-nonspace line cols)
  (let loop ([i 0])
    (cond
      [(>= i cols) 0]
      [(char-whitespace? (string-ref line i)) (loop (+ i 1))]
      [else i])))

(define (line-last-nonspace line cols)
  (let loop ([i (- cols 1)])
    (cond
      [(< i 0) #f]
      [(char-whitespace? (string-ref line i)) (loop (- i 1))]
      [else i])))

(define (line-word-end line from cols)
  (let loop ([i from] [last #f])
    (cond
      [(>= i cols) last]
      [(char-whitespace? (string-ref line i))
       (if last last (loop (+ i 1) #f))]
      [else (loop (+ i 1) i)])))

(define (copy-mode-forward-word! state)
  (define size (copy-mode-size state))
  (define rows (car size))
  (define cols (car (cdr size)))
  (define pos (copy-mode-position state))
  (let loop ([x (+ (car pos) 1)] [y (car (cdr pos))])
    (cond
      [(>= y rows) (set-copy-mode-position! state (- cols 1) (- rows 1))]
      [(>= x cols) (loop 0 (+ y 1))]
      [(char-whitespace? (string-ref (copy-mode-line-text state y) x))
       (loop (+ x 1) y)]
      [else (set-copy-mode-position! state x y)])))

(define (copy-mode-backward-word! state)
  (define size (copy-mode-size state))
  (define cols (car (cdr size)))
  (define pos (copy-mode-position state))
  (let loop ([x (- (car pos) 1)] [y (car (cdr pos))])
    (cond
      [(< y 0) (set-copy-mode-position! state 0 0)]
      [(< x 0) (loop (- cols 1) (- y 1))]
      [(char-whitespace? (string-ref (copy-mode-line-text state y) x))
       (loop (- x 1) y)]
      [else (set-copy-mode-position! state x y)])))

(define (copy-mode-word-end! state)
  (define size (copy-mode-size state))
  (define rows (car size))
  (define cols (car (cdr size)))
  (define pos (copy-mode-position state))
  (let loop ([x (car pos)] [y (car (cdr pos))])
    (cond
      [(>= y rows) (set-copy-mode-position! state (- cols 1) (- rows 1))]
      [else
       (let ([end (line-word-end (copy-mode-line-text state y) x cols)])
         (if end
             (set-copy-mode-position! state end y)
             (loop 0 (+ y 1))))])))

(define (copy-mode-yank! state)
  (define selection (unbox (Terminal-selection state)))
  (when (or (not selection) (selection-empty? selection))
    (let* ([cursor (Terminal-copy-cursor state)]
           [anchor (Terminal-copy-anchor state)])
      (set-position-col! anchor (position-col cursor))
      (set-position-row! anchor (position-row cursor))
      (set-box! (Terminal-copy-selection-mode state) 'line)
      (sync-copy-selection! state)))
  (copy-selection! state #f)
  (exit-copy-mode! state #t))

(define (copy-mode-write! state)
  (define selection (unbox (Terminal-selection state)))
  (when (or (not selection) (selection-empty? selection))
    (let* ([cursor (Terminal-copy-cursor state)]
           [anchor (Terminal-copy-anchor state)])
      (set-position-col! anchor (position-col cursor))
      (set-position-row! anchor (position-row cursor))
      (set-box! (Terminal-copy-selection-mode state) 'line)
      (sync-copy-selection! state)))
  (write-selection-to-scratch! state)
  (exit-copy-mode! state #t))

(define (handle-copy-mode-key state event)
  (define c (key-event-char event))
  (define mods (or (key-event-modifier event) 0))
  (define size (copy-mode-size state))
  (define rows (car size))
  (define cols (car (cdr size)))
  (define pos (copy-mode-position state))
  (define x (car pos))
  (define y (car (cdr pos)))
  (define ctrl? (ghost-bit? mods 1))
  (define alt? (ghost-bit? mods 2))
  (define (plain ch)
    (and c
         (or (= mods 0) (= mods 1))
         (char=? c ch)))
  (define (ctrl ch)
    (and c ctrl? (char=? c ch)))
  (define (alt ch)
    (and c alt? (not ctrl?) (char=? c ch)))
  (cond
    [(key-event-escape? event) (exit-copy-mode! state #t)]
    [(plain #\q) (exit-copy-mode! state #t)]
    [(plain #\y) (copy-mode-yank! state)]
    [(plain #\w) (copy-mode-write! state)]
    [(plain #\v) (start-copy-selection! state 'cell)]
    [(plain #\V) (start-copy-selection! state 'line)]
    [(ctrl #\v) (start-copy-selection! state 'cell)]
    [(plain #\o) (swap-copy-ends! state)]
    [(or (plain #\h) (key-event-left? event)) (set-copy-mode-position! state (- x 1) y)]
    [(or (plain #\l) (key-event-right? event)) (set-copy-mode-position! state (+ x 1) y)]
    [(or (plain #\k) (key-event-up? event)) (copy-mode-move-vertical! state x (- y 1))]
    [(or (plain #\j) (key-event-down? event)) (copy-mode-move-vertical! state x (+ y 1))]
    [(plain #\w) (copy-mode-forward-word! state)]
    [(plain #\b) (copy-mode-backward-word! state)]
    [(plain #\e) (copy-mode-word-end! state)]
    [(plain #\0) (set-copy-mode-position! state 0 y)]
    [(plain #\^)
     (set-copy-mode-position!
      state
      (line-first-nonspace (copy-mode-line-text state y) cols)
      y)]
    [(or (plain #\$) (key-event-end? event))
     (let ([end (line-last-nonspace (copy-mode-line-text state y) cols)])
       (set-copy-mode-position! state (or end (- cols 1)) y))]
    [(key-event-home? event) (set-copy-mode-position! state 0 y)]
    [(key-event-enter? event) (set-copy-mode-position! state 0 (+ y 1))]
    [(plain #\g) (copy-mode-scroll-edge! state #t)]
    [(plain #\G) (copy-mode-scroll-edge! state #f)]
    [(key-event-page-up? event) (copy-mode-scroll! state (- (max 1 (quotient rows 2))))]
    [(key-event-page-down? event) (copy-mode-scroll! state (max 1 (quotient rows 2)))]
    [(ctrl #\b) (copy-mode-scroll! state (- (max 1 (quotient rows 2))))]
    [(ctrl #\f) (copy-mode-scroll! state (max 1 (quotient rows 2)))]
    [(ctrl #\u) (copy-mode-scroll! state (- (max 1 (quotient rows 4))))]
    [(ctrl #\d) (copy-mode-scroll! state (max 1 (quotient rows 4)))]
    [(alt #\p) (copy-mode-prompt-scroll! state #t)]
    [(alt #\n) (copy-mode-prompt-scroll! state #f)]
    [else void]))

(define (handle-key-event state event)
  (define session-id (Terminal-session-id state))
  (define mods (or (key-event-modifier event) 0))
  (define c (key-event-char event))

  (unless (copy-mode-active? state)
    (terminal-reveal-prompt! state))

  (cond
    [(copy-mode-active? state)
     (handle-copy-mode-key state event)]

    [(and (or (key-event-backspace? event) (key-event-delete? event))
          (ghost-bit? mods 2))
     (session-write session-id "\x1b;\x7f;")]

    [(key-event-backspace? event) (session-write session-id (string (integer->char 127)))]
    [(key-event-enter? event)
     (session-write session-id (if (ghost-bit? mods 0) "\n" "\r"))]
    [(key-event-tab? event)
     (if (ghost-bit? mods 0)
         (session-write session-id "\x1b;[Z")
         (session-write session-id (string (integer->char 9))))]
    [(key-event-escape? event) (session-write session-id (string (integer->char 27)))]
    [(key-event-up? event) (send-csi session-id "A" mods)]
    [(key-event-down? event) (send-csi session-id "B" mods)]
    [(key-event-right? event) (send-csi session-id "C" mods)]
    [(key-event-left? event) (send-csi session-id "D" mods)]
    [(key-event-home? event) (send-csi session-id "H" mods)]
    [(key-event-end? event) (send-csi session-id "F" mods)]
    [(key-event-page-up? event) (send-tilde session-id "5" mods)]
    [(key-event-page-down? event) (send-tilde session-id "6" mods)]
    [(key-event-insert? event) (send-tilde session-id "2" mods)]
    [(key-event-delete? event) (send-tilde session-id "3" mods)]
    [(key-event-F? event 1) (send-function-key session-id 1)]
    [(key-event-F? event 2) (send-function-key session-id 2)]
    [(key-event-F? event 3) (send-function-key session-id 3)]
    [(key-event-F? event 4) (send-function-key session-id 4)]
    [(key-event-F? event 5) (send-function-key session-id 5)]
    [(key-event-F? event 6) (send-function-key session-id 6)]
    [(key-event-F? event 7) (send-function-key session-id 7)]
    [(key-event-F? event 8) (send-function-key session-id 8)]
    [(key-event-F? event 9) (send-function-key session-id 9)]
    [(key-event-F? event 10) (send-function-key session-id 10)]
    [(key-event-F? event 11) (send-function-key session-id 11)]
    [(key-event-F? event 12) (send-function-key session-id 12)]
    [else (if c (send-character session-id c mods) void)]))

(define (send-csi session-id final mods)
  (if (= mods 0)
      (session-write session-id (string-append "\x1b;[" final))
      (session-write session-id
                 (string-append "\x1b;[1;"
                                (number->string (xterm-modifier mods))
                                final))))

(define (send-tilde session-id code mods)
  (if (= mods 0)
      (session-write session-id (string-append "\x1b;[" code "~"))
      (session-write session-id
                 (string-append "\x1b;["
                                code
                                ";"
                                (number->string (xterm-modifier mods))
                                "~"))))

(define (send-function-key session-id number)
  (define sequence
    (cond
      [(= number 1) "\x1b;OP"]
      [(= number 2) "\x1b;OQ"]
      [(= number 3) "\x1b;OR"]
      [(= number 4) "\x1b;OS"]
      [(= number 5) "\x1b;[15~"]
      [(= number 6) "\x1b;[17~"]
      [(= number 7) "\x1b;[18~"]
      [(= number 8) "\x1b;[19~"]
      [(= number 9) "\x1b;[20~"]
      [(= number 10) "\x1b;[21~"]
      [(= number 11) "\x1b;[23~"]
      [(= number 12) "\x1b;[24~"]
      [else #f]))
  (when sequence (session-write session-id sequence)))

(define (send-character session-id c mods)
  (define alt? (ghost-bit? mods 2))
  (define ctrl? (ghost-bit? mods 1))
  (define control (if ctrl? (ctrl-char c) #f))
  (when alt? (session-write session-id (string (integer->char 27))))
  (cond
    [control (session-write session-id (string control))]
    [else (session-write session-id (string c))]))

(define (ctrl-char c)
  (define code (char->integer c))
  (cond
    [(and (>= code 65) (<= code 90)) (integer->char (- code 64))]
    [(and (>= code 97) (<= code 122)) (integer->char (- code 96))]
    [(= code 32) (integer->char 0)]
    [(= code 63) (integer->char 127)]
    [else #f]))

(define (xterm-modifier mods)
    (+ 1
        (if (ghost-bit? mods 0) 1 0)
        (if (ghost-bit? mods 2) 2 0)
        (if (ghost-bit? mods 1) 4 0)
        (if (ghost-bit? mods 3) 8 0)))

(define (new-floating-terminal-tab!)
  (if (terminal-visible? 'float)
      (begin
        (new-terminal-tab 'float)
        (focus-terminal! 'float)
        (raise-terminal-components!))
      (show-terminal 'float)))

(define (toggle-terminal direction)
  (define term (terminal-active-term direction))
  (if (and term (unbox (Terminal-active term)))
      (hide-terminal direction)
      (show-terminal direction)))

(define (hide-terminal direction . maybe-restore?)
  (define restore? (or (null? maybe-restore?) (car maybe-restore?)))
  (define term (terminal-active-term direction))
  (define group (terminal-get direction))

  (when term
    (define was-focused? (unbox (Terminal-focused? term)))
    (define switch-back (and restore? was-focused? *switch-back-direction*))
    (set-terminal-focused! term #f)
    (set-box! (Terminal-active term) #f)
    (save-terminal-group! group)
    (reset-copy-mode! term)

    (when (and group (unbox (TerminalTabs-pushed? group)))
      (pop-last-component! (component-name direction))
      (set-box! (TerminalTabs-pushed? group) #f))


    (raise-terminal-components!)

    (when was-focused?
      (when (eq? *focused-direction* direction)
        (set! *focused-direction* #f))
      (define restored?
        (and switch-back
             (not (eq? switch-back direction))
             (restore-switch-back-terminal!)))
      (unless restored?
        (restore-editor-cursor!)
        (auto-reload-editor!)))

    (helix.redraw)))

(define (close-terminal-tab direction)
  (define group (terminal-get direction))
  (when group
    (let* ([tabs (terminal-tabs-list group)]
           [index (terminal-tabs-active-index group)])
      (when (< index (length tabs))
        (let* ([term (list-ref tabs index)]
               [was-focused? (unbox (Terminal-focused? term))])
          (set-box! (Terminal-active term) #f)
          (set-terminal-focused! term #f)
          (set-box! (Terminal-cursor-shown? term) #f)
          (set-box! (Terminal-kill-switch term) #t)
          (session-destroy (Terminal-session-id term))
          (let ([remaining (remove-list-at tabs index)])
            (set-box! (TerminalTabs-tabs group) remaining)
            (if (null? remaining)
                (begin
                  (when (unbox (TerminalTabs-pushed? group))
                    (pop-last-component! (component-name direction))
                    (set-box! (TerminalTabs-pushed? group) #f))
                    (terminal-remove! direction)
                    (layout-remove-group (direction-id direction))
                    (raise-terminal-components!)
                    (when was-focused?

                     (when (eq? *focused-direction* direction)

                      (set! *focused-direction* #f))
                    (restore-editor-cursor!)
                    (auto-reload-editor!)))

                (begin
                  (set-box! (TerminalTabs-active group)
                            (min index (- (length remaining) 1)))
                  (let ([new-term (terminal-tabs-active-term group)])
                    (set-box! (Terminal-active new-term) #t)
                    (set-terminal-focused! new-term was-focused?)))))
          (when (terminal-get direction)
            (save-terminal-group! group))
          (helix.redraw))))))

(define (auto-save-editor!)
  (let ([doc (editor->doc-id (editor-focus))])
    (when (and (editor-document->path doc)
               (editor-document-dirty? doc))
      (helix.write))))

(define (auto-reload-editor!)
  (unless (editor-has-dirty-documents?)
    (helix.reload-all)))

(define (editor-has-dirty-documents?)
  (let loop ([docs (editor-all-documents)])
    (cond
      [(null? docs) #f]
      [(editor-document-dirty? (car docs)) #t]
      [else (loop (cdr docs))])))

(define *editor-cursor-shapes* #f)

(define (save-editor-cursor-shapes!)
  (unless *editor-cursor-shapes*
    (set! *editor-cursor-shapes*
      (list
        (string->symbol
          (get-config-option-value "cursor-shape.normal"))
        (string->symbol
          (get-config-option-value "cursor-shape.insert"))
        (string->symbol
          (get-config-option-value "cursor-shape.select"))))))

(define (hide-editor-cursor!)
  (cursor-shape
    #:normal 'hidden
    #:insert 'hidden
    #:select 'hidden))

(define (restore-editor-cursor!)
  (when *editor-cursor-shapes*
    (cursor-shape
      #:normal (list-ref *editor-cursor-shapes* 0)
      #:insert (list-ref *editor-cursor-shapes* 1)
      #:select (list-ref *editor-cursor-shapes* 2))))

(define (terminal-run-in direction command)
  (terminal-write-in direction command "\r"))

(define (terminal-send-text-in direction command)
  (terminal-write-in direction command ""))

(define (terminal-write-in direction command suffix)
  (define result (expand command))
  (if (not (hash-ref result 'ok))
    (set-terminal-message! (hash-ref result 'error))
    (let ([command (hash-ref result 'text)])
      (if (string=? command "")
        (set-terminal-message! "terminal-exec: missing command")
        (begin
          (show-terminal direction)
          (let ([term (terminal-active-term direction)])
            (when term
              (define session-id (Terminal-session-id term))
              (let ([status (session-paste session-id command)])
                (cond
                  [(string=? status "rejected")
                    (set-terminal-message! "Unsafe paste rejected")]
                  [(string=? status "error")
                    (set-terminal-message! "Paste failed")]
                  [else
                    (unless (string=? suffix "")
                      (session-write session-id suffix))]))
              (helix.redraw))))))))

(define (terminal-join-command args)
  (string-join args " "))

(define (mouse-inside-terminal? state event)
  (define pane (unbox (Terminal-area state)))
  (and pane
       (>= (event-mouse-col event) (area-x pane))
       (< (event-mouse-col event) (+ (area-x pane) (area-width pane)))
       (>= (event-mouse-row event) (area-y pane))
       (< (event-mouse-row event) (+ (area-y pane) (area-height pane)))))

(define (terminal-cell-at state event)
  (define pane (unbox (Terminal-area state)))
  (define size (unbox (Terminal-size state)))
  (if (and pane size)
      (let* ([rows (car size)]
             [cols (car (cdr size))]
             [right? (eq? (Terminal-direction state) 'right)]
              [float? (eq? (Terminal-direction state) 'float)]
             [origin-x (+ (area-x pane) (if (or right? float?) 1 0))]
             [origin-y (+ (area-y pane) (if right? 0 1))]
             [x (- (event-mouse-col event) origin-x)]
             [y (- (event-mouse-row event) origin-y)])
        (and (>= x 0) (< x cols) (>= y 0) (< y rows) (list x y)))
      #f))

(define (start-selection! state cell)
  (define x (car cell))
  (define y (car (cdr cell)))
  (set-box! (Terminal-selection state) (list x y x y)))

(define (update-selection! state cell)
  (define selection (unbox (Terminal-selection state)))
  (when selection
    (let ([x1 (list-ref selection 0)]
          [y1 (list-ref selection 1)]
          [x2 (car cell)]
          [y2 (car (cdr cell))])
      (set-box! (Terminal-selection state)
                (cond
                  [(< y2 y1) (list x2 y2 x1 y1)]
                  [(and (= y2 y1) (< x2 x1)) (list x2 y2 x1 y1)]
                  [else (list x1 y1 x2 y2)])))))

(define (selection-empty? selection)
  (and selection
       (= (list-ref selection 0) (list-ref selection 2))
       (= (list-ref selection 1) (list-ref selection 3))))

(define (shift-selection-y! state delta)
  (unless (= delta 0)
    (define selection (unbox (Terminal-selection state)))
    (when selection
      (set-box! (Terminal-selection state)
                (list (list-ref selection 0)
                      (+ (list-ref selection 1) delta)
                      (list-ref selection 2)
                      (+ (list-ref selection 3) delta))))))

(define (scroll-active-terminal! group kind event)
  (define state (terminal-tabs-active-term group))
  (when state
    (define session-id (Terminal-session-id state))
    (define cell (terminal-cell-at state event))
    (define button (if (= kind 11) 64 65))
    (define sequence
      (and cell (session-mouse-event session-id button (car cell) (car (cdr cell)))))
    (if (and sequence (not (string=? sequence "")))
        (session-write session-id sequence)
        (let* ([selection (unbox (Terminal-selection state))]
               [before (and selection (session-scroll-offset session-id))])
          (cond
            [(= kind 10) (session-scroll-down session-id 3)]
            [(= kind 11) (session-scroll-up session-id 3)])
          (when before
            (shift-selection-y! state (- before (session-scroll-offset session-id))))))))

(define (copy-mode-range state)
  (define session-id (Terminal-session-id state))
  (define size (copy-mode-size state))
  (define cols (car (cdr size)))
  (define offset (session-scroll-offset session-id))
  (define anchor (Terminal-copy-anchor state))
  (define cursor (Terminal-copy-cursor state))
  (define ax (position-col anchor))
  (define ay (+ offset (position-row anchor)))
  (define cx (position-col cursor))
  (define cy (+ offset (position-row cursor)))
  (if (eq? (unbox (Terminal-copy-selection-mode state)) 'line)
      (list 0 (min ay cy) cols (max ay cy))
      (if (or (< cy ay) (and (= cy ay) (< cx ax)))
          (list cx cy ax ay)
          (list ax ay cx cy))))

(define (trim-trailing-whitespace text)
  (let loop ([end (string-length text)])
    (cond
      [(<= end 0) ""]
      [(char-whitespace? (string-ref text (- end 1))) (loop (- end 1))]
      [else (substring text 0 end)])))

(define (screen-row-copy-text session-id row start end)
  (trim-trailing-whitespace (session-screen-row-text session-id row start end)))

(define (visible-row-copy-text session-id row start end cols)
  (trim-trailing-whitespace (substring (terminal-row-text session-id row cols) start end)))

(define (screen-rows-text session-id from to cols)
  (let loop ([y from] [acc '()])
    (if (>= y to)
        (reverse acc)
        (loop (+ y 1) (cons (screen-row-copy-text session-id y 0 cols) acc)))))

(define (copy-mode-selection->text state)
  (define session-id (Terminal-session-id state))
  (define cols (car (cdr (copy-mode-size state))))
  (define range (copy-mode-range state))
  (define x1 (list-ref range 0))
  (define y1 (list-ref range 1))
  (define x2 (list-ref range 2))
  (define y2 (list-ref range 3))
  (if (= y1 y2)
      (screen-row-copy-text session-id y1 x1 x2)
      (string-join
       (append
        (list (screen-row-copy-text session-id y1 x1 cols))
        (screen-rows-text session-id (+ y1 1) y2 cols)
        (list (screen-row-copy-text session-id y2 0 x2)))
       "\n")))

(define (selection->text state selection)
  (if (copy-mode-active? state)
      (copy-mode-selection->text state)
      (let ([size (unbox (Terminal-size state))])
        (if (not size)
            ""
            (let* ([cols (car (cdr size))]
                   [session-id (Terminal-session-id state)]
                   [x1 (min cols (list-ref selection 0))]
                   [y1 (list-ref selection 1)]
                   [x2 (min cols (list-ref selection 2))]
                   [y2 (list-ref selection 3)])
              (if (= y1 y2)
                  (visible-row-copy-text session-id y1 x1 x2 cols)
                  (string-join
                   (append
                    (list (visible-row-copy-text session-id y1 x1 cols cols))
                    (terminal-rows-text session-id (+ y1 1) y2 cols)
                    (list (visible-row-copy-text session-id y2 0 x2 cols)))
                   "\n")))))))

(define (terminal-rows-text session-id from to cols)
  (let loop ([y from] [acc '()])
    (if (>= y to)
        (reverse acc)
        (loop (+ y 1) (cons (visible-row-copy-text session-id y 0 cols cols) acc)))))

(define (copy-selection! state . maybe-announce)
  (define announce? (if (pair? maybe-announce) (car maybe-announce) #t))
  (define selection (unbox (Terminal-selection state)))
  (when (and selection (not (selection-empty? selection)))
    (define text (selection->text state selection))
    (unless (string=? text "")
      (set-register! #\+ (list text))
      (set-register! #\* (list text))
      (when announce?
        (set-terminal-message! "Copied terminal selection")))))

(define (write-selection-to-scratch! state)
  (define selection (unbox (Terminal-selection state)))
  (when (and selection (not (selection-empty? selection)))
    (define text (selection->text state selection))
    (unless (string=? text "")
      (enqueue-thread-local-callback
       (lambda ()
         (helix.new)
         (helix.static.insert_string text)
         (blur-terminal!)
         (set-terminal-message! "Wrote terminal selection to scratch buffer"))))))

(define (float-tab-index-at-click group event)
  (define tabs (terminal-tabs-list group))
  (define active (terminal-tabs-active-index group))
  (define count (length tabs))
  (define (try i)
    (cond
      [(< i 0) #f]
      [(= i active) (try (- i 1))]
      [(mouse-inside-terminal? (list-ref tabs i) event) i]
      [else (try (- i 1))]))
  (cond
    [(mouse-inside-terminal? (list-ref tabs active) event) active]
    [else (try (- count 1))]))

(define (handle-mouse-event group event)
  (define direction (TerminalTabs-direction group))
  (define state (terminal-tabs-active-term group))
  (define kind (event-mouse-kind event))
  (define pane (and state (unbox (Terminal-area state))))
  (define tab-index
    (and pane
         (eq? direction 'bottom)
         (= kind 0)
         (= (event-mouse-row event) (area-y pane))
         (tab-index-at-column group pane (event-mouse-col event))))
  (cond
    [(or (not state) (unbox (Terminal-kill-switch state)))
     event-result/ignore]

    [(= kind 9)
     event-result/consume-without-rerender]

    [tab-index
     (switch-terminal-tab! direction tab-index)
     (focus-terminal! direction)
     (helix.redraw)
     event-result/consume]

    [(and (eq? direction 'float)
          (not tab-index)
          (or (<= kind 2) (= kind 10) (= kind 11))
          (let ([idx (float-tab-index-at-click group event)])
                 (and idx
                      (not (= idx (terminal-tabs-active-index group)))
                      (begin
                    (switch-terminal-tab! direction idx)
                    (focus-terminal! direction)
                    (when (or (= kind 10) (= kind 11))
                      (scroll-active-terminal! group kind event))

                    (helix.redraw)
                    #t))))
      event-result/consume]

    ;; A release after a drag copies even when the pointer left the pane.
    [(and (= kind 3)
          (let ([selection (unbox (Terminal-selection state))])
            (and selection (not (selection-empty? selection)))))
     (define cell (terminal-cell-at state event))
     (when cell (update-selection! state cell))
     (copy-selection! state)
     (helix.redraw)
     event-result/consume]

    [else
     (define cell (terminal-cell-at state event))
     (cond
       [(= kind 0)
        (when cell (start-selection! state cell))
        (focus-terminal! direction)
        (helix.redraw)]

       [(= kind 6)
        (when cell (update-selection! state cell))
        (helix.redraw)]

       [(= kind 3)
        (define selection (unbox (Terminal-selection state)))
        (cond
          [(and cell (selection-empty? selection))
           (open-path-at-click state event)]
          [(and cell selection)
           (update-selection! state cell)
           (copy-selection! state)]
          [else void])
        (helix.redraw)]

        [else
         (when (or (<= kind 2) (= kind 10) (= kind 11))
           (focus-terminal! direction))
         (when (or (= kind 10) (= kind 11))
           (scroll-active-terminal! group kind event))

         (helix.redraw)])
     event-result/consume]))

;; Reconstruct the visible text of one terminal row. Cells are one column
;; wide, so pad blanks with spaces to keep the click column aligned.
(define (terminal-row-text session-id target-row cols)
  (session-row-text session-id target-row cols))

(define (token-under-click line x)
  (define n (string-length line))
  (if (or (>= x n) (char-whitespace? (string-ref line x)))
      #f
      (begin
        (define start x)
        (while (and (> start 0)
                    (not (char-whitespace? (string-ref line (- start 1)))))
          (set! start (- start 1)))
        (define end x)
        (while (and (< end n)
                    (not (char-whitespace? (string-ref line end))))
          (set! end (+ end 1)))
        (substring line start end))))

(define (strip-token text)
  (define start 0)
  (define end (string-length text))
  (while (and (< start end) (leading-delimiter? (string-ref text start)))
    (set! start (+ start 1)))
  (while (and (> end start) (trailing-delimiter? (string-ref text (- end 1))))
    (set! end (- end 1)))
  (substring text start end))

(define (leading-delimiter? c)
  (or (char=? c #\() (char=? c #\[) (char=? c #\{)
      (char=? c #\<) (char=? c #\") (char=? c #\')
      (char=? c #\`)))

(define (trailing-delimiter? c)
  (or (char=? c #\)) (char=? c #\]) (char=? c #\})
      (char=? c #\>) (char=? c #\") (char=? c #\')
      (char=? c #\`) (char=? c #\,) (char=? c #\;)))

(define (colon-parts text)
  (define parts '())
  (define start 0)
  (define i 0)
  (while (< i (string-length text))
    (when (char=? (string-ref text i) #\:)
      (set! parts (cons (substring text start i) parts))
      (set! start (+ i 1)))
    (set! i (+ i 1)))
  (reverse (cons (substring text start (string-length text)) parts)))

(define (digits-only? text)
  (define ok (> (string-length text) 0))
  (define i 0)
  (while (< i (string-length text))
    (define code (char->integer (string-ref text i)))
    (when (or (< code 48) (> code 57))
      (set! ok #f))
    (set! i (+ i 1)))
  ok)

(define (plausible-path? path)
  (and (> (string-length path) 0)
       (or (string-contains? path "/")
           (string-contains? path "\\")
           (string-contains? path "."))))

;; Turn a token like src/main.rs:10:5 into the same location string that
;; Helix's :open command understands. Trailing colons/commas are ignored.
(define (starts-with-char? text ch)
  (and (> (string-length text) 0) (char=? (string-ref text 0) ch)))

(define (absolute-path? path)
  (or (starts-with-char? path #\/)
      (starts-with-char? path #\~)
      (and (>= (string-length path) 2) (char=? (string-ref path 1) #\:))))

(define (qualify-path cwd path)
  (if (or (string=? cwd "") (absolute-path? path))
      path
      (let ([last (string-ref cwd (- (string-length cwd) 1))])
        (string-append cwd (if (char=? last #\/) "" "/") path))))

(define (location-at-token token cwd)
  (define cleaned (strip-token token))
  (if (string=? cleaned "")
      #f
      (let ([rev (reverse (colon-parts cleaned))])
        (while (and (not (null? rev)) (string=? (car rev) ""))
          (set! rev (cdr rev)))
        (if (or (null? rev) (null? (cdr rev)))
            #f
            (let ([last (car rev)]
                  [rest (cdr rev)])
              (if (not (digits-only? last))
                  #f
                  (let ([prev (car rest)])
                    (if (digits-only? prev)
                        (let ([path (qualify-path cwd (string-join (reverse (cdr rest)) ":"))])
                          (if (plausible-path? path)
                              (string-append path ":" prev ":" last)
                              #f))
                        (let ([path (qualify-path cwd (string-join (reverse rest) ":"))])
                          (if (plausible-path? path)
                              (string-append path ":" last)
                              #f))))))))))

;; Left-click a path:line:col shown in the terminal and open it in the
;; editor. The terminal stays visible, but focus returns to the editor.
(define (open-path-at-click state event)
  (define pane (unbox (Terminal-area state)))
  (define size (unbox (Terminal-size state)))
  (when (and pane size)
    (define rows (car size))
    (define cols (car (cdr size)))
    (define right? (eq? (Terminal-direction state) 'right))
    (define float? (eq? (Terminal-direction state) 'float))
    (define origin-x (+ (area-x pane)
                         (if (or right? float?) 1 0)))
    (define origin-y (+ (area-y pane)
                         (if right? 0 1)))
    (define cell-x (- (event-mouse-col event) origin-x))
    (define cell-y (- (event-mouse-row event) origin-y))
    (when (and (>= cell-x 0) (< cell-x cols)
               (>= cell-y 0) (< cell-y rows))
      (let* ([line (terminal-row-text (Terminal-session-id state) cell-y cols)]
             [token (token-under-click line cell-x)])
        (when token
          (let ([location (location-at-token token (terminal-cwd state))])
            (when location
              (helix.open location)
              (blur-terminal!))))))))

;; Restore entrypoint for Helix config reloads.
;; Helix removes Steel components and reloads config; backend sessions/layout stay alive.
;; Engine state may persist across reload, so reset UI state and rebuild from backend.
(define *ghosterm-restore-queued?* #f)

(define (ghosterm-restore!)
  ;; Deduplicate same-tick calls (init script + Helix reload restore hook).
  (unless *ghosterm-restore-queued?*
    (set! *ghosterm-restore-queued?* #t)
    (enqueue-thread-local-callback (lambda () (set! *ghosterm-restore-queued?* #f)))

    ;; Stop old Scheme-side read loops if any survived.
    (for-each
     (lambda (direction)
       (define group (terminal-get direction))
       (when group
         (for-each
          (lambda (term)
            (when term
              (set-box! (Terminal-kill-switch term) #t)
              (set-box! (Terminal-active term) #f)
              (set-box! (Terminal-focused? term) #f)))
          (unbox (TerminalTabs-tabs group)))))
     '(bottom right float))

    (set! *global-keys-installed?* #f)
    (set! *terminal-redraw-scheduled?* #f)
    (set! *terminal-message* "")
    (restore-ghosterm!)
    (install-global-keys!)))

(ghosterm-restore!)
