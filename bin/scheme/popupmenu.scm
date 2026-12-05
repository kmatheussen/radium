(provide 'popupmenu.scm)


;;;;;;;;;; popup menu
;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A sub menu whose entries have already been run through parse-popup-menu-options.
;; Used to cache expensive sub menus (such as the plugin registry) without having to
;; parse all their entries again every time the parent menu is opened.
(define (make-parsed-submenu contents)
  (vector 'parsed-submenu contents))

(define (parsed-submenu? something)
  (and (vector? something)
       (= 2 (vector-length something))
       (eq? 'parsed-submenu (vector-ref something 0))))

(define (parsed-submenu-contents something)
  (vector-ref something 1))


(define (parse-popup-menu-options args)
  ;;(c-display "\n\n\n>>----- args:")
  ;;(pretty-print args)
  ;;(newline)
  ;;(c-display "<<--------\n\n\n")

  (define (get-keybinding-popup-func funcname args ra-funcname-is-in-python-format selected-display-keybinding)
    ;;(c-display "----------------------FUNCNAME:" funcname ". ra-funciname-python: " ra-funcname-is-in-python-format)
    ;; Build the keybinding configuration menu lazily, when the entry is
    ;; right-clicked, instead of for every menu entry during menu construction.
    (and funcname
         (lambda ()
           (popup-menu (<-> "-------\"" funcname "\"")
                       (get-keybinding-configuration-popup-menu-entries :ra-funcname funcname
                                                                        :args args
                                                                        :focus-keybinding (if ra-funcname-is-in-python-format
                                                                                              "FOCUS_EDITOR FOCUS_MIXER FOCUS_SEQUENCER"
                                                                                              #f)
                                                                        :ra-funcname-is-in-python-format ra-funcname-is-in-python-format
                                                                        :selected-display-keybinding selected-display-keybinding
                                                                        :list-all-keybindings #f)
                       "-------------"
                       "Help keybindings" show-keybinding-help-window))))

  
  (let loop ((args args)
             (keybinding-func #f))
    (if (null? args)
        '()
        (cond ((and (list? (car args))
                    (not (null? (car args)))
                    (eq? (car (car args)) :radio-buttons))
               (let ((radiobuttons (car args)))
                 ;;(c-display "REST:->>>" radiobuttons "<<<-")
                 (append (list "[radiobuttons start]"
                               (lambda () #t))
                         (loop (cdr (car args)) keybinding-func)
                         (list "[radiobuttons end]"
                               (lambda () #t))
                         (loop (cdr args) keybinding-func))))
              
              ((list? (car args))
               (loop (append (car args)
                             (cdr args))
                     keybinding-func))
              
              ((not (car args))
               (loop (cdr args) keybinding-func))
               
              ((eq? :on-left-key (car args))
               (assert (not (null? (cdr args))))
               (cons "[on-left-key]"
                     (cons (list (cadr args) #f)
                           (loop (cddr args) keybinding-func))))
               
              ((eq? :on-right-key (car args))
               (assert (not (null? (cdr args))))
               (cons "[on-right-key]"
                     (cons (list (cadr args) #f)
                           (loop (cddr args) keybinding-func))))
               
              ((string-starts-with? (car args) "---")
               (cons (car args)
                     (cons (lambda _ #t)
                           (loop (cdr args) keybinding-func))))
              (else
               (assert (not (null? (cdr args))))
               (let ((text (car args))
                     (arg2 (cadr args)))
                 (cond ((eq? :check arg2)
                        (let ((check-on (caddr args)))
                          (loop (cons (<-> (if check-on "[check on]" "[check off]") text)
                                      (cdddr args))
                                keybinding-func)))
                       ((eq? :enabled arg2)
                        (let ((enabled (caddr args)))
                          (if enabled
                              (loop (cons text
                                          (cdddr args))
                                    keybinding-func)
                              (loop (cons (<-> "[disabled]" text)
                                          (cdddr args))
                                    keybinding-func))))
                       ((eq? :base64 arg2)
                        (let ((enabled (caddr args)))
                          (if enabled
                              (loop (cons (<-> "[base64]" text)
                                          (cdddr args))
                                    keybinding-func)
                              (loop (cons text
                                          (cdddr args))
                                    keybinding-func))))
                       
                       ((eq? :icon arg2)
                        (let ((filename (caddr args)))
                          ;;(c-display (<-> "stext: -" text "-" " rest:" (cdddr args)))
                          (loop (cons (<-> "[icon]" filename " " text)
                                      (cdddr args))
                                keybinding-func)))

                       ((eq? :python-ra-command arg2)
                        (let* ((rest (cddddr args))
                               (selected-display-keybinding
                                (and (pair? rest)
                                     (eq? (car rest) :shortcut)
                                     (pair? (cdr rest))
                                     (cadr rest))))
                          (loop (cons text rest)
                                (and (caddr args)
                                     (get-keybinding-popup-func (caddr args) (cadddr args) #t selected-display-keybinding)))))
                       
                       ((eq? :shortcut arg2)
                        ;;(c-display "----------args:" args)
                        (let* ((shortcut (caddr args))
                               (keybinding (get-displayable-keybinding-from-shortcut shortcut)))
                          (loop (if (not keybinding)
                                    (cons text
                                          (cdddr args))
                                    (cons (<-> "[shortcut]" keybinding "[/shortcut]" text)
                                          (cdddr args)))
                                (or keybinding-func
                                    (let ()
                                      
                                      ;;(c-display "SHORTCUT:" shortcut)
                                      ;;(c-display "KEYBINDING:" keybinding)
                                      (define funcname (let ((proc (if (list? shortcut)
                                                                       (car shortcut)
                                                                       shortcut)))
                                                         (and (procedure? proc)
                                                              (get-procedure-name proc))))
                                      (define func-args (and funcname
                                                             (if (list? shortcut)
                                                                 (cdr shortcut)
                                                                 '())))
                                      
                                      ;;(c-display "FUNCNAME/AERGS:" funcname func-args)
                                      (get-keybinding-popup-func funcname func-args #f keybinding))))))
                 
                       ((procedure? arg2)
                        (let* ((funcname (get-procedure-name arg2))
                               (keybinding (get-displayable-keybinding funcname '())))
                          ;;(c-display "---------------funcname:" funcname ". keybinding-func:" keybinding-func ". arg2:" arg2)
                          (let ((keybinding-func (or keybinding-func
                                                     (and funcname
                                                          (not (string=? funcname ""))
                                                          (defined? (string->symbol funcname))
                                                          (get-keybinding-popup-func funcname '() #f keybinding)))))
                            `(,(cond ((not (string=? keybinding ""))
                                      (<-> "[shortcut]" keybinding "[/shortcut]" text))
                                     ((and keybinding-func
                                           (not (string-contains? text "[shortcut]")))
                                      (<-> "[shortcut]unassigned[/shortcut]" text))
                                     (else
                                      text))
                              ,(list arg2
                                     keybinding-func)
                              ,@(loop (cddr args)
                                      #f)))))
                       ((parsed-submenu? arg2)
                        (append (list (<-> "[submenu start]" text)
                                      (lambda () #t))
                                (parsed-submenu-contents arg2)
                                (list "[submenu end]"
                                      (lambda () #t))
                                (loop (cddr args) keybinding-func)))
                       ((list? arg2)
                        (append (list (<-> "[submenu start]" text)
                                      (lambda () #t))
                                (loop arg2 keybinding-func)
                                (list "[submenu end]"
                                      (lambda () #t))
                                (loop (cddr args) keybinding-func))))))))))

#!!

(parse-popup-menu-options (list                           
                           "?copytrack?"
                           :shortcut "aiai"
                           :enabled #f
                           (lambda () (c-display "clicked"))))

(parse-popup-menu-options (list                           
                           "?copytrack?"
                           :shortcut (lambda () 50)
                           (lambda () (c-display "clicked"))))

(parse-popup-menu-options (list                           
                           "?copytrack?"
                           :shortcut ra:copy-block
                           (lambda () (c-display "clicked"))))

(parse-popup-menu-options (list
                           (list
                            "?copytrack?"
                            :enabled #f
                            ra:copy-track)
                           (list
                            "?copytrack?2wefwefawefawefawef"
                            ra:copy-track)))

(popup-menu (list "?copytrack?"
                  :enabled #f
                  ra:copy-track)
            (list "?copytrack?2aewfas"
                  ra:copy-track))

(popup-menu (list "hello"
                  :shortcut (list ra:eval-scheme "(FROM_C-split-sample-seqblock-under-mouse #f)")
                  (lambda ()
                    2)))

(get-displayable-keybinding "" '())

(get-procedure-name ra:copy-track)

(documentation c-display)

(<ra> :get-html-from-text "<-rightjustify>")


(documentation ra:copy-track)
(documentation (lambda ()
                 (ra:copy-track)))


(parse-popup-menu-options (list 
                           "hello6"
                           :icon (<ra> :to-base64 "<<<<<<<<<<envelope_icon^Constant Power^fadein")
                           (lambda ()
                             (c-display "gakk4"))))
(<ra> :to-base64 "<<<<<<<<<<envelope_icon^Constant Power^fadein")

(parse-popup-menu-options (list "hello1" 
                                :enabled #f
                                :icon (<ra> :to-base64 "/home/kjetil/radium/temp/radium_64bit_linux-5.4.8/bin/radium_256x256x32.png")
                                (lambda ()
                                  6)))
(<ra> :to-base64 "/home/kjetil/radium/temp/radium_64bit_linux-5.4.8/bin/radium_256x256x32.png")

(parse-popup-menu-options (list (list "bbb" (lambda ()
                                              6))
                                "------"))

(parse-popup-menu-options (list "hello1" :enabled #t (lambda ()
                                                       (c-display "hepp1"))
                                "hello2" :enabled #f (lambda ()
                                                       (c-display "hepp2"))                                
                                "hello4" (lambda ()
                                           (c-display "hepp4"))))

(parse-popup-menu-options (list "hello1" :check #t (lambda ()
                                                     (c-display "hepp1"))                                
                                "hello4" (lambda ()
                                           (c-display "hepp4"))))

(parse-popup-menu-options (list "hello1" :check #f (lambda ()
                                                     (c-display "hepp1"))                                
                                "hello4" (lambda ()
                                           (c-display "hepp4"))))

(parse-popup-menu-options (list "hello1" (lambda ()
                                           (c-display "hepp1"))                                
                                "submenu" (list
                                           "hello2" (lambda ()
                                                      (c-display "hepp2"))
                                           "hello3" (lambda ()
                                                      (c-display "hepp3")))
                                "hello4" (lambda ()
                                           (c-display "hepp4"))))

!!#

(define (get-popup-menu-args-from-options options)
  ;;(c-display "bbb")
  ;;(c-display "optinos:\n\n" options "\n\n")
  
  (define relations (make-assoc-from-flat-list options))
  (define strings (map car relations))
  ;;(define strings (list->vector (map car relations)))
  ;;
  ;;(define popup-arg (let loop ((strings (vector->list strings)))
  ;;                    ;;(c-display "strings" strings)
  ;;                    (if (null? strings)
  ;;                        ""
  ;;                        (<-> (car strings) " % " (loop (cdr strings))))))
  
  ;;(c-display "   relations: " relations)
  ;;(for-each c-display relations (iota (length relations)))
  ;;(c-display "strings: " strings)
  ;;(for-each c-display strings)
  ;;(c-display "popup-arg: " popup-arg)
  
  (define (get-func n)
    ;;(c-display "N: " n)
    ;;(define result-string (vector-ref strings n))
    ;;(cadr (assoc result-string relations))
    ;;(c-display "REL:" (cadr (relations n)))
    (car (cadr (relations n)))
    )

  (define (get-keybinding-func n)
    ;;(c-display "N: " n)
    ;;(define result-string (vector-ref strings n))
    ;;(cadr (assoc result-string relations))
    (cadr (cadr (relations n)))
    )

  (define (has-keybinding-func? n)
    (get-keybinding-func n))
  
  (list strings
        (lambda (n . checkboxval)
          (define result-string (strings n))
          (if (= *last-pressed-menu-entry-widget-mouse-button* *right-button*)
              (if (has-keybinding-func? n)
                  ((get-keybinding-func n))
                  (<ra> :schedule 0 ;; We schedule it to run a little bit avoiding recursive calls to show-message which can happen in some situations.
                        (lambda ()
                          (<ra> :show-message "Can not configure keybinding for this popup menu entry")
                          #f)))
              (if (null? checkboxval)
                  ((get-func n))
                  ((get-func n) (car checkboxval)))))))

(define (get-popup-menu-args args)
  (get-popup-menu-args-from-options (parse-popup-menu-options args)))

(define (popup-menu-from-args popup-menu-args)
  ;;(c-display "ARGS:") (pretty-print popup-menu-args)
  (apply ra:popup-menu popup-menu-args)  
  )
        
;; Async only. Use ra:simple-popup-menu for sync.
(define (popup-menu . args)
  (define args2 (get-popup-menu-args args))
  (<ra> :schedule 0
        (lambda ()
          (popup-menu-from-args args2)
          #f)))
                                


#!!
(popup-menu (list "Select"
                  :shortcut ra:copy-block
                  (lambda x
                    x)))

(popup-menu (list "Select"
                  :shortcut "Alt + B"
                  (lambda x
                    x))
            "------------"
            (list "Select2"
                  :shortcut ra:copy-block
                  (lambda x
                    x))
            "------------"
            (list "Select2"
                  :shortcut ra:copy-block
                  ra:copy-track)
            "------------"
            (list "Select2"
                  :shortcut "Alt + 7"
                  ra:copy-track)
            "------------"
            (list "Select2"
                  ra:copy-track)
            "------------"
            (list "Test2"
                  :shortcut (lambda () (c-display "hello"))
                  ra:copy-block))

(popup-menu (list (list "aaa" (lambda ()
                                5))
                  "----"
                  (list "bbb" (lambda ()
                                6))
                  "----------"))

(popup-menu "aaa" (lambda ()
                    (c-display "main menu"))
            "bbb" (list "aaa"
                        (lambda ()
                          (c-display "submenu"))))

(popup-menu "hello" :check #t (lambda (ison)
                                (c-display "gakk1" ison))
            "hello2" :enabled #t (lambda ()
                                   (c-display "gakk2"))
            "hello3" :enabled #f (lambda ()
                                   (c-display "gakk3"))
            (list 
             "hello4"
             :check #t
             :enabled #f
             (lambda (ison)
               (c-display "gakk4" ison)))
            (list 
             "hello5"
             :icon (<ra> :to-base64 "/home/kjetil/radium/temp/radium_64bit_linux-5.4.8/bin/radium_256x256x32.png")
             (lambda ()
               (c-display "gakk4" ison)))
            (list 
             "hello6"
             :icon (<ra> :to-base64 "<<<<<<<<<<envelope_icon^Constant Power^fadein")
             (lambda ()
               (c-display "gakk4" ison)))
            )
!!#
            
#||
(popup-menu "[check on] gakk1 on" (lambda (ison)
                                   (c-display "gakk1 " ison))
            "[check off] gakk2 off" (lambda (ison)
                                     (c-display "gakk2 " ison))
            "hepp1" (lambda ()
                     (c-display "hepp1"))
            "hepp2" (lambda ()
                     (c-display "hepp2"))
            )

(popup-menu "hello" (lambda ()
                      (c-display "hepp"))
            "[submenu start]Gakk gakk-" (lambda () #t)
            "[submenu start]Gakk gakk-" (lambda () #t)
            "hello2" (lambda ()
                       (c-display "hepp2"))
            "[submenu end]" (lambda () #t)
            "[submenu end]" (lambda () #t)
            "hepp" (lambda ()
                     (c-display "hepp3")))
(popup-menu "hello" (lambda ()
                      (c-display "hepp"))
            "Gakk gakk" (list
                         "Gakk gakk2" (list
                                       "hello2" (lambda ()
                                                  (c-display "hepp2"))
                                       "hello3" (lambda ()
                                                  (c-display "hepp3"))))
            "hepp" (lambda ()
                     (c-display "hepp3")))
||#

