#lang racket

(require racket/math
         math/base
         math/flonum
         math/bigfloat
         racket/random
         profile
         ffi/unsafe
         (only-in math/private/bigfloat/mpfr get-mpfr-fun _mpfr-pointer _rnd_t))
(require json)

(require rival3
         "profile.rkt"
         "run-sollya.rkt")

(define *sampling-timeout* (make-parameter 20.0)) ; this parameter is used for plots generation

; These parameters are used for latex data
(define *num-tuned-benchmarks* (make-parameter 0))
(define *rival-timeout* (make-parameter 0))
(define *baseline-timeout* (make-parameter 0))
(define *sollya-timeout* (make-parameter 0))

(define mpfr-get-flt (get-mpfr-fun 'mpfr_get_flt (_fun _mpfr-pointer _rnd_t -> _float)))

(define (bigfloat->float32 x)
  (mpfr-get-flt x (bf-rounding-mode)))

(define (representation-bits repr)
  (match repr
    ['binary64 64]
    ['binary32 32]))

(define (make-discretization repr target)
  (match repr
    ['binary64 (discretization 'f64 target bigfloat->flonum)]
    ['binary32 (discretization 'f32 target bigfloat->float32)]
    ['bool (struct-copy discretization boolean-discretization [target target])]))

(define (read-points forms)
  (match forms
    ['() '()]
    [(list* (list 'eval 'f pt ...) (list 'check-answer status exs ...) rest)
     (cons (list pt status exs) (read-points rest))]
    [(list* (list 'eval 'f pt ...) rest) (cons (list pt #f '()) (read-points rest))]))

(define (read-trace file)
  (match (file->list file)
    [(list (list 'set-precision reprs ...) (list 'define (list 'f vars ...) exprs ...) evals ...)
     (define target (apply max (map representation-bits reprs)))
     (define discs (map (curryr make-discretization target) (cons 'bool reprs)))
     (hash 'vars vars 'exprs exprs 'discs discs 'points (read-points evals))]))

(define (trace-files dir)
  (define (index file)
    (string->number (path->string (path-replace-extension (file-name-from-path file) #""))))
  (define files (filter (curryr path-has-extension? #".rival") (directory-list dir #:build? #t)))
  (sort files < #:key index))

(define (time-expr rec timeline sollya-reeval early-exit?)
  (define exprs (hash-ref rec 'exprs))
  (define vars (hash-ref rec 'vars))
  (define discs (hash-ref rec 'discs))

  ; Rival machine
  (define start-compile (current-inexact-milliseconds))
  (define rival-machine
    (parameterize ([*rival-max-precision* 32256])
      (rival-compile exprs vars discs #:early-exit? early-exit?)))
  (define compile-time (- (current-inexact-milliseconds) start-compile))

  ; Baseline and Sollya machines
  (define baseline-machine
    (parameterize ([*rival-max-precision* 32256])
      (baseline-compile exprs vars discs)))

  (define sollya-machine
    (and sollya-reeval
         (match (or (equal? (cdr exprs) `((* (fmod (exp x) (sqrt (cos x))) (exp (neg x))))) ; id 65
                    (equal? (cdr exprs) `((* (exp (neg w)) (pow l (exp w)))))) ; id 68
           [#t
            (printf "Sollya didn't compile due to the bugs in evaluation of:\n\t~a\n" exprs)
            #f]
           [#f
            (with-handlers ([exn:fail? (λ (e)
                                         (printf "Sollya didn't compile")
                                         (printf "~a\n" e)
                                         #f)])
              (sollya-compile exprs vars 53))]))) ; prec=53 is an imitation of flonum

  (define tuned-bench #f)
  (define-values (times mismatches)
    (for/fold ([times '()]
               [mismatches 0])
              ([pt* (in-list (hash-ref rec 'points))])
      (match-define (list pt expected-status expected-exs) pt*)
      ; --------------------------- Baseline execution ----------------------------------------------
      (define baseline-start-apply (current-inexact-milliseconds))
      (match-define (list baseline-status baseline-exs)
        (parameterize ([*rival-max-precision* 32256])
          (with-handlers ([exn:rival:invalid? (λ (e) (list 'invalid #f))]
                          [exn:rival:unsamplable? (λ (e) (list 'unsamplable #f))])
            (define exs (vector-ref (rival-apply baseline-machine (list->vector (map bf pt))) 1))
            (list 'valid exs))))
      (define baseline-apply-time (- (current-inexact-milliseconds) baseline-start-apply))
      (define baseline-executions (rival-profile baseline-machine 'executions))
      (define baseline-iteration (rival-profile baseline-machine 'iterations))
      (define baseline-precision
        (if (zero? (vector-length baseline-executions))
            0
            (apply max (vector->list (vector-map execution-precision baseline-executions)))))

      ; Store histograms data
      (when (> baseline-iteration 0)
        (for ([execution (in-vector baseline-executions)])
          (define name (execution-name execution))
          (define precision (execution-precision execution))
          (when (equal? baseline-status 'valid)
            (timeline-push! timeline
                            'mixsample-baseline-valid
                            (list (execution-time execution) name precision)))
          (timeline-push! timeline
                          'mixsample-baseline-all
                          (list (execution-time execution) name precision))))

      ; Record the percentage of instructions has been executed
      (when (equal? baseline-status 'valid)
        (for ([execution (in-vector baseline-executions)])
          (timeline-push! timeline
                          'instr-executed-cnt
                          (list 'baseline (execution-iteration execution) 1)))
        (define ivec-len (rival-profile baseline-machine 'instructions))
        (for ([n (in-range (add1 baseline-iteration))])
          (timeline-push! timeline 'instr-executed-cnt (list 'baseline-no-repeats n ivec-len))))

      ; --------------------------- Rival execution -------------------------------------------------
      (define rival-start-apply (current-inexact-milliseconds))
      (match-define (list rival-status rival-exs)
        (parameterize ([*rival-max-precision* 32256])
          (with-handlers ([exn:rival:invalid? (λ (e) (list 'invalid #f))]
                          [exn:rival:unsamplable? (λ (e) (list 'unsamplable #f))])
            (define exs (vector-ref (rival-apply rival-machine (list->vector (map bf pt))) 1))
            (list 'valid exs))))
      (define rival-apply-time (- (current-inexact-milliseconds) rival-start-apply))
      (define rival-iter (rival-profile rival-machine 'iterations))
      (define rival-executions (rival-profile rival-machine 'executions))

      (when (and (> baseline-iteration 0) (not tuned-bench))
        (set! tuned-bench #t)
        (*num-tuned-benchmarks* (add1 (*num-tuned-benchmarks*))))

      ; Store histograms data
      (when (> baseline-iteration 0)
        (for ([execution (in-vector rival-executions)])
          (define name (execution-name execution))
          (define precision (execution-precision execution))
          (when (equal? rival-status 'valid)
            (timeline-push! timeline
                            'mixsample-rival-valid
                            (list (execution-time execution) name precision)))
          (timeline-push! timeline
                          'mixsample-rival-all
                          (list (execution-time execution) name precision))))

      ; Store density plot data
      (when (and (equal? rival-status 'valid) (> baseline-iteration 0))
        (define h (make-hash))
        (define max-prec 0)
        (for ([exec (in-vector rival-executions)])
          (define name (execution-name exec))
          (define number (execution-number exec))
          (define precision (execution-precision exec))
          (unless (equal? (~a name) "adjust")
            (define precision* (hash-ref h (list name number) (λ () 0)))
            (hash-set! h (list name number) (max precision precision*))
            (set! max-prec (max precision precision* max-prec))))
        (for ([(_ precision) (in-hash h)])
          (timeline-push! timeline 'density (~a (exact->inexact (/ precision max-prec)) #:width 5))))

      ; Record the percentage of instructions has been executed
      (when (equal? rival-status 'valid)
        (for ([execution (in-vector rival-executions)])
          (timeline-push! timeline
                          'instr-executed-cnt
                          (list 'rival (execution-iteration execution) 1)))
        (define ivec-len (rival-profile rival-machine 'instructions))
        (for ([n (in-range (add1 rival-iter))])
          (timeline-push! timeline 'instr-executed-cnt (list 'rival-no-repeats n ivec-len))))

      ; --------------------------- Sollya execution ------------------------------------------------
      (define-values (sollya-status sollya-exs sollya-apply-time)
        (cond
          [sollya-machine
           (with-handlers ([exn:fail? (λ (e)
                                        (printf "Sollya failed")
                                        (printf "~a\n" e)
                                        (sollya-kill sollya-machine)
                                        (set! sollya-machine #f)
                                        (values 'invalid #f 0.0))])
             (match-define (list internal-time external-time exs status)
               (sollya-apply sollya-machine pt #:timeout (*sampling-timeout*)))
             (values status exs external-time))]
          [else (values 'invalid #f 0.0)]))

      ; Points for expressions where Sollya has not compiled do not go to the plot/speed graphs!
      ; Also, if Rival's status is invalid - these points do not go to the graphs!
      ; We treat Rival's results as the right ones since for some benchs Sollya has produced wrong results!
      (when (and (or (not sollya-reeval) sollya-machine)
                 (or (equal? rival-status 'valid) (equal? rival-status 'unsamplable)))
        ; -------------------------------- Combining results ----------------------------------------
        ; When all the machines have compiled and produced results - write the results to outcomes
        (when (> (*sampling-timeout*) sollya-apply-time)
          (point-bucketing timeline
                           rival-status
                           rival-apply-time
                           rival-exs
                           baseline-status
                           baseline-apply-time
                           baseline-exs
                           sollya-status
                           sollya-apply-time
                           sollya-exs
                           baseline-precision
                           rival-iter))

        (when (<= (*sampling-timeout*) sollya-apply-time)
          (*sollya-timeout* (add1 (*sollya-timeout*))))
        (when (<= (*sampling-timeout*) rival-apply-time)
          (*rival-timeout* (add1 (*rival-timeout*))))
        (when (<= (*sampling-timeout*) baseline-apply-time)
          (*baseline-timeout* (add1 (*baseline-timeout*)))))

      ; Count differences where baseline is better than rival
      (define rival-baseline-difference
        (if (and (or (equal? rival-status 'unsamplable) (equal? rival-status 'invalid))
                 (equal? baseline-status 'valid))
            1
            0))
      (define mismatch?
        (match* (expected-status rival-status)
          [('valid 'valid) (not (equal? (first expected-exs) rival-exs))]
          [('valid 'invalid) #t]
          [('invalid 'valid) #t]
          [(_ _) #f]))
      (values (cons (cons rival-status (cons rival-apply-time rival-baseline-difference)) times)
              (+ mismatches (if mismatch? 1 0)))))

  ; Zombie process
  (when sollya-machine
    (sollya-kill sollya-machine))

  (values (cons (cons 'compile compile-time) times) mismatches))

(define (time-exprs data)
  (define times
    (for/hash ([group (in-list (group-by car data))])
      (values (caar group) (map cdr group))))

  (list (/ (car (hash-ref times 'compile)) 1000)
        (length (hash-ref times 'valid '()))
        (/ (apply + (map car (hash-ref times 'valid '()))) 1000)
        (length (hash-ref times 'invalid '()))
        (/ (apply + (map car (hash-ref times 'invalid '()))) 1000)
        (length (hash-ref times 'unsamplable '()))
        (/ (apply + (map car (hash-ref times 'unsamplable '()))) 1000)
        (apply + (map cdr (hash-ref times 'unsamplable '())))))

(define (timeline-push! timeline key args*)
  (match key
    ['outcomes
     (match-define (list status iter precision time*) args*)
     (define outcomes-hash (hash-ref timeline key))
     (match-define (list time num-points)
       (hash-ref outcomes-hash (list status iter precision) (λ () (list 0 0))))
     (hash-set! outcomes-hash (list status iter precision) (list (+ time time*) (+ num-points 1)))]
    [(or 'mixsample-rival-valid
         'mixsample-rival-all
         'mixsample-baseline-valid
         'mixsample-baseline-all)
     (define mixsample-hash (hash-ref timeline key))
     (match-define (list time* name precision) args*)
     (define time (hash-ref mixsample-hash (list name precision) (λ () 0)))
     (hash-set! mixsample-hash (list name precision) (+ time time*))]
    ['instr-executed-cnt
     (define instr-cnt-hash (hash-ref timeline key))
     (match-define (list tool iter cnt) args*)
     (define cnt* (hash-ref instr-cnt-hash (list tool iter) (λ () 0)))
     (hash-set! instr-cnt-hash (list tool iter) (+ cnt cnt*))]
    ['density
     (define density-hash (hash-ref timeline key))
     (define precision args*)
     (define cnt (hash-ref density-hash precision (λ () 0)))
     (hash-set! density-hash precision (+ cnt 1))]
    [else (error "Unknown key for timeline!")]))

(define (timeline->jsexpr timeline)
  (hash 'outcomes
        (for/list ([(key value) (in-hash (hash-ref timeline 'outcomes))])
          (list (first value) (second key) (third key) (first key) (second value)))
        'mixsample-rival-valid
        (for/list ([(key value) (in-hash (hash-ref timeline 'mixsample-rival-valid))])
          (list value (car key) (second key)))
        'mixsample-rival-all
        (for/list ([(key value) (in-hash (hash-ref timeline 'mixsample-rival-all))])
          (list value (car key) (second key)))
        'mixsample-baseline-valid
        (for/list ([(key value) (in-hash (hash-ref timeline 'mixsample-baseline-valid))])
          (list value (car key) (second key)))
        'mixsample-baseline-all
        (for/list ([(key value) (in-hash (hash-ref timeline 'mixsample-baseline-all))])
          (list value (car key) (second key)))
        'instr-executed-cnt
        (for/list ([(key value) (in-hash (hash-ref timeline 'instr-executed-cnt))])
          (list (~a (car key)) (second key) value))
        'density
        (for/list ([(key value) (in-hash (hash-ref timeline 'density))])
          (list key value))))

(define (make-expression-table points test-id timeline-port sollya-reeval early-exit?)
  (newline)
  (define total-c 0.0)
  (define total-v 0.0)
  (define count-v 0.0)
  (define total-i 0.0)
  (define count-i 0.0)
  (define total-u 0.0)
  (define count-u 0.0)
  (define total-mem-bytes 0)
  (define total-mismatches 0)

  (define timeline
    (make-hash ; this hash is to be used for the plots
     (list (cons 'outcomes (make-hash))
           (cons 'mixsample-rival-valid (make-hash))
           (cons 'mixsample-baseline-valid (make-hash))
           (cons 'mixsample-rival-all (make-hash))
           (cons 'mixsample-baseline-all (make-hash))
           (cons 'instr-executed-cnt (make-hash))
           (cons 'density (make-hash)))))

  (define table
    (for/list ([file (in-list (trace-files points))]
               [i (in-naturals)]
               #:break (and test-id (> i (string->number test-id)))
               #:unless (and test-id (not (equal? (~a i) test-id))))
      (define rec (read-trace file))
      (when test-id
        (pretty-print (hash-ref rec 'exprs)))

      (define mem-before (current-memory-use 'cumulative))
      (define-values (data mismatches) (time-expr rec timeline sollya-reeval early-exit?))
      (match-define (list c-time v-num v-time i-num i-time u-num u-time rival-baseline-diff)
        (time-exprs data))
      (define mem-after (current-memory-use 'cumulative))
      (define mem-delta (- mem-after mem-before))
      (define mem-mib (/ (exact->inexact mem-delta) (* 1024 1024)))
      (set! total-c (+ total-c c-time))
      (set! total-v (+ total-v v-time))
      (set! count-v (+ count-v v-num))
      (set! total-i (+ total-i i-time))
      (set! count-i (+ count-i i-num))
      (set! total-u (+ total-u u-time))
      (set! count-u (+ count-u u-num))
      (set! total-mem-bytes (+ total-mem-bytes mem-delta))
      (set! total-mismatches (+ total-mismatches mismatches))
      (define t-time (+ c-time v-time i-time u-time))
      (printf "~a: ~as ~as ~as ~as ~as MiB\n"
              (~a i #:align 'left #:min-width 3)
              (~r t-time #:precision '(= 3) #:min-width 8)
              (~r v-time #:precision '(= 3) #:min-width 8)
              (~r i-time #:precision '(= 3) #:min-width 8)
              (~r u-time #:precision '(= 3) #:min-width 8)
              (~r mem-mib #:precision '(= 3) #:min-width 8))
      (list i t-time c-time v-num v-time i-num i-time u-num u-time mem-mib rival-baseline-diff mismatches)))
  (printf "\nDATA:\n")
  (printf "\tNUMBER OF TUNED BENCHMARKS = ~a\n" (*num-tuned-benchmarks*))
  (printf "\tRIVAL TIMEOUTS = ~a\n" (*rival-timeout*))
  (printf "\tBASELINE TIMEOUTS = ~a\n" (*baseline-timeout*))
  (printf "\tSOLLYA TIMEOUTS = ~a\n" (*sollya-timeout*))
  (printf "\tEXPECTED MISMATCHES = ~a\n" total-mismatches)

  (when timeline-port
    (write-json (timeline->jsexpr timeline) timeline-port)
    (close-output-port timeline-port))

  (define total-t (+ total-c total-v total-i total-u))
  (define total-mem (/ (exact->inexact total-mem-bytes) (* 1024 1024)))
  (printf "\nTotal Time: ~as\n" (~r total-t #:precision '(= 3)))
  (printf "Total Memory: ~a MiB\n" (~r total-mem #:precision '(= 3)))
  (define footer
    (list "Total" total-t total-c count-v total-v count-i total-i count-u total-u total-mem))
  (values table footer))

(define (html-write port)
  (define sortable-css "https://cdn.jsdelivr.net/gh/tofsjonas/sortable@latest/sortable.min.css")
  (define sortable-js "https://cdn.jsdelivr.net/gh/tofsjonas/sortable@latest/sortable.min.js")
  (when port
    (fprintf port "<!doctype html><meta charset=utf-8 />")
    (fprintf port "<link href='~a' rel='stylesheet' />" sortable-css)
    (fprintf port "<script src='profile.js' defer></script>")
    (fprintf port "<script src='~a' async defer></script>" sortable-js)
    (fprintf
     port
     "<style>body { max-width: 100ex; margin: 3em auto; } td:nth-child(1n+2) { text-align: right; }</style>")))

(define current-heading #f)

(define (html-write-table port name cols)
  (set! current-heading cols)
  (when port
    (fprintf port "<h1>~a</h1>" name)
    (fprintf port "<table class=sortable>")
    (fprintf port "<thead><tr>")
    (for ([col (in-list cols)])
      (define name
        (match col
          [(list name _) name]
          [name name]))
      (fprintf port "<th>~a</th>" name))
    (fprintf port "</tr></thead><tbody>")))

(define (html-write-row port row)
  (when port
    (fprintf port "<tr>")
    (for ([cell (in-list row)]
          [heading (in-list current-heading)])
      (define unit
        (match heading
          [(list _ s) s]
          [_ ""]))
      (cond
        [(and (number? cell) (zero? cell)) (fprintf port "<td></td>")]
        [(integer? cell) (fprintf port "<td>~a~a</td>" (~r cell #:group-sep " ") unit)]
        [(real? cell)
         (fprintf port "<td data-sort=~a>~a~a</td>" cell (~r cell #:precision '(= 2)) unit)]
        [else (fprintf port "<td><code>~a</code></td>" cell)]))
    (fprintf port "</tr>")))

(define (html-end-table port)
  (when port
    (fprintf port "</table>")))

(define (html-write-footer port row)
  (when port
    (fprintf port "<tfoot>")
    (html-write-row port row)))

(define (html-write-profile port)
  (when port
    (fprintf port "<section id='profile'><h1>Profiling</h1>")
    (fprintf port "<p class='load-text'>Loading profile data...</p></section>")))

(define (run test-id p timeline-port sollya-reeval early-exit?)
  (define-values (expression-table expression-footer)
    (if (and p (or (not test-id) (string->number test-id)))
        (parameterize ([*num-tuned-benchmarks* 0]
                       [*rival-timeout* 0]
                       [*baseline-timeout* 0]
                       [*sollya-timeout* 0])
          (make-expression-table p test-id timeline-port sollya-reeval early-exit?))
        (values #f #f)))
  (list expression-table expression-footer))

(define (html-add-plot port path #:width width #:height height)
  (when port
    (fprintf port (format "<img src=\"~a\" width=\"~a\" height=\"~a\">" path width height))))

(define (generate-html html-port profile-port early-exit-table early-exit-footer
                       default-table default-footer)
  (define (write-report-section title plot-dir expression-table expression-footer)
    (define cols
      '("#" ("Total" "s")
            ("Compile" "s")
            "Valid"
            ("(s)" "s")
            "Invalid"
            ("(s)" "s")
            "Unable"
            ("(s)" "s")
            ("Memory" "MiB")
            "Baseline-valid, Rival-exit"
            "Mismatches"))
    (fprintf html-port "<h1>~a</h1>" title)
    (html-write-table html-port "Expression timing" cols)
    (for ([row (in-list expression-table)])
      (html-write-row html-port row))
    (when expression-footer
      (html-write-footer html-port expression-footer))
    (html-end-table html-port)

    (html-add-plot html-port (format "~a/ratio_plot_iter.png" plot-dir) #:width 400 #:height 250)
    ; (html-add-plot html-port "ratio_plot_precision.png" #:width 400 #:height 250)
    (html-add-plot html-port (format "~a/ratio_plot_precision_base_norm.png" plot-dir) #:width 400 #:height 250)
    (html-add-plot html-port (format "~a/point_graph.png" plot-dir) #:width 400 #:height 350)
    (html-add-plot html-port (format "~a/cnt_per_iters_plot.png" plot-dir) #:width 400 #:height 300)
    (html-add-plot html-port (format "~a/repeats_plot.png" plot-dir) #:width 400 #:height 300)
    (html-add-plot html-port (format "~a/density_plot.png" plot-dir) #:width 400 #:height 300)
    (html-add-plot html-port (format "~a/histogram_valid.png" plot-dir) #:width 650 #:height 275)
    (html-add-plot html-port (format "~a/histogram_all.png" plot-dir) #:width 650 #:height 200))

  (html-write html-port)
  (when early-exit-table
    (write-report-section "Early exit enabled" "early-exit" early-exit-table early-exit-footer))
  (when default-table
    (write-report-section "Early exit disabled" "no-early-exit" default-table default-footer))

  (when profile-port
    (html-write-profile html-port)))

(define (profile-json-renderer profile-port)
  (lambda (p order)
    (when profile-port
      (write-json (profile->json p) profile-port))))

(module+ main
  (require racket/cmdline)
  (define dir #f)
  (define html-port #f)
  (define early-exit-timeline-port #f)
  (define default-timeline-port #f)
  (define profile-port #f)
  (define sollya-reeval #f)
  (define n #f)
  (command-line
   #:once-each
   [("--dir")
    fn
    "Directory to produce html outputs"
    (set! dir fn)
    (when dir
      (set! early-exit-timeline-port
            (open-output-file (format "~a/timeline-early-exit.json" dir)
                              #:mode 'text #:exists 'replace))
      (set! default-timeline-port
            (open-output-file (format "~a/timeline-no-early-exit.json" dir)
                              #:mode 'text #:exists 'replace))
      (set! html-port
            (open-output-file (format "~a/index.html" dir) #:mode 'text #:exists 'replace)))]
   [("--profile")
    fn
    "Produce a JSON profile"
    (set! profile-port (open-output-file fn #:mode 'text #:exists 'replace))]
   [("--id") ns "Run a single test" (set! n ns)]
   [("--sollya-reeval") "Reevaluate Sollya" (set! sollya-reeval #t)]
   #:args ([points "dump-rival"])
   (match-define (list (list early-exit-table early-exit-footer)
                       (list default-table default-footer))
     (if profile-port
         (profile #:order 'total
                  #:delay 0.001
                  #:render (profile-json-renderer profile-port)
                  (list (run n points early-exit-timeline-port sollya-reeval #t)
                        (run n points default-timeline-port sollya-reeval #f)))
         (list (run n points early-exit-timeline-port sollya-reeval #t)
               (run n points default-timeline-port sollya-reeval #f))))
   (when dir
     (generate-html html-port profile-port
                    early-exit-table early-exit-footer default-table default-footer))))

(define (point-bucketing timeline
                         rival-status
                         rival-time
                         rival-exs
                         baseline-status
                         baseline-time
                         baseline-exs
                         sollya-status
                         sollya-time
                         sollya-exs
                         baseline-precision
                         rival-iter)

  (define (status-subbucketing status exs)
    (cond
      [(or (equal? exs (fl 0.0)) (equal? exs (fl -0.0))) (format "~a-zero" status)]
      [(flinfinite? exs) (format "~a-inf" status)]
      [else (format "~a-real" status)]))

  (cond
    ; Rival has produced valid outcomes
    [(equal? rival-status 'valid)
     (cond
       ; Every tool have succeded
       ; These points will go into speed graph
       [(and ; (equal? 'valid sollya-status)
             (equal? 'valid baseline-status)
             (equal? rival-status 'valid)
             ; (> (*sampling-timeout*) sollya-time)
             (> (*sampling-timeout*) rival-time)
             (> (*sampling-timeout*) baseline-time))
        ; (timeline-push! timeline
        ;                 'outcomes
        ;                 (list "valid-sollya" rival-iter baseline-precision sollya-time))
        (timeline-push! timeline
                        'outcomes
                        (list "valid-baseline" rival-iter baseline-precision baseline-time))
        (timeline-push! timeline
                        'outcomes
                        (list "valid-rival" rival-iter baseline-precision rival-time))
        ; (if (or (fl= rival-exs sollya-exs)
        ;         (and (fl= rival-exs (fl 0.0)) (fl= sollya-exs (fl -0.0)))
        ;         (and (fl= rival-exs (fl -0.0)) (fl= sollya-exs (fl 0.0))))
        ;     (timeline-push! timeline 'outcomes (list "sollya-correct-rounding" 0 0 0))
        ;     (timeline-push! timeline 'outcomes (list "sollya-faithful-rounding" 0 0 0)))
        ]

       ; Baseline and Rival have succeeded
       [(and (equal? 'valid baseline-status) (equal? rival-status 'valid))
        (timeline-push! timeline
                        'outcomes
                        (list (status-subbucketing "valid-rival+baseline" rival-exs)
                              rival-iter
                              baseline-precision
                              rival-time))]

       ; Baseline and Sollya have succeeded
       [(and (equal? 'valid sollya-status) (equal? 'valid baseline-status))
        (timeline-push! timeline
                        'outcomes
                        (list (status-subbucketing "valid-sollya+baseline" baseline-exs)
                              rival-iter
                              baseline-precision
                              sollya-time))]

       ; Sollya and Rival have succeeded
       [(and (equal? 'valid sollya-status) (equal? rival-status 'valid))
        (timeline-push! timeline
                        'outcomes
                        (list (status-subbucketing "valid-rival+sollya" rival-exs)
                              rival-iter
                              baseline-precision
                              rival-time))]

       ; Only Rival has succeeded
       [(equal? rival-status 'valid)
        (timeline-push! timeline
                        'outcomes
                        (list (status-subbucketing "valid-rival-only" rival-exs)
                              rival-iter
                              baseline-precision
                              rival-time))]

       ; Only Sollya has succeeded
       [(equal? 'valid sollya-status)
        (timeline-push! timeline
                        'outcomes
                        (list (status-subbucketing "valid-sollya-only" sollya-exs)
                              rival-iter
                              baseline-precision
                              sollya-time))]

       ; Only Baseline has succeeded
       [(equal? 'valid baseline-status)
        (timeline-push! timeline
                        'outcomes
                        (list (status-subbucketing "valid-baseline-only" baseline-exs)
                              rival-iter
                              baseline-precision
                              baseline-time))]

       ; timeout at all the tools
       [else
        (timeline-push! timeline
                        'outcomes
                        (list "exit-baseline" rival-iter baseline-precision baseline-time))
        (timeline-push! timeline
                        'outcomes
                        (list "exit-sollya" rival-iter baseline-precision sollya-time))
        (timeline-push! timeline
                        'outcomes
                        (list "exit-rival" rival-iter baseline-precision rival-time))])]

    ; Rival has exited
    [(equal? rival-status 'unsamplable)
     (cond
       ; Sollya and Baseline have succeeded
       [(and (equal? 'valid sollya-status) (equal? 'valid baseline-status))
        (timeline-push! timeline
                        'outcomes
                        (list (status-subbucketing "valid-sollya+baseline" baseline-exs)
                              rival-iter
                              baseline-precision
                              sollya-time))]

       ; Only Sollya has succeeded
       [(equal? 'valid sollya-status)
        (timeline-push! timeline
                        'outcomes
                        (list (status-subbucketing "valid-sollya-only" sollya-exs)
                              rival-iter
                              baseline-precision
                              sollya-time))]

       ; Only Baseline has succeeded
       [(equal? 'valid baseline-status)
        (timeline-push! timeline
                        'outcomes
                        (list (status-subbucketing "valid-baseline-only" baseline-exs)
                              rival-iter
                              baseline-precision
                              baseline-time))]

       ; Points that every tools fail to evaluate when the precision is unreacheble
       [else
        (timeline-push! timeline
                        'outcomes
                        (list "exit-baseline" rival-iter baseline-precision baseline-time))
        (timeline-push! timeline
                        'outcomes
                        (list "exit-sollya" rival-iter baseline-precision sollya-time))
        (timeline-push! timeline
                        'outcomes
                        (list "exit-rival" rival-iter baseline-precision rival-time))])]))
