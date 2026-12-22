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

(define (time-expr rec timeline sollya-reeval)
  (define exprs (hash-ref rec 'exprs))
  (define vars (hash-ref rec 'vars))
  (define discs (hash-ref rec 'discs))

  ; Rival machine
  (define start-compile (current-inexact-milliseconds))
  (define rival-machine
    (parameterize ([*rival-max-precision* 32256])
      (rival-compile exprs vars discs)))
  (define compile-time (- (current-inexact-milliseconds) start-compile))

  (define early-machine
    (parameterize ([*rival-max-precision* 32256])
      (rival-compile exprs vars discs #:early-exit? #t)))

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
      (define (evaluate machine)
        (define start (current-inexact-milliseconds))
        (define-values (status result)
          (with-handlers ([exn:rival:invalid? (λ (_) (values 'invalid #f))]
                          [exn:rival:unsamplable? (λ (_) (values 'unsamplable #f))])
            (values 'valid (vector-ref (rival-apply machine (list->vector (map bf pt))) 1))))
        (values status result (- (current-inexact-milliseconds) start)
                (rival-profile machine 'iterations)
                (rival-profile machine 'executions)))

      (define-values (baseline-status baseline-exs baseline-apply-time baseline-iteration baseline-executions)
        (evaluate baseline-machine))
      (define-values (rival-status rival-exs rival-apply-time rival-iter rival-executions)
        (evaluate rival-machine))
      (define-values (early-status early-exs early-time early-iter early-executions)
        (evaluate early-machine))
      (define baseline-precision
        (for/fold ([prec 0]) ([exec (in-vector baseline-executions)])
          (max prec (execution-precision exec))))
      (define tuned? (> baseline-iteration 0))
      (when (and tuned? (not tuned-bench))
        (set! tuned-bench #t)
        (*num-tuned-benchmarks* (add1 (*num-tuned-benchmarks*))))

      (define (record-profile machine tool status iter executions)
        (define valid? (eq? status 'valid))
        (when tuned?
          (define all-key (string->symbol (format "mixsample-~a-all" tool)))
          (define valid-key (string->symbol (format "mixsample-~a-valid" tool)))
          (for ([exec (in-vector executions)])
            (define sample (list (execution-time exec) (execution-name exec) (execution-precision exec)))
            (timeline-push! timeline all-key sample)
            (when valid? (timeline-push! timeline valid-key sample))))
        (when valid?
          (define full (string->symbol (format "~a-no-repeats" tool)))
          (define size (rival-profile machine 'instructions))
          (for ([exec (in-vector executions)])
            (timeline-push! timeline 'instr-executed-cnt (list tool (execution-iteration exec) 1)))
          (for ([n (in-range (add1 iter))])
            (timeline-push! timeline 'instr-executed-cnt (list full n size)))))

      (record-profile baseline-machine 'baseline baseline-status baseline-iteration baseline-executions)
      (record-profile rival-machine 'rival rival-status rival-iter rival-executions)
      (record-profile early-machine 'rival-early-exit early-status early-iter early-executions)

      ; Count each executed instruction once per point, at its highest precision.
      (when (and tuned? (eq? baseline-status 'valid) (eq? rival-status 'valid) (eq? early-status 'valid))
        (define uniform-bits
          (for/fold ([bits 0]) ([exec (in-vector baseline-executions)]
                                #:when (>= (execution-number exec) 0))
            (max bits (execution-precision exec))))
        (for ([tool '(baseline rival rival-early-exit)]
              [executions (list baseline-executions rival-executions early-executions)])
          (define peaks (make-hasheqv))
          (for ([exec (in-vector executions)]
                #:when (>= (execution-number exec) 0))
            (hash-update! peaks (execution-number exec)
                          (λ (bits) (max bits (execution-precision exec))) 53))
          (for ([bits (in-hash-values peaks)])
            (hash-update! (hash-ref timeline 'density) (list tool bits) add1 0))
          (unless (hash-empty? peaks)
            (hash-update! (hash-ref timeline 'precision-by-uniform) (list tool uniform-bits)
                          (λ (totals)
                            (cons (+ (car totals) (for/sum ([bits (in-hash-values peaks)]) bits))
                                  (+ (cdr totals) (hash-count peaks))))
                          '(0 . 0)))))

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
        (when (< sollya-apply-time (*sampling-timeout*))
          ; Keep each adaptive strategy paired with baseline on its own valid points.
          (define (comparable? status time)
            (and (eq? baseline-status 'valid) (eq? status 'valid)
                 (< (max baseline-apply-time time) (*sampling-timeout*))))
          (define (record-speed tool reference iter time)
            (timeline-push! timeline 'outcomes (list reference iter baseline-precision baseline-apply-time))
            (timeline-push! timeline 'outcomes (list tool iter baseline-precision time)))
          (define rival-ok? (comparable? rival-status rival-apply-time))
          (define early-ok? (comparable? early-status early-time))
          (when rival-ok?
            (record-speed "valid-rival" "valid-baseline" rival-iter rival-apply-time))
          (when early-ok?
            (record-speed "valid-rival-early-exit" "baseline-for-early-exit" early-iter early-time))

          ; The point graph shows successes outside the speed comparison.
          (define (record-point tool status result time)
            (when (eq? status 'valid)
              (define kind (cond [(zero? result) "zero"] [(infinite? result) "inf"] [else "real"]))
              (timeline-push! timeline 'outcomes
                              (list (format "~a-~a" kind tool) rival-iter baseline-precision time))))
          (unless (and rival-ok? early-ok?)
            (record-point 'baseline baseline-status baseline-exs baseline-apply-time)
            (record-point 'rival rival-status rival-exs rival-apply-time)
            (record-point 'rival-early-exit early-status early-exs early-time)
            (when sollya-machine (record-point 'sollya sollya-status sollya-exs sollya-apply-time)))
          (unless (or (eq? baseline-status 'valid) (eq? rival-status 'valid) (eq? sollya-status 'valid))
            (for ([tool '(exit-baseline exit-rival exit-sollya)]
                  [time (list baseline-apply-time rival-apply-time sollya-apply-time)])
              (timeline-push! timeline 'outcomes (list (~a tool) rival-iter baseline-precision time))))
          (unless (or (eq? baseline-status 'valid) (eq? early-status 'valid) (eq? sollya-status 'valid))
            (timeline-push! timeline 'outcomes (list "exit-rival-early-exit" early-iter baseline-precision early-time))))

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
    [(or 'mixsample-rival-early-exit-valid 'mixsample-rival-early-exit-all
         'mixsample-rival-valid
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
    [else (error "Unknown key for timeline!")]))

(define (timeline->jsexpr timeline)
  (for/hash ([(key samples) (in-hash timeline)])
    (values key
            (for/list ([(bucket value) (in-hash samples)])
              (match key
                ['outcomes (list (first value) (second bucket) (third bucket) (first bucket) (second value))]
                ['precision-by-uniform
                 (list (~a (first bucket)) (second bucket) (exact->inexact (/ (car value) (cdr value))))]
                [(or 'instr-executed-cnt 'density) (list (~a (first bucket)) (second bucket) value)]
                [_ (cons value bucket)])))))

(define (make-expression-table points test-id timeline-port sollya-reeval)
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
    (for/hash ([key '(outcomes instr-executed-cnt density precision-by-uniform
                      mixsample-rival-valid mixsample-rival-all
                      mixsample-rival-early-exit-valid mixsample-rival-early-exit-all
                      mixsample-baseline-valid mixsample-baseline-all)])
      (values key (make-hash))))

  (define table
    (for/list ([file (in-list (trace-files points))]
               [i (in-naturals)]
               #:break (and test-id (> i (string->number test-id)))
               #:unless (and test-id (not (equal? (~a i) test-id))))
      (define rec (read-trace file))
      (when test-id
        (pretty-print (hash-ref rec 'exprs)))

      (define mem-before (current-memory-use 'cumulative))
      (define-values (data mismatches) (time-expr rec timeline sollya-reeval))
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

(define (run test-id p timeline-port sollya-reeval)
  (define-values (expression-table expression-footer)
    (if (and p (or (not test-id) (string->number test-id)))
        (make-expression-table p test-id timeline-port sollya-reeval)
        (values #f #f)))
  (list expression-table expression-footer))

(define (html-add-plot port path #:width width #:height height)
  (when port
    (fprintf port (format "<img src=\"~a\" width=\"~a\" height=\"~a\">" path width height))))

(define (generate-html html-port profile-port expression-table expression-footer dir)
  (html-write html-port)

  (when expression-table
    (define cols
      '("#" ("Total" "s")
            ("Compile" "s")
            "Valid"
            ("(s)" "s")
            "Invalid"
            ("(s)" "s")
            "Unable"
            ("(s)" "s")
            ("Combined memory" "MiB")
            "Baseline-valid, Rival-exit"
            "Mismatches"))
    (html-write-table html-port "Rival expression timing" cols)
    (for ([row (in-list expression-table)])
      (html-write-row html-port row))
    (when expression-footer
      (html-write-footer html-port expression-footer))
    (html-end-table html-port))

  (when expression-table
    (html-add-plot html-port "ratio_plot_precision_base_norm.png" #:width 400 #:height 250)
    (html-add-plot html-port "point_graph.png" #:width 400 #:height 350)
    (html-add-plot html-port "cnt_per_iters_plot.png" #:width 400 #:height 300)
    (html-add-plot html-port "repeats_plot.png" #:width 400 #:height 300)
    (html-add-plot html-port "density_cdf_plot.png" #:width 400 #:height 300)
    (html-add-plot html-port "precision_plot.png" #:width 400 #:height 300)
    (html-add-plot html-port "histogram_valid.png" #:width 650 #:height 275)
    (html-add-plot html-port "histogram_all.png" #:width 650 #:height 200))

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
  (define timeline-port #f)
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
      (set! timeline-port
            (open-output-file (format "~a/timeline.json" dir) #:mode 'text #:exists 'replace))
      (set! html-port
            (open-output-file (format "~a/index.html" dir) #:mode 'text #:exists 'replace)))]
   [("--profile")
    fn
    "Produce a JSON profile"
    (set! profile-port (open-output-file fn #:mode 'text #:exists 'replace))]
   [("--id") ns "Run a single test" (set! n ns)]
   [("--sollya-reeval") "Reevaluate Sollya" (set! sollya-reeval #t)]
   #:args ([points "dump-rival"])
   (match-define (list ex-t ex-f)
     (if profile-port
         (profile #:order 'total
                  #:delay 0.001
                  #:render (profile-json-renderer profile-port)
                  (run n points timeline-port sollya-reeval))
         (run n points timeline-port sollya-reeval)))
   (when dir
     (generate-html html-port profile-port ex-t ex-f dir))))
