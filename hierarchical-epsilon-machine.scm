;;; =====================================================================
;;; Unifilar Hierarchical / Renormalized Epsilon-Machine in R7RS Scheme
;;; with a Two-Part Minimum Description Length (MDL) Acceptance Gate
;;; =====================================================================
;;;
;;; ARCHITECTURAL MAPPING:
;;; 1. IMMANENT COMPRESSION (infer-epsilon-machine):
;;;    Operates strictly *within* the current symbol alphabet. Merges
;;;    histories whose next-symbol distributions a G-test cannot tell apart,
;;;    then splits states until the machine is unifilar (as in CSSR), so the
;;;    states are causal states of a genuine epsilon-machine.
;;;
;;; 2. IMMANENT GRAPH CONSTRUCTION (build-transition-graph):
;;;    Records the transitions S_i --(symbol)--> S_j and reports unifilarity.
;;;
;;; 3. MDL (compute-mdl):
;;;    L(Model) = dictionary + state/edge topology; L(Data | Model) = a
;;;    prequential code: each symbol is coded from its causal state using
;;;    only earlier counts. Unifilarity makes this a decodable description.
;;;
;;; 4. TRANSCENDENTAL META-SEARCH (find-cycle-candidates, rewrite-anchored,
;;;    renormalize-hierarchy/beam):
;;;    Steps *outside* the object-level alphabet. It inspects the machine's
;;;    own state trajectory for first-return cycles S --(w)--> S, mints a new
;;;    macro-symbol for w, and replaces w only where it starts in S. Levels
;;;    are searched as paths (greedy, or a lookahead beam); a new alphabet is
;;;    kept only if it lowers total MDL.
;;;
;;; 5. SELF-TUNED INFERENCE (settings-grid, make-node):
;;;    Given lists of history lengths and/or tests, every level chooses its
;;;    own L and alpha by the same total MDL, so more memory (immanent) and
;;;    a new alphabet (transcendental) compete on equal terms.
;;;
;;; 6. DIVERGENCE-TRIGGERED INNOVATION (diagnose-divergence, gate 'divergence):
;;;    Measures how the number of causal states grows with history length.
;;;    A level that converges needs only memory; only a level that diverges
;;;    may invent a new alphabet, and one that diverges with no compressing
;;;    macro is reported as needing a richer machine class.
;;;
;;; 7. MODEL-CLASS INNOVATION (tracked-machine, make-tracked-node):
;;;    A diverging level may also switch class: from an order-L machine,
;;;    whose state is read off the last L symbols, to a finite-state machine
;;;    whose state is tracked from the start, which can remember things
;;;    (such as the parity of a run) that no finite window sees, or to a
;;;    register machine (register-machine): a finite control plus one counter
;;;    with a zero test, for counts no finite-state machine can match
;;;    (a^n b^n), or one stack, for typed nesting (the program's own syntax
;;;    tree, read from this file), or a nested machine (make-nested-node):
;;;    a substitution whose fixed point is the stream, one rule standing
;;;    for every level of a self-similar hierarchy (the logistic map at the
;;;    onset of chaos), read from any offset, with misread symbols as
;;;    exceptions, inserted or dropped ones as slips of the offset, and
;;;    relabelled rules found below a level of aligned blocks. Above a tracked or register machine, the symbols it
;;;    reads in each context are read as runs and searched again
;;;    (context-split), so the counts a counter matches become the next
;;;    level's alphabet.
;;;
;;; 8. PERSISTENT HIERARCHY (online-hierarchy):
;;;    Macros persist across segments of a stream as a library that is
;;;    cheaper to cite than to spell; the hierarchy's depth is rechosen per
;;;    segment, and macros whose decayed savings fall below their spelling
;;;    cost are retired. With several decays, each segment is coded by a
;;;    Bayesian mixture over them, so no decay is chosen or named.
;;;
;;; 9. SELF-TUNED SEARCH (levin-search, refactor-node):
;;;    A best-first search under a work budget, the budget doubled until
;;;    Levin's Kt = MDL + log2(work) stops improving; the dictionary is
;;;    refactored (inline / factor / mint) wherever MDL drops, after the
;;;    search or inside it.
;;;
;;; EXTENSIONS (README section 5):
;;;   5.1 online-epsilon-machine       decayed counts, split / merge / forget
;;;   5.2 renormalize-hierarchy/beam   lookahead beam over renormalization paths
;;;   5.3 infer-epsilon-transducer     (action, observation) histories and
;;;       discover-options             macro-actions that steer to a target
;;;   5.4 make-g-test                  sample-size-aware state equivalence
;;;   5.5 vq-select / vq-encode        k-means front-end for vector signals
;;; =====================================================================

;; R7RS-small, with two SRFIs that the common R7RS systems ship:
;;   SRFI 1    list library; only the procedures used (and not filter:
;;             see below), so that the base assoc, member and map stay
;;             the ones (scheme base) defines
;;   SRFI 69   hash tables, used as indexes for exact lookups
;;
;; Guile imports a program into a module that already has its own map,
;; for-each, assoc, member, vector->list, expt and log, and warns, at
;; compile time and again at load time, that (scheme base) and (scheme
;; inexact) override them. The R7RS versions are the ones wanted (Guile's
;; own vector->list takes no start and end, and its log no base), so on
;; Guile the warning is turned off for this file before the import. Other
;; systems take the empty else clause. Strictly, an R7RS program starts
;; with its imports; this one form is the exception.
(cond-expand
  (guile (eval-when (expand load eval)
           (default-duplicate-binding-handler '(merge-generics replace last))))
  (else))

(import (scheme base) (scheme cxr) (scheme inexact) (scheme read) (scheme write)
        (scheme file)
        (only (srfi 1) fold find every take drop iota append-map filter-map count
                  delete-duplicates)
        (srfi 69))

;; --- 1. Utility Helpers ---

;; Hash tables keyed by lists (histories, words, segmentations) need a hash
;; of the WHOLE list: a system's equal-hash may look at only the first few
;; elements (Guile's does), and histories that differ only further back
;; would then share a bucket.
(define (deep-hash x . bound)
  (let ((h (let walk ((x x) (h 17))
             (cond ((pair? x) (walk (cdr x) (modulo (+ (* h 31) (walk (car x) 7)) 4194301)))
                   ((null? x) h)
                   (else (modulo (+ (* h 31) (hash x 4194301)) 4194301))))))
    (if (pair? bound) (modulo h (car bound)) h)))

(define (make-list-table) (make-hash-table equal? deep-hash))

;; assoc, but by eqv? for keys where it agrees with equal? (symbols, numbers,
;; booleans, characters): stream symbols are almost always symbols, and
;; assv is the cheaper search (in Guile, a native one).
(define (lookup key alist)
  (if (or (symbol? key) (number? key) (boolean? key) (char? key))
      (assv key alist)
      (assoc key alist)))

;; SRFI 1's delete-duplicates keeps the FIRST occurrence; several results
;; here (key order, edge order) are defined by the LAST one, in list order.
;; (The lists deduplicated here have few distinct items, so a hash set
;; would not pay.)
(define (delete-duplicates/last lst)
  (reverse (delete-duplicates (reverse lst))))

(define (sum lst) (fold + 0 lst))

;; SRFI 1's filter, written out: Guile implements it in C, which calls back
;; into Scheme for every element and is 16 times slower than this on the
;; short lists filtered here; in the search it was a fifth of the run time.
(define (filter pred lst)
  (cond ((null? lst) '())
        ((pred (car lst)) (cons (car lst) (filter pred (cdr lst))))
        (else (filter pred (cdr lst)))))

(define (repeat-list lst k)
  (if (<= k 0) '() (append lst (repeat-list lst (- k 1)))))

(define (prefix? pre lst)
  (cond ((null? pre) #t)
        ((null? lst) #f)
        ((equal? (car pre) (car lst)) (prefix? (cdr pre) (cdr lst)))
        (else #f)))

(define (assoc-ref key alist default)
  (cond ((lookup key alist) => cdr) (else default)))

;; Stable merge sort (ties keep their input order).
(define (merge-sort less? lst)
  (define (merge a b)
    (cond ((null? a) b)
          ((null? b) a)
          ((less? (car b) (car a)) (cons (car b) (merge a (cdr b))))
          (else (cons (car a) (merge (cdr a) b)))))
  (let ((n (length lst)))
    (if (< n 2) lst
        (let ((h (quotient n 2)))
          (merge (merge-sort less? (take lst h))
                 (merge-sort less? (drop lst h)))))))

;; Stable sort on a key: (sort-by cdr > alist) puts the largest cdr first.
(define (sort-by key cmp lst)
  (merge-sort (lambda (a b) (cmp (key a) (key b))) lst))

;; First element with the largest / smallest key.
(define (argmax key lst) (car (sort-by key > lst)))
(define (argmin key lst) (car (sort-by key < lst)))

;; The item with the lowest score <= 1.0 (later items win ties), or #f.
;; Used wherever a history or state looks for its best-matching state.
(define (best-match score items)
  (let loop ((xs items) (best #f) (best-score 1.0))
    (if (null? xs)
        best
        (let ((s (score (car xs))))
          (if (<= s best-score)
              (loop (cdr xs) (car xs) s)
              (loop (cdr xs) best best-score))))))

(define (show . items) (for-each display items))
(define (show-line . items) (for-each display items) (newline))

(define (log2 x)
  (if (<= x 0.0) 0.0 (/ (log x) (log 2.0))))

(define (symbol-with-index prefix k)
  (string->symbol (string-append prefix (number->string k))))

;; Deterministic Park-Miller "minimal standard" generator, so every
;; experiment is reproducible in any Scheme with exact integers.
(define (make-rng seed)
  (let ((state seed))
    (lambda ()
      (set! state (modulo (* state 16807) 2147483647))
      (/ (inexact state) 2147483647.0))))

;; Standard normal deviate (Box-Muller).
(define (rng-gaussian rng)
  (let ((u1 (max 1e-12 (rng))) (u2 (rng)))
    (* (sqrt (* -2.0 (log u1))) (cos (* 2.0 3.141592653589793 u2)))))

;; --- Count alists: ((symbol . count) ...) ---

(define (union-keys c1 c2)
  (delete-duplicates/last (append (map car c1) (map car c2))))

(define (counts->probs counts total)
  (let ((t (inexact total)))
    (map (lambda (pair) (cons (car pair) (/ (cdr pair) t))) counts)))

;; Merges two count alists into a fresh combined alist.
(define (merge-counts c1 c2)
  (let ((res (map (lambda (p) (cons (car p) (cdr p))) c1)))
    (for-each
     (lambda (pair)
       (let ((existing (lookup (car pair) res)))
         (if existing
             (set-cdr! existing (+ (cdr existing) (cdr pair)))
             (set! res (cons (cons (car pair) (cdr pair)) res)))))
     c2)
    res))

(define (sum-counts list-of-counts)
  (fold (lambda (c acc) (merge-counts acc c)) '() list-of-counts))

;; Total Variation Distance between two probability alists.
(define (tv-distance dist1 dist2)
  (* 0.5 (sum (map (lambda (k) (abs (- (assoc-ref k dist1 0.0) (assoc-ref k dist2 0.0))))
                   (union-keys dist1 dist2)))))

;; --- Patricia tries ---
;;
;; PATRICIA TRIES map histories (lists of symbols) to values, so a history
;; is looked up one symbol at a time, in place, instead of compared whole
;; against every other history. Paths are compressed: a node's label is
;; the run of symbols leading to it from its parent (a vector), and a node
;; exists only where histories branch or end, so a run of symbols with no
;; branching costs one node, not one per symbol. A position in the trie is
;; a node plus the number of its label's symbols read so far. Children are
;; an alist keyed by the first symbol of their label, and become a hash
;; table once a node has more than trie-wide of them: below that, an alist
;; is the quicker lookup. Built from ((history . value) ...); the first
;; value for a history wins, as with assoc. A value of #f means none.
(define-record-type ptrie
  (make-ptrie label value children)
  ptrie?
  (label ptrie-label set-ptrie-label!)
  (value ptrie-value set-ptrie-value!)
  (children ptrie-children set-ptrie-children!))

(define trie-wide 16)

(define (alist? cs) (or (null? cs) (pair? cs)))   ; else a hash table

(define (ptrie-child node x)
  (let ((cs (ptrie-children node)))
    (if (alist? cs)
        (let ((c (lookup x cs))) (and c (cdr c)))
        (hash-table-ref/default cs x #f))))

(define (ptrie-add-child! node child)
  (let ((x (vector-ref (ptrie-label child) 0))
        (cs (ptrie-children node)))
    (cond ((not (alist? cs)) (hash-table-set! cs x child))
          ((< (length cs) trie-wide)
           (set-ptrie-children! node (cons (cons x child) cs)))
          (else
           (let ((t (make-list-table)))
             (for-each (lambda (c) (hash-table-set! t (car c) (cdr c))) cs)
             (hash-table-set! t x child)
             (set-ptrie-children! node t))))))

;; Splits node after i symbols of its label: the node keeps the first i,
;; and a new child takes the rest, with the node's value and children.
(define (ptrie-split! node i)
  (let* ((label (ptrie-label node))
         (rest (make-ptrie (vector-copy label i) (ptrie-value node)
                           (ptrie-children node))))
    (set-ptrie-label! node (vector-copy label 0 i))
    (set-ptrie-value! node #f)
    (set-ptrie-children! node (list (cons (vector-ref label i) rest)))))

(define (ptrie-insert! root h value)
  (let loop ((node root) (i 0) (h h))
    (cond ((< i (vector-length (ptrie-label node)))   ; inside the label
           (cond ((null? h)
                  (ptrie-split! node i)
                  (set-ptrie-value! node value))
                 ((equal? (vector-ref (ptrie-label node) i) (car h))
                  (loop node (+ i 1) (cdr h)))
                 (else
                  (ptrie-split! node i)
                  (ptrie-add-child! node (make-ptrie (list->vector h) value '())))))
          ((null? h)
           (if (not (ptrie-value node)) (set-ptrie-value! node value)))
          (else
           (let ((c (ptrie-child node (car h))))
             (if c
                 (loop c 1 (cdr h))
                 (ptrie-add-child! node (make-ptrie (list->vector h) value '()))))))))

(define (list->trie pairs)
  (let ((root (make-ptrie (vector) #f '())))
    (for-each (lambda (p) (ptrie-insert! root (car p) (cdr p))) pairs)
    root))

;; A walk reads symbols from a position (node, i): i symbols of the node's
;; label have been read. Reading x stays in the label while it matches, and
;; at the end of the label moves to the child that starts with x.
(define (ptrie-value-at node i)        ; the value at a position, or #f
  (and (= i (vector-length (ptrie-label node))) (ptrie-value node)))

;; Reads the list h from (node, i); returns the value there, or #f.
(define (ptrie-walk node i h)
  (cond ((null? h) (ptrie-value-at node i))
        ((< i (vector-length (ptrie-label node)))
         (and (equal? (vector-ref (ptrie-label node) i) (car h))
              (ptrie-walk node (+ i 1) (cdr h))))
        (else (let ((c (ptrie-child node (car h))))
                (and c (ptrie-walk c 1 (cdr h)))))))

(define (trie-ref root h)              ; value of the list h, or #f
  (ptrie-walk root 0 h))

;; The value of (shift-history h x), without building it.
(define (trie-ref-shifted root h x)
  (if (null? h)
      (ptrie-value root)
      (let loop ((node root) (i 0) (h (cdr h)))
        (cond ((null? h) (ptrie-walk node i (list x)))
              ((< i (vector-length (ptrie-label node)))
               (and (equal? (vector-ref (ptrie-label node) i) (car h))
                    (loop node (+ i 1) (cdr h))))
              (else (let ((c (ptrie-child node (car h))))
                      (and c (loop c 1 (cdr h)))))))))

;; The value of the history v[start .. start+len), or #f, without copying it.
(define (trie-lookup root v start len)
  (let ((end (+ start len)))
    (let loop ((node root) (i 0) (k start))
      (cond ((= k end) (ptrie-value-at node i))
            ((< i (vector-length (ptrie-label node)))
             (and (equal? (vector-ref (ptrie-label node) i) (vector-ref v k))
                  (loop node (+ i 1) (+ k 1))))
            (else (let ((c (ptrie-child node (vector-ref v k))))
                    (and c (loop c 1 (+ k 1)))))))))

;; --- Conditional count tables ---
;;
;; A count table maps a context to the counts of the symbols that followed
;; it. Every statistic in the program is one:
;;   collect-history-table   context = history       empirical P(next | past)
;;   prequential-bits        context = causal state  each symbol is coded
;;                                                   from the table, then counted
;;   online-epsilon-machine  context = history       counts decay every tick
;;   find-cycle-candidates   context = anchor state  "symbol" = cycle word
;; A causal state is a merge of history entries (section 3).
;;
;; Table: the entries, newest context first, and an index from context to
;; entry. A history table (make-history-table) is indexed by a Patricia
;; trie, so the history before each position of a stream is found by
;; reading the stream in place. Any other table is searched as a list until
;; it has more than table-wide contexts, and then gets a hash index. Entry: (context total ((symbol . count) ...)), newest symbol
;; first; a context is followed by only a few distinct symbols, so these
;; stay alists.
(define-record-type count-table
  (new-count-table index size entries)
  count-table?
  (index table-index set-table-index!)  ; #f (small), hash table or trie
  (size table-size set-table-size!)
  (entries table-entries set-table-entries!))

(define table-wide 24)

(define (make-count-table) (new-count-table #f 0 '()))
(define (make-history-table) (new-count-table (list->trie '()) 0 '()))

(define (table-entry table context)
  (let ((index (table-index table)))
    (cond ((not index) (lookup context (table-entries table)))
          ((ptrie? index) (trie-ref index context))
          (else (hash-table-ref/default index context #f)))))

(define (table-add-entry! table e)
  (set-table-entries! table (cons e (table-entries table)))
  (set-table-size! table (+ 1 (table-size table)))
  (cond ((ptrie? (table-index table)) (ptrie-insert! (table-index table) (entry-context e) e))
        ((table-index table) (hash-table-set! (table-index table) (entry-context e) e))
        ((> (table-size table) table-wide)
         (let ((index (make-list-table)))
           (for-each (lambda (e) (hash-table-set! index (entry-context e) e))
                     (reverse (table-entries table)))
           (set-table-index! table index)))))

(define (entry-context e) (car e))
(define (entry-total e) (cadr e))
(define (entry-counts e) (caddr e))

(define (count! table context symbol amount)
  (entry-count! (or (table-entry table context)
                    (let ((new (list context 0 '())))
                      (table-add-entry! table new)
                      new))
                symbol amount))

(define (entry-count! e symbol amount)
  (set-car! (cdr e) (+ (entry-total e) amount))
  (let ((c (lookup symbol (entry-counts e))))
    (if c
        (set-cdr! c (+ (cdr c) amount))
        (set-car! (cddr e) (cons (cons symbol amount) (entry-counts e))))))

;; Count of `symbol` after `context`, and the context's total (0 if unseen).
(define (table-count table context symbol)
  (let ((e (table-entry table context)))
    (if e (assoc-ref symbol (entry-counts e) 0) 0)))

(define (table-total table context)
  (let ((e (table-entry table context)))
    (if e (entry-total e) 0)))

;; Multiplies every count by `factor` (exponential forgetting).
(define (table-scale! table factor)
  (for-each (lambda (e)
              (set-car! (cdr e) (* factor (entry-total e)))
              (for-each (lambda (c) (set-cdr! c (* factor (cdr c)))) (entry-counts e)))
            (table-entries table)))

;; Forgets symbol counts below `floor`, then contexts whose remaining total
;; is below it.
(define (table-prune! table floor)
  (for-each (lambda (e)
              (let ((kept (filter (lambda (c) (>= (cdr c) floor)) (entry-counts e))))
                (set-car! (cddr e) kept)
                (set-car! (cdr e) (sum (map cdr kept)))))
            (table-entries table))
  (if (table-index table)
      (for-each (lambda (e)
                  (if (< (entry-total e) floor)
                      (hash-table-delete! (table-index table) (entry-context e))))
                (table-entries table)))
  (set-table-entries! table (filter (lambda (e) (>= (entry-total e) floor))
                                    (table-entries table)))
  (set-table-size! table (length (table-entries table))))

;; --- 2. State-Equivalence Tests (README 5.4) ---
;;
;; An equivalence test is a procedure (test counts1 total1 counts2 total2)
;; returning a score; a score <= 1.0 means "same predictive distribution".
;; Plain numbers passed where a test is expected are read as TV thresholds.

(define (make-tv-test threshold)
  (lambda (c1 n1 c2 n2)
    (/ (tv-distance (counts->probs c1 n1) (counts->probs c2 n2)) threshold)))

(define (as-test t)
  (if (number? t) (make-tv-test t) t))

;; Upper quantile of the standard normal, p in (0.5, 1)
;; (Abramowitz & Stegun 26.2.23, |error| < 4.5e-4).
(define (normal-quantile p)
  (let ((t (sqrt (* -2.0 (log (- 1.0 p))))))
    (- t (/ (+ 2.515517 (* 0.802853 t) (* 0.010328 t t))
            (+ 1.0 (* 1.432788 t) (* 0.189269 t t) (* 0.001308 t t t))))))

;; Chi-square quantile: exact for df = 1, 2; Wilson-Hilferty for df >= 3.
(define (chi-square-quantile p df)
  (cond ((= df 1) (let ((z (normal-quantile (/ (+ 1.0 p) 2.0)))) (* z z)))
        ((= df 2) (* -2.0 (log (- 1.0 p))))
        (else
         (let* ((a (/ 2.0 (* 9.0 df)))
                (b (+ (- 1.0 a) (* (normal-quantile p) (sqrt a)))))
           (* df b b b)))))

;; G (log-likelihood ratio) statistic of a 2 x k contingency table.
;; Returns (G . degrees-of-freedom).
(define (g-statistic c1 n1 c2 n2)
  ;; The (o1 . o2) pairs in union-keys order: symbols only in c1, then c2's.
  (let ((n (+ n1 n2))
        (pairs (append (fold (lambda (p acc)
                                    (if (lookup (car p) c2) acc (cons (cons (cdr p) 0) acc)))
                                  '() (reverse c1))
                       (map (lambda (p) (cons (assoc-ref (car p) c1 0) (cdr p))) c2))))
    (let loop ((pairs pairs) (g 0.0) (cols 0))
      (if (null? pairs)
          (cons (* 2.0 g) (max 0 (- cols 1)))
          (let* ((o1 (caar pairs))
                 (o2 (cdar pairs))
                 (col (+ o1 o2)))
            (if (<= col 0)
                (loop (cdr pairs) g cols)
                (let ((e1 (/ (* n1 col) n))
                      (e2 (/ (* n2 col) n)))
                  (loop (cdr pairs)
                        (+ g
                           (if (> o1 0) (* o1 (log (/ o1 e1))) 0.0)
                           (if (> o2 0) (* o2 (log (/ o2 e2))) 0.0))
                        (+ cols 1)))))))))

;; CSSR-style test: two samples are merged unless the G-test rejects
;; "same distribution" at significance level alpha.
(define (make-g-test alpha)
  (lambda (c1 n1 c2 n2)
    (if (or (<= n1 0) (<= n2 0))
        0.0
        (let ((gd (g-statistic c1 n1 c2 n2)))
          (if (= (cdr gd) 0)
              0.0
              (/ (car gd) (chi-square-quantile (- 1.0 alpha) (cdr gd))))))))

;; --- 3. Immanent Phase A: Causal-State Reconstruction ---
;;
;; Works on any stream of symbols compared with equal?, including the
;; (action . observation) pairs of the transducer (section 10).

;; The history table: counts of the symbol after every history of length L.
;; Returns the table; its entries are ((hist total counts) ...).
(define (collect-history-table stream history-len)
  (let ((v (list->vector stream))
        (table (make-history-table)))
    (do ((i history-len (+ i 1))) ((>= i (vector-length v)) table)
      (let ((start (- i history-len)))
        (entry-count! (or (trie-lookup (table-index table) v start history-len)
                          (let ((new (list (vector->list v start i) 0 '())))
                            (table-add-entry! table new)
                            new))
                      (vector-ref v i) 1)))))

;; State record: (state-id predictive-dist visit-count sym-counts (hist ...))
(define (state-id s) (car s))
(define (state-dist s) (cadr s))
(define (state-count s) (caddr s))
(define (state-counts s) (cadddr s))
(define (state-hists s) (car (cddddr s)))

(define (shift-history h x)            ; L = 0: the empty history stays empty
  (if (null? h) h (append (cdr h) (list x))))

;; Merge stage: histories are visited most-frequent first; each joins the
;; state whose pooled counts it matches best, or founds a new state.
;; Returns the groups of histories, in order of creation.
(define (merge-histories raw test)
  (let loop ((items (sort-by entry-total > raw))
             (states '()))           ; #(hists total counts), newest first
    (if (null? items)
        (reverse (map (lambda (s) (vector-ref s 0)) states))
        (let* ((item (car items))
               (match (best-match (lambda (s) (test (entry-counts item) (entry-total item)
                                                    (vector-ref s 2) (vector-ref s 1)))
                                  states)))
          (if match
              (begin
                (vector-set! match 0 (cons (entry-context item) (vector-ref match 0)))
                (vector-set! match 1 (+ (vector-ref match 1) (entry-total item)))
                (vector-set! match 2 (merge-counts (vector-ref match 2) (entry-counts item)))
                (loop (cdr items) states))
              (loop (cdr items)
                    (cons (vector (list (entry-context item)) (entry-total item)
                                  (entry-counts item))
                          states)))))))

;; Determinization: refine the groups until, within every group, each
;; symbol leads to histories of a single group. Histories whose successor
;; is unknown stay with the largest bucket.
(define (refine-partition groups raw)
  (define symbols-trie
    (list->trie (map (lambda (e) (cons (entry-context e) (map car (entry-counts e)))) raw)))
  (define (symbols-of h) (trie-ref symbols-trie h))
  (define (split-group g index)
    (let try ((xs (delete-duplicates/last (append-map symbols-of g))))
      (if (null? xs)
          #f
          (let loop ((hs g) (buckets '()) (unknown '()))
            (if (pair? hs)
                (let ((to (let ((cell (trie-ref-shifted index (car hs) (car xs))))
                            (and cell (car cell)))))
                  (if to
                      (let ((b (assv to buckets)))
                        (if b
                            (begin (set-cdr! b (cons (car hs) (cdr b))) (loop (cdr hs) buckets unknown))
                            (loop (cdr hs) (cons (list to (car hs)) buckets) unknown)))
                      (loop (cdr hs) buckets (cons (car hs) unknown))))
                (if (> (length buckets) 1)
                    (let ((parts (sort-by length > (map (lambda (b) (reverse (cdr b))) buckets))))
                      (cons (append (car parts) (reverse unknown)) (cdr parts)))
                    (try (cdr xs))))))))
  ;; The index maps each history to a cell holding its group's number. It
  ;; is built once; a restart only renumbers the cells.
  (define cells (map (lambda (e) (cons (entry-context e) (list #f))) raw))
  (define index (list->trie cells))
  (let restart ((groups groups))
    (for-each (lambda (c) (set-car! (cdr c) #f)) cells)
    (for-each (lambda (g i)
                (for-each (lambda (h) (let ((cell (trie-ref index h)))
                                        (if (not (car cell)) (set-car! cell i))))
                          g))
              groups (iota (length groups)))
    (let scan ((before '()) (after groups))
      (if (null? after)
          groups
          (let ((parts (split-group (car after) index)))
            (if parts
                (restart (append (reverse before) parts (cdr after)))
                (scan (cons (car after) before) (cdr after))))))))

;; Builds state records S0, S1, ... from groups of histories, whose
;; entries are looked up in the history table.
(define (groups->states groups table)
  (map (lambda (g i)
         (let* ((items (map (lambda (h) (table-entry table h)) g))
                (total (sum (map entry-total items)))
                (counts (sum-counts (map entry-counts items))))
           (list (symbol-with-index "S" i) (counts->probs counts total) total counts g)))
       groups (iota (length groups))))

;; Two stages, as in CSSR: merge histories with equal predictions, then
;; determinize so the result is unifilar (a genuine epsilon-machine).
(define (infer-epsilon-machine stream history-len test)
  (let* ((table (collect-history-table stream history-len))
         (raw (table-entries table)))
    (groups->states (refine-partition (merge-histories raw (as-test test)) raw) table)))

;; Merge stage only (no unifilarity guarantee).
(define (infer-epsilon-machine/merge stream history-len test)
  (let* ((table (collect-history-table stream history-len))
         (raw (table-entries table)))
    (groups->states (merge-histories raw (as-test test)) table)))

;; --- 4. Immanent Phase B: Transition Graph ---

(define (history-state-map machine)
  (apply append
         (map (lambda (s) (map (lambda (h) (cons h (state-id s))) (state-hists s)))
              machine)))

(define (history-trie machine)
  (list->trie (history-state-map machine)))

;; Vector of the state occupied *before* each position i (#f if unknown).
(define (state-trajectory stream machine history-len)
  (let* ((v (list->vector stream))
         (n (vector-length v))
         (trie (history-trie machine))
         (traj (make-vector (+ n 1) #f)))
    (do ((i history-len (+ i 1))) ((> i n) traj)
      (vector-set! traj i (trie-lookup trie v (- i history-len) history-len)))))

;; Builds the transition map: ((from-state . symbol) . to-state)
(define (build-transition-graph stream machine history-len)
  (let* ((traj (state-trajectory stream machine history-len))
         (v (list->vector stream))
         (edges '()))
    (do ((i history-len (+ i 1))) ((>= i (vector-length v)) (delete-duplicates/last edges))
      (let ((s-from (vector-ref traj i))
            (s-to   (vector-ref traj (+ i 1))))
        (if (and s-from s-to)
            (set! edges (cons (cons (cons s-from (vector-ref v i)) s-to) edges)))))))

;; (from . symbol) keys that lead to more than one successor state.
;; An empty list means the reconstructed machine is unifilar.
(define (non-unifilar-transitions edges)
  (let loop ((keys (map car edges)) (bad '()))
    (cond ((null? keys) (reverse bad))
          ((and (member (car keys) (cdr keys)) (not (member (car keys) bad)))
           (loop (cdr keys) (cons (car keys) bad)))
          (else (loop (cdr keys) bad)))))

;; --- 5. Information-Theoretic Metrics & Two-Part MDL Gate ---

;; Shannon entropy (bits) of a list of probabilities.
(define (entropy probs)
  (sum (map (lambda (p) (if (<= p 0.0) 0.0 (- (* p (log2 p))))) probs)))

;; P(state) from visit counts.
(define (state-weights machine)
  (let ((total (inexact (sum (map state-count machine)))))
    (map (lambda (s) (if (<= total 0.0) 0.0 (/ (state-count s) total))) machine)))

;; Statistical Complexity C_mu = H[S]
(define (compute-statistical-complexity machine)
  (entropy (state-weights machine)))

;; Entropy Rate h_mu = sum_s P(s) H[X | S=s]  (plug-in estimate)
(define (compute-entropy-rate machine)
  (sum (map (lambda (w s) (* w (entropy (map cdr (state-dist s)))))
            (state-weights machine) machine)))

;; Prequential (sequential predictive) code length of stream[L..N) in bits.
;; Each symbol is coded with the Krichevsky-Trofimov estimator of the state
;; it is emitted from, using only counts from *earlier* symbols, then the
;; counts are updated. This is a real code length that a decoder holding the
;; unifilar topology could reproduce, and it already pays for learning the
;; transition probabilities (about 0.5 log2 N bits per free parameter).
(define (prequential-bits stream traj alpha-size)
  (let ((v (list->vector stream))
        (table (make-count-table)))  ; context = causal state, or #f
    (let loop ((i 0) (bits 0.0))
      (if (>= i (vector-length v))
          bits
          (let* ((s (vector-ref traj i))  ; #f before the first full history
                 (x (vector-ref v i))
                 (p (/ (+ (table-count table s x) 0.5)
                       (+ (table-total table s) (* 0.5 alpha-size)))))
            (count! table s x 1)
            (loop (+ i 1) (- bits (log2 p))))))))

;; Computes Two-Part Minimum Description Length (MDL) in bits:
;;   L_total = L(Model) + L(Data | Model)
;; where:
;;   - |A| = max(2, number of distinct symbols in the current stream)
;;   - L(Dictionary) = sum over macro entries of (1 + len(expansion)) * log2(|A| + |dict|)
;;   - L(Topology)   = num_states * log2(num_states + 1)
;;                     + num_edges * (log2(|A|) + log2(num_states + 1))
;;   - L(Data|Model) = log2(num_states)               start state
;;                     + prequential-bits             every symbol; the
;;                       first L (no state yet) share one order-0 KT code
;; Because the machine is unifilar, the decoder recovers every later state
;; from the topology and the symbols already decoded, so this is a complete,
;; decodable description of the stream (and, with the dictionary, of the
;; original input). C_mu and h_mu are reported but are not terms of L_total.
;; Returns list: (total-mdl c-mu h-mu l-model l-data)
(define alphabet-size-cache (cons #f 0))   ; (stream . size) of the last call
(define (alphabet-size stream)
  (if (eq? (car alphabet-size-cache) stream)
      (cdr alphabet-size-cache)
      (let ((k (max 2 (length (delete-duplicates stream)))))
        (set! alphabet-size-cache (cons stream k))
        k)))

;; L(Dictionary). With a persistent library (README 6, step 4; see
;; PERSISTENT HIERARCHY below), each entry first pays 1 bit to say whether
;; it is a library reference, which then costs only log2 |library| bits;
;; otherwise it is spelled out as above. With no library there is nothing to
;; flag, so the flag costs nothing (the code stays complete either way).
(define (spelling-bits entry alpha-size dict-size)
  (* (+ 1 (length (cdr entry))) (log2 (+ alpha-size dict-size))))

(define (dictionary-bits stream dictionary)
  (if (and template-code? (null? current-library) (pair? dictionary))
      (+ 1 (min (plain-dictionary-bits stream dictionary)
                (template-dictionary-bits stream dictionary)))
      (plain-dictionary-bits stream dictionary)))

(define (plain-dictionary-bits stream dictionary)
  (let ((alpha-size (alphabet-size stream)))
    (sum (map (lambda (entry)
                (if (null? current-library)
                    (spelling-bits entry alpha-size (length dictionary))
                    (+ 1 (if (library-entry? entry)
                             (log2 (length current-library))
                             (spelling-bits entry alpha-size (length dictionary))))))
              dictionary))))

;; TEMPLATE CODE (README 6, step 5; off unless template-code? is set): a
;; code that rewards reuse ACROSS LEVELS. A template is a word over symbols
;; and variables, such as (x x y); an entry may be coded as an instance of
;; one, by its arguments: P1 := T(P Q) and P2 := T(P1 Q1) share T = (x x y),
;; the generator's own substitution P -> P P Q. One bit says whether
;; templates are used at all (so the code stays complete, and costs 1 bit
;; more than the plain code when they are not). With N = |A| + D:
;;   log2(D + 1)                        number of templates
;;   (1 + |T|) log2(N + |T|)            each template; variables are
;;                                      numbered by first appearance
;;   1 + (1 + |w|) log2 N               an entry spelled out, or
;;   1 + log2 k + arity(T) log2 N       an instance of the k templates' T.
;; Templates come from anti-unifying pairs of entries of equal length
;; (positions that differ become variables, one per distinct pair) and
;; are chosen greedily, the largest saving first, while they save bits.
(define template-code? #f)

(define (anti-unify w1 w2)            ; -> template, or #f if nothing varies
  (let loop ((a w1) (b w2) (pairs '()) (acc '()))
    (if (null? a)
        (and (pair? pairs) (reverse acc))
        (if (eq? (car a) (car b))
            (loop (cdr a) (cdr b) pairs (cons (car a) acc))
            (let* ((key (cons (car a) (car b)))
                   (v (assoc key pairs))
                   (pairs (if v pairs (append pairs (list (cons key (length pairs))))))
                   (k (cdr (assoc key pairs))))
              (loop (cdr a) (cdr b) pairs (cons (list 'var k) acc)))))))

(define (template-var? x) (and (pair? x) (eq? (car x) 'var)))

(define (template-arity t)
  (+ 1 (fold (lambda (x m) (if (template-var? x) (max m (cadr x)) m)) -1 t)))

(define (instance? t w)               ; do the variables bind consistently?
  (and (= (length t) (length w))
       (let loop ((t t) (w w) (binding '()))
         (cond ((null? t) #t)
               ((template-var? (car t))
                (let ((b (assv (cadr (car t)) binding)))
                  (if b
                      (and (eq? (cdr b) (car w)) (loop (cdr t) (cdr w) binding))
                      (loop (cdr t) (cdr w) (cons (cons (cadr (car t)) (car w)) binding)))))
               (else (and (eq? (car t) (car w)) (loop (cdr t) (cdr w) binding)))))))

(define (template-dictionary-bits stream dict)
  (let* ((n (+ (alphabet-size stream) (length dict)))
         (spelled (lambda (e) (* (+ 1 (length (cdr e))) (log2 n))))
         (t-cost (lambda (t) (* (+ 1 (length t)) (log2 (+ n (length t))))))
         (candidates
          (delete-duplicates
           (filter (lambda (x) x)
                        (apply append
                               (map (lambda (e)
                                      (map (lambda (f)
                                             (and (not (eq? e f))
                                                  (= (length (cdr e)) (length (cdr f)))
                                                  (anti-unify (cdr e) (cdr f))))
                                           dict))
                                    dict))))))
    ;; greedy: (templates . assignment), assignment = ((entry . template) ...)
    (let loop ((templates '()) (assigned '()))
      (let* ((k (+ 1 (length templates)))
             (free (filter (lambda (e) (not (assq (car e) assigned))) dict))
             (scored
              (filter
               (lambda (c) (> (car c) 0))
               (map (lambda (t)
                      (let ((inst (filter (lambda (e) (instance? t (cdr e))) free)))
                        (list (if (< (length inst) 2)
                                  0
                                  (- (sum (map (lambda (e)
                                                 (- (spelled e)
                                                    (+ (log2 k)
                                                       (* (template-arity t) (log2 n)))))
                                               inst))
                                     (t-cost t)))
                              t inst)))
                    candidates))))
        (if (pair? scored)
            (let ((best (argmax car scored)))
              (loop (append templates (list (cadr best)))
                    (append assigned (map (lambda (e) (cons (car e) (cadr best)))
                                          (caddr best)))))
            (let ((k (length templates)))
              (+ (log2 (+ 1 (length dict)))
                 (sum (map t-cost templates))
                 (sum (map (lambda (e)
                             (let ((a (assq (car e) assigned)))
                               (+ 1 (if a
                                        (+ (log2 k) (* (template-arity (cdr a)) (log2 n)))
                                        (spelled e)))))
                           dict)))))))))

;; L(Model) = L(Dictionary) + L(Topology), as above.
(define (model-bits stream machine edges dictionary)
  (let* ((alpha-size (alphabet-size stream))
         (num-states (max 1 (length machine)))
         (l-dict (dictionary-bits stream dictionary)))
    (+ l-dict
       (* num-states (log2 (+ num-states 1)))
       (* (length edges) (+ (log2 alpha-size) (log2 (+ num-states 1)))))))

(define (compute-mdl stream machine edges dictionary history-len)
  (let* ((alpha-size (alphabet-size stream))
         (num-states (max 1 (length machine)))
         (l-model (model-bits stream machine edges dictionary))
         (l-data (+ (log2 num-states)
                    (prequential-bits stream (state-trajectory stream machine history-len)
                                      alpha-size))))
    (list (+ l-model l-data)
          (compute-statistical-complexity machine)
          (compute-entropy-rate machine)
          l-model l-data)))

;; --- 6. Transcendental Phase: Cycle Extraction & Alphabet Invention ---

;; Inspects the machine's own state trajectory for closed cycles. For every
;; position i in state S, finds the first return j > i to S and records the
;; word w = stream[i..j) as the cycle S --(w)--> S, if 2 <= |w| <= max-len.
;; Because the machine is unifilar, reading w from S always ends in S
;; again, so w can be collapsed to one symbol wherever it starts in S.
;; Returns (((anchor . w) . count) ...), most frequent first, count >= 2.
(define (find-cycle-candidates stream machine history-len max-len)
  (let* ((traj (state-trajectory stream machine history-len))
         (v (list->vector stream))
         (n (vector-length v))
         (table (make-count-table)))  ; context = anchor, symbol = word
    (do ((i history-len (+ i 1))) ((>= i n))
      (let ((s (vector-ref traj i)))
        (if s
            (let scan ((j (+ i 1)))
              (if (and (<= j n) (<= (- j i) max-len))
                  (if (eq? (vector-ref traj j) s)
                      (if (>= (- j i) 2)
                          (count! table s (vector->list v i j) 1))
                      (scan (+ j 1))))))))
    (filter (lambda (c) (>= (cdr c) 2))
                 (sort-by cdr >
                          (apply append
                                 (map (lambda (e)
                                        (map (lambda (wc) (cons (cons (entry-context e) (car wc))
                                                                (cdr wc)))
                                             (reverse (entry-counts e))))
                                      (reverse (table-entries table))))))))

;; Coarse-grains the stream: wherever the current causal state is `anchor`
;; and `word` starts, emit `macro`. Occurrences of `word` that start in any
;; other state are left alone.
(define (rewrite-anchored stream machine history-len macro anchor word)
  (let ((traj (state-trajectory stream machine history-len))
        (k (length word)))
    (let loop ((rem stream) (i 0) (acc '()))
      (cond ((null? rem) (reverse acc))
            ((and (eq? (vector-ref traj i) anchor) (prefix? word rem))
             (loop (drop rem k) (+ i k) (cons macro acc)))
            (else (loop (cdr rem) (+ i 1) (cons (car rem) acc)))))))

;; Inverse of rewriting: expands macro-symbols recursively.
(define (expand-stream stream dictionary)
  (apply append
         (map (lambda (sym)
                (let ((e (assq sym dictionary)))
                  (if e (expand-stream (cdr e) dictionary) (list sym))))
              stream)))

;; --- 7. Reporting ---

(define rule "------------------------------------------------------------")

(define (round2 x)
  (+ 0.0 (/ (round (* x 100.0)) 100.0)))   ; (+ 0.0 ...) turns -0.0 into 0.0

(define (display-dist dist)
  (show "(")
  (let loop ((d (sort-by cdr > dist)) (first #t))
    (if (pair? d)
        (begin
          (if (not first) (show " "))
          (show (caar d) ":" (round2 (cdar d)))
          (loop (cdr d) #f))))
  (show ")"))

;; One line per state: id, visit count (the decayed weight, for the online
;; machine), predictive distribution, and optionally the member histories.
(define (print-states machine with-histories?)
  (for-each (lambda (s)
              (show "    " (state-id s) " (n=" (round2 (state-count s)) ") -> P(next): ")
              (display-dist (state-dist s))
              (if with-histories? (show "  from " (state-hists s)))
              (newline))
            machine))

(define (print-level-report lvl stream machine edges mdl-stats notes)
  (let ((bad (non-unifilar-transitions edges)))
    (show-line rule)
    (show-line "LEVEL " lvl " | Stream Length: " (length stream)
               " | Causal States: " (if (cadr mdl-stats) (length machine) "unbounded"))
    (for-each (lambda (note) (show-line "  " note)) notes)
    (show-line "  C_mu (Statistical Complexity): "
               (if (cadr mdl-stats)
                   (string-append (number->string (round2 (cadr mdl-stats))) " bits")
                   "unbounded (grows with history length)"))
    (show-line "  h_mu (Entropy Rate):           " (round2 (caddr mdl-stats)) " bits/sym")
    (show-line "  MDL Breakdown: Model = " (round2 (cadddr mdl-stats))
               " bits + Data = " (round2 (car (cddddr mdl-stats)))
               " bits ===> TOTAL MDL = " (round2 (car mdl-stats)) " bits")
    (if (null? bad)
        (show-line "  Unifilar: yes")
        (show-line "  Unifilar: NO (" (length bad)
                   " state/symbol pairs with more than one successor)"))
    (print-states machine #f)))

(define (print-final-dictionary dictionary)
  (show-line rule)
  (show "FINAL INVENTED ONTOLOGY (MACRO-DICTIONARY): ")
  (if (null? dictionary)
      (show-line "(none - stayed at base sensor alphabet)")
      (begin
        (newline)
        (for-each (lambda (entry) (show-line "  " (car entry) " := " (cdr entry)))
                  (reverse dictionary))))
  (newline))

(define (experiment-banner title)
  (show-line "============================================================")
  (show-line "EXPERIMENT: " title))

;; --- 8. Renormalization Loop: Beam Search over Renormalization Paths ---
;;
;; A node is one level of the hierarchy, with its machine already inferred:
;; (mdl-stats stream dictionary machine edges setting trail), where trail
;; lists the earlier levels as (parent-node . step), step = (macro anchor
;; word count delta). A node's children each mint ONE macro for one of its
;; top-k cycles, anchored on the node's own machine. The best `beam-width`
;; children at each depth are kept, so several macros come from consecutive
;; levels, each re-anchored on the current machine.
;;
;; The gate is one of:
;;   strict     every step must lower total MDL (greedy renormalization:
;;              top-k = beam-width = 1);
;;   lookahead  steps may raise MDL temporarily; the result is the node with
;;              the lowest total MDL found anywhere in the search, so a path
;;              is accepted only if it ends below the starting MDL. This finds
;;              structure that only pays off after two or more macros;
;;   divergence lookahead, but a level innovates only if its finite-state
;;              description diverges (see DIVERGENCE below).
;;
;; SELF-TUNED INFERENCE: a setting is (history-len test label). Passing a
;; list of history lengths and/or a list of (label . test) pairs gives a grid
;; of settings; every node infers one machine per setting and keeps the one
;; with the lowest total MDL, paying log2(grid size) model bits to record
;; which (zero for a single setting); ties go to the earlier setting. MDL
;; thereby weighs more memory (larger L) against a new alphabet (a macro) on
;; equal terms, at every level. The first L symbols, which have no state yet,
;; are coded with one order-0 KT code, so a longer history buys no discount.

(define (settings-grid history-len test)
  (let ((lens (if (list? history-len) history-len (list history-len)))
        (tests (if (and (pair? test) (pair? (car test))) test (list (cons "" test)))))
    (apply append
           (map (lambda (L)
                  (map (lambda (t)
                         (list L (cdr t)
                               (string-append "L=" (number->string L)
                                              (if (string=? (car t) "") "" ", ")
                                              (car t))))
                       tests))
                lens))))

;; A list of (label . G-test) pairs, for tuning alpha.
(define (g-test-grid alphas)
  (map (lambda (a) (cons (string-append "alpha=" (number->string a)) (make-g-test a)))
       alphas))

(define (setting-L s) (car s))
(define (setting-test s) (cadr s))
(define (setting-label s) (caddr s))

(define (macro-name k) (symbol-with-index "M" k))

;; PERSISTENT LIBRARY (README 6, step 4). Macros learned on earlier
;; segments of a stream, as (macro word value spelling); empty except while
;; online-hierarchy runs. New macros never reuse a name the library has
;; handed out (library-next-index).
(define current-library '())
(define library-next-index 0)

(define (library-entry? entry)
  (let ((e (assq (car entry) current-library)))
    (and e (equal? (cadr e) (cdr entry)))))

(define (fresh-macro-name dictionary)
  (let loop ((k (max (length dictionary) library-next-index)))
    (if (assq (macro-name k) dictionary) (loop (+ k 1)) (macro-name k))))

;; Where a library word starts in this stream: ((anchor . count) ...).
(define (word-anchors stream traj word)
  (let loop ((rem stream) (i 0) (acc '()))
    (cond ((null? rem) acc)
          ((and (vector-ref traj i) (prefix? word rem))
           (let ((c (assq (vector-ref traj i) acc)))
             (if c
                 (begin (set-cdr! c (+ (cdr c) 1)) (loop (cdr rem) (+ i 1) acc))
                 (loop (cdr rem) (+ i 1) (cons (cons (vector-ref traj i) 1) acc)))))
          (else (loop (cdr rem) (+ i 1) acc)))))

;; Candidate re-uses of library macros not yet in this node's dictionary,
;; each at the anchor state where its word starts most often (at least
;; twice): ((macro anchor word count) ...).
(define (library-candidates stream machine L dictionary)
  (let ((traj (state-trajectory stream machine L)))
    (filter
     (lambda (x) x)
     (map (lambda (e)
            (and (not (assq (car e) dictionary))
                 (let ((anchors (word-anchors stream traj (cadr e))))
                   (and (pair? anchors)
                        (let ((best (argmax cdr (reverse anchors))))
                          (and (>= (cdr best) 2)
                               (list (car e) (car best) (cadr e) (cdr best))))))))
          current-library))))

;; DIVERGENCE (README 6, step 2). Crutchfield innovates when a model class
;; diverges: the number of causal states keeps growing as the history length
;; grows. S(L) is measured for L = 1, 2, ... for as long as the data support
;; it (each distinct history seen min-per-history times on average, L <=
;; max-probe-L). The level has CONVERGED at L* if S(L) stays constant from L*
;; to the largest supported L and that range at least doubles L*. It is
;; DIVERGING if not, provided at least min-diverging-Ls lengths were measured;
;; with fewer, there is too little data to tell. A converged level needs only
;; memory (L*), not a new alphabet.
(define max-probe-L 12)
(define min-per-history 10)
(define min-diverging-Ls 4)

(define (state-growth stream test)
  (let ((n (length stream)))
    (let loop ((L 1) (acc '()))
      (if (or (> L max-probe-L)
              (>= L n)
              (< (- n L) (* min-per-history (table-size (collect-history-table stream L)))))
          (reverse acc)
          (loop (+ L 1) (cons (length (infer-epsilon-machine stream L test)) acc))))))

;; Returns (verdict L* growth), verdict = converged, diverging or too-short.
(define (diagnose-divergence stream test)
  (let* ((g (state-growth stream test))
         (k (length g)))
    (if (< k 2)
        (list 'too-short #f g)
        (let ((L* (let loop ((L k))      ; S(L) = (list-ref g (- L 1))
                    (if (and (> L 1) (= (list-ref g (- L 2)) (list-ref g (- k 1))))
                        (loop (- L 1))
                        L))))
          (list (cond ((>= k (* 2 L*)) 'converged)
                      ((>= k min-diverging-Ls) 'diverging)
                      (else 'too-short))
                L* g)))))

(define (divergence-note d)
  (let ((growth (fold (lambda (n acc) (string-append acc " " (number->string n)))
                           "" (caddr d))))
    (case (car d)
      ((converged)
       (string-append "Divergence: S(L) =" growth "; converged at L=" (number->string (cadr d))
                      " with " (number->string (list-ref (caddr d) (- (cadr d) 1))) " states"))
      ((diverging)
       (string-append "Divergence: S(L) =" growth "; DIVERGING (not stable while L doubles)"))
      (else
       (string-append "Divergence: S(L) =" growth "; too little data to test")))))

;; Cached by (stream, test), both by identity: the search asks again for
;; every expansion and report of the same node. Stream -> ((test . d) ...).
(define divergence-cache (make-hash-table eq?))

(define (node-divergence node)
  (let* ((stream (node-stream node))
         (test (setting-test (node-setting node)))
         (hits (hash-table-ref/default divergence-cache stream '()))
         (hit (assq test hits)))
    (if hit
        (cdr hit)
        (let ((d (diagnose-divergence stream test)))
          (hash-table-set! divergence-cache stream (cons (cons test d) hits))
          d))))

(define (make-node stream dictionary trail settings gate)
  (set! work-done (+ work-done (* (length stream) (length settings))))
  (let ((bits (choice-bits settings gate)))
    (argmin node-mdl
            (map (lambda (st)
                   (let* ((L (setting-L st))
                          (m (infer-epsilon-machine stream L (setting-test st)))
                          (e (build-transition-graph stream m L)))
                     (list (add-choice-bits (compute-mdl stream m e dictionary L) bits)
                           stream dictionary m e st trail)))
                 settings))))

(define (node-stats n) (list-ref n 0))
(define (node-mdl n) (car (node-stats n)))
(define (node-stream n) (list-ref n 1))
(define (node-dict n) (list-ref n 2))
(define (node-machine n) (list-ref n 3))
(define (node-edges n) (list-ref n 4))
(define (node-setting n) (list-ref n 5))
(define (node-L n) (setting-L (node-setting n)))
(define (node-trail n) (list-ref n 6))

(define (with-trail node trail) (append (take node 6) (list trail)))

(define (print-node-report lvl node tuned? gate)
  (print-level-report lvl (node-stream node) (node-machine node) (node-edges node)
                      (node-stats node)
                      (append
                       (if tuned?
                           (list (string-append "chosen by MDL: " (setting-label (node-setting node))))
                           '())
                       (if (and (eq? gate 'divergence) (not (leaf-node? node)))
                           (list (divergence-note (node-divergence node)))
                           '())
                       (if (node-class-note node) (list (node-class-note node)) '()))))

;; MODEL-CLASS INNOVATION (README 6, step 3): from finite order to finite
;; state. An order-L machine reads its state off the last L symbols, so a
;; process whose state depends on arbitrarily old symbols (infinite Markov
;; order, e.g. the even process, which must remember the parity of a run of
;; any length) needs more states for every L: it diverges. The next class
;; is a finite-state machine whose state is TRACKED from the start of the
;; stream through its own transitions. It is built from the order-L machine:
;;   1. states the test cannot tell apart by prediction are grouped, undoing
;;      splits that were made only for unifilarity;
;;   2. each (group, symbol) goes to the successor group seen most often on
;;      the order-L trajectory, so rare windows that cannot see far enough
;;      back (e.g. an all-b window) do not break the cycle.
;; It is tried for every data-supported L. Coding: as compute-mdl (plus the
;; class code, see model-classes); the start state is sent, and whenever the
;; tracked state has no edge for the symbol just read, the next state is
;; sent explicitly (log2 |S| bits). The decoder can do all of this.

(define (group-index groups s)          ; position of the group holding state s
  (let loop ((gs groups) (i 0))
    (cond ((null? gs) #f)
          ((memq s (car gs)) i)
          (else (loop (cdr gs) (+ i 1))))))

;; ((group . symbol) . successor-group), by majority over the trajectory.
(define (majority-transitions stream traj groups history-len)
  (let ((v (list->vector stream))
        (table (make-count-table)))     ; context (group . symbol), symbol = successor
    (do ((i history-len (+ i 1))) ((>= (+ i 1) (vector-length v)))
      (let ((a (and (vector-ref traj i) (group-index groups (vector-ref traj i))))
            (b (and (vector-ref traj (+ i 1)) (group-index groups (vector-ref traj (+ i 1))))))
        (if (and a b)
            (count! table (cons a (vector-ref v i)) b 1))))
    (map (lambda (e) (cons (entry-context e) (car (argmax cdr (reverse (entry-counts e))))))
         (reverse (table-entries table)))))

;; Codes the stream with the tracked machine. Returns (bits counts-table
;; contexts overhead): the table holds the symbol counts per tracked group,
;; contexts the group each symbol was coded in (in stream order), and
;; overhead the bits spent naming states rather than symbols.
(define (tracked-bits stream traj groups delta history-len)
  (let ((v (list->vector stream))
        (k (length groups))
        (alpha-size (alphabet-size stream))
        (table (make-count-table)))     ; context = tracked group, or #f
    (let loop ((i 0) (s #f) (bits 0.0) (ctxs '()) (overhead 0.0))
      (if (>= i (vector-length v))
          (list bits table (reverse ctxs) overhead)
          (let* ((start? (= i history-len))
                 (s (if start? (group-index groups (vector-ref traj i)) s))
                 (x (vector-ref v i))
                 (p (/ (+ (table-count table s x) 0.5)
                       (+ (table-total table s) (* 0.5 alpha-size))))
                 (next (and s (assoc-ref (cons s x) delta #f)))
                 (resync? (and s (not next) (< (+ i 1) (vector-length v)))))
            (count! table s x 1)
            (let ((named (if (or start? resync?) (log2 k) 0)))
              (loop (+ i 1)
                    (if resync? (group-index groups (vector-ref traj (+ i 1))) next)
                    (+ bits (- (log2 p)) named)
                    (cons s ctxs) (+ overhead named))))))))

;; Groups the tracked machine visits; the rest (e.g. windows that never
;; occur once the machine is in step) are dropped, and the machine rebuilt.
(define (track stream traj groups history-len)
  (let* ((delta (majority-transitions stream traj groups history-len))
         (coded (tracked-bits stream traj groups delta history-len))
         (visited (filter (lambda (i) (> (table-total (cadr coded) i) 0))
                               (iota (length groups)))))
    (if (= (length visited) (length groups))
        (list groups delta coded)
        (track stream traj (map (lambda (i) (list-ref groups i)) visited) history-len))))

;; A tracked machine from the order-L machine: (stats machine edges).
(define (tracked-machine stream dictionary history-len test)
  (let* ((m (infer-epsilon-machine stream history-len test))
         (traj (state-trajectory stream m history-len))
         (tracked (track stream traj
                         (merge-histories (map (lambda (s) (list (state-id s) (state-count s)
                                                                 (state-counts s)))
                                               m)
                                          test)
                         history-len))
         (groups (car tracked))
         (delta (cadr tracked))
         (coded (caddr tracked))
         (name (lambda (i) (symbol-with-index "S" i)))
         (machine
          (map (lambda (i)
                 (let* ((e (table-entry (cadr coded) i))
                        (total (if e (entry-total e) 0))
                        (counts (if e (entry-counts e) '())))
                   (list (name i) (counts->probs counts (max 1 total)) total counts
                         (append-map (lambda (sid) (state-hists (find
                                                                       (lambda (s) (eq? (state-id s) sid))
                                                                       m)))
                                            (list-ref groups i)))))
               (iota (length groups))))
         (edges (map (lambda (d) (cons (cons (name (caar d)) (cdar d)) (name (cdr d)))) delta))
         (l-model (model-bits stream machine edges dictionary)))
    (list (list (+ l-model (car coded))
                (compute-statistical-complexity machine)
                (compute-entropy-rate machine)
                l-model (car coded))
          machine edges #f #f (cddr coded))))

;; REGISTER MACHINES (README 6, step 3, second and third rungs). A finite
;; control (an order-L machine) plus one register that its edges operate on.
;; Each edge carries an operation: push, pop or none. Every symbol is
;; predicted from (state, what the register shows), so the register carries
;; information the finite control cannot. Two registers:
;;   counter  push adds a unit; the control sees only whether it is empty
;;            (c = 0?). Enough to match unbounded counts (a^n b^n), which no
;;            finite-state machine, tracked or not, can do.
;;   stack    push stores the symbol just read; the control sees the top
;;            symbol. Enough to match nested, typed structure (balanced
;;            brackets of several kinds), which a counter cannot: it knows
;;            how deep, not which bracket is open.
;; Controls with at most max-register-edges edges are tried; the operation
;; assignment is searched exactly up to 6 edges and by a pairwise local
;; search beyond (register-search, below). Coding: control topology +
;; log2 3 bits per edge for its operation; data as for the tracked machine,
;; where a missing edge or a pop from an empty register sends the next state
;; explicitly and empties the register.
(define max-register-edges 12)

(define (all-assignments values n)
  (if (= n 0)
      '(())
      (append-map (lambda (rest) (map (lambda (v) (cons v rest)) values))
                         (all-assignments values (- n 1)))))

;; register = (name push-value view describe-view op-names)
(define counter-register
  (list "counter"
        (lambda (x) 'unit)
        (lambda (stack) (null? stack))
        (lambda (empty?) (if empty? "c=0" "c>0"))
        '("+1" "-1" "0")))

(define stack-register
  (list "stack"
        (lambda (x) x)
        (lambda (stack) (if (null? stack) 'empty (car stack)))
        (lambda (top) (if (eq? top 'empty) "empty" (string-append "top=" (symbol->string top))))
        '("push" "pop" "0")))

(define (register-name r) (list-ref r 0))
(define (register-push-value r) (list-ref r 1))
(define (register-view r) (list-ref r 2))
(define (register-describe r) (list-ref r 3))
(define (op->string r op)
  (list-ref (list-ref r 4) (cond ((> op 0) 0) ((< op 0) 1) (else 2))))

;; Codes the stream with a register machine; gives up (returns #f) once the
;; bits exceed `bound`. delta: ((state . symbol) . (next-state . op)).
;; Returns (bits counts-table peak contexts overhead), peak = the deepest
;; the register got; contexts and overhead as for tracked-bits.
(define (register-bits register stream traj num-states delta history-len bound)
  (let ((v (list->vector stream))
        (alpha-size (alphabet-size stream))
        (push-value (register-push-value register))
        (view (register-view register))
        (table (make-count-table)))     ; context (state . view), or #f
    (let loop ((i 0) (s #f) (stack '()) (depth 0) (bits 0.0) (peak 0) (ctxs '()) (overhead 0.0))
      (cond ((> bits bound) #f)
            ((>= i (vector-length v)) (list bits table peak (reverse ctxs) overhead))
            (else
             (let* ((start? (= i history-len))
                    (s (if start? (vector-ref traj i) s))
                    (ctx (and s (cons s (view stack))))
                    (x (vector-ref v i))
                    (p (/ (+ (table-count table ctx x) 0.5)
                          (+ (table-total table ctx) (* 0.5 alpha-size))))
                    (edge (and s (assoc-ref (cons s x) delta #f)))
                    (op (and edge (cdr edge)))
                    (ok? (and edge (not (and (< op 0) (null? stack)))))
                    (resync? (and s (not ok?) (< (+ i 1) (vector-length v))))
                    (stack2 (cond ((not ok?) '())
                                  ((> op 0) (cons (push-value x) stack))
                                  ((< op 0) (cdr stack))
                                  (else stack)))
                    (depth2 (if ok? (+ depth op) 0)))
               (count! table ctx x 1)
               (loop (+ i 1)
                     (cond (ok? (car edge))
                           (resync? (vector-ref traj (+ i 1)))
                           (else s))
                     stack2 depth2
                     (+ bits (- (log2 p))
                        (if (or start? resync?) (log2 num-states) 0))
                     (max peak depth2)
                     (cons ctx ctxs)
                     (+ overhead (if (or start? resync?) (log2 num-states) 0)))))))))

;; The same code length as register-bits, for scoring the operation
;; assignments quickly: no count table is kept, and lookups are two-level
;; (state, then register view) with eq?/eqv?, so nothing is allocated per
;; step. The arithmetic is done in the same order, so the bits are
;; identical. `v` is the stream as a vector; `dmap` is ((state (symbol
;; . (target . op)) ...) ...).
(define (register-score register v traj num-states dmap history-len bound alpha-size)
  (let ((push-value (register-push-value register))
        (view (register-view register))
        (contexts '()))                 ; ((state (view . (total . counts)) ...) ...)
    (define (entry! s vw)
      (let* ((a (or (assq s contexts)
                    (let ((new (list s))) (set! contexts (cons new contexts)) new)))
             (b (assv vw (cdr a))))
        (if b
            (cdr b)
            (let ((e (cons 0 '())))
              (set-cdr! a (cons (cons vw e) (cdr a)))
              e))))
    (let loop ((i 0) (s #f) (stack '()) (bits 0.0))
      (cond ((> bits bound) #f)
            ((>= i (vector-length v)) bits)
            (else
             (let* ((start? (= i history-len))
                    (s (if start? (vector-ref traj i) s))
                    (e (entry! s (and s (view stack))))
                    (x (vector-ref v i))
                    (c (assq x (cdr e)))
                    (p (/ (+ (if c (cdr c) 0) 0.5)
                          (+ (car e) (* 0.5 alpha-size))))
                    (edge (and s (let ((a (assq s dmap)))
                                   (and a (let ((b (assq x (cdr a)))) (and b (cdr b)))))))
                    (op (and edge (cdr edge)))
                    (ok? (and edge (not (and (< op 0) (null? stack)))))
                    (resync? (and s (not ok?) (< (+ i 1) (vector-length v)))))
               (set-car! e (+ (car e) 1))
               (if c (set-cdr! c (+ (cdr c) 1)) (set-cdr! e (cons (cons x 1) (cdr e))))
               (loop (+ i 1)
                     (cond (ok? (car edge))
                           (resync? (vector-ref traj (+ i 1)))
                           (else s))
                     (cond ((not ok?) '())
                           ((> op 0) (cons (push-value x) stack))
                           ((< op 0) (cdr stack))
                           (else stack))
                     (+ bits (- (log2 p))
                        (if (or start? resync?) (log2 num-states) 0)))))))))

(define (delta->dmap delta)            ; first entry wins, as with assoc
  (fold (lambda (d dmap)
               (let* ((s (caar d))
                      (a (assq s dmap)))
                 (cond ((not a) (append dmap (list (list s (cons (cdar d) (cdr d))))))
                       ((assq (cdar d) (cdr a)) dmap)
                       (else (set-cdr! a (append (cdr a) (list (cons (cdar d) (cdr d)))))
                             dmap))))
             '() delta))

;; Searching the operation assignments. Up to exact-register-edges
;; edges, every assignment is tried (3^E codings, each abandoned once it
;; exceeds the best so far; a later equal score wins). Beyond that, and up
;; to max-register-edges, a local search: start from all no-ops and
;; repeatedly take the best strict improvement among all changes to ONE
;; edge's operation or to TWO edges' operations at once (pairs matter: a
;; push pays only together with its pop), until none improves. That is
;; about 4.5 E^2 codings per round instead of 3^E; it can miss the best
;; assignment. Returns (bits . ops), ops in edge order.
(define exact-register-edges 6)

(define (register-search register v traj num-states edges history-len alpha-size)
  (define e (length edges))
  (define (score ops bound)
    (register-score register v traj num-states
                    (delta->dmap (map (lambda (edge op) (cons (car edge) (cons (cdr edge) op)))
                                      edges ops))
                    history-len bound alpha-size))
  (define (set-op ops j op) (map (lambda (o k) (if (= k j) op o)) ops (iota e)))
  (define (neighbours ops)           ; every change to one or two edges
    (apply append
           (map (lambda (j)
                  (apply append
                         (map (lambda (op)
                                (if (= op (list-ref ops j))
                                    '()
                                    (let ((one (set-op ops j op)))
                                      (cons one
                                            (apply append
                                                   (map (lambda (k)
                                                          (map (lambda (op2) (set-op one k op2))
                                                               (filter
                                                                (lambda (op2)
                                                                  (not (= op2 (list-ref ops k))))
                                                                '(1 -1 0))))
                                                        (iota (- e j 1) (+ j 1))))))))
                              '(1 -1 0))))
                (iota e))))
  (if (<= e exact-register-edges)
      (fold (lambda (ops best)
                   (let ((bits (score ops (if best (car best) 1e300))))
                     (if bits (cons bits ops) best)))
                 #f
                 (all-assignments '(1 -1 0) e))
      (let climb ((best (let ((ops (map (lambda (x) 0) edges))) (cons (score ops 1e300) ops))))
        (let ((next (fold (lambda (ops best)
                                 (let ((bits (score ops (car best))))
                                   (if (and bits (< bits (car best))) (cons bits ops) best)))
                               best (neighbours (cdr best)))))
          (if (< (car next) (car best)) (climb next) best)))))

;; The best register machine on the order-L control: (stats machine edges
;; note peak), or #f if the control has too many edges.
(define (register-machine register)
  (lambda (stream dictionary history-len test)
    (let* ((m (infer-epsilon-machine stream history-len test))
           (edges (build-transition-graph stream m history-len))
           (traj (state-trajectory stream m history-len)))
      (and (<= (length edges) max-register-edges)
           (let* ((l-model (+ (model-bits stream m edges dictionary)
                              (* (length edges) (log2 3))))
                  (v (list->vector stream))
                  (alpha-size (alphabet-size stream))
                  (num-states (max 1 (length m)))
                  (delta-of (lambda (ops)
                              (map (lambda (e op) (cons (car e) (cons (cdr e) op))) edges ops)))
                  (scored                 ; (bits . ops)
                   (register-search register v traj num-states edges history-len alpha-size))
                  (best                   ; the winner, re-coded with its count table
                   (let ((coded (register-bits register stream traj num-states
                                               (delta-of (cdr scored)) history-len 1e300)))
                     (list (car coded) (cadr coded) (cdr scored) (caddr coded)
                           (cdddr coded))))
                  (machine              ; one record per (state, register view) context
                   (map (lambda (e)
                          (let ((ctx (entry-context e)))
                            (list (string->symbol
                                   (string-append (symbol->string (car ctx)) "/"
                                                  ((register-describe register) (cdr ctx))))
                                  (counts->probs (entry-counts e) (entry-total e))
                                  (entry-total e) (entry-counts e) '())))
                        (sort-by (lambda (e) (symbol->string (car (entry-context e)))) string<?
                                 (filter entry-context (reverse (table-entries (cadr best)))))))
                  (note (string-append
                         (fold
                          (lambda (pair acc)
                            (let ((e (car pair)))
                              (string-append acc " " (symbol->string (caar e))
                                             " -" (symbol->string (cdar e)) "/"
                                             (op->string register (cdr pair)) "-> "
                                             (symbol->string (cdr e)) ";")))
                          (string-append (register-name register) " operations:")
                          (map cons edges (caddr best)))
                         " peak " (register-name register) " depth "
                         (number->string (cadddr best)))))
             (list (list (+ l-model (car best))
                         (compute-statistical-complexity machine)
                         (compute-entropy-rate machine)
                         l-model (car best))
                   machine edges note (cadddr best) (list-ref best 4)))))))

;; The model classes a divergence-gated search may choose from. Every node
;; of such a search pays log2 of their number to name its class, the
;; default order-L class included, so the class code is a complete prefix
;; code (Kraft sum exactly 1). Under the strict and lookahead gates only
;; order-L is possible, and naming it costs nothing.
(define model-classes '(order-L tracked counter stack nested))

(define (choice-bits settings gate)
  (+ (log2 (length settings))
     (if (eq? gate 'divergence) (log2 (length model-classes)) 0)))

(define (add-choice-bits stats bits)
  (list (+ (car stats) bits) (cadr stats) (caddr stats)
        (+ (cadddr stats) bits) (car (cddddr stats))))

;; An innovation step: the best machine of a new class over every
;; data-supported L (and L = 0), as a node of the search with no causal
;; states to rewrite. `build` returns (stats machine edges [note [peak
;; [coding]]]) or #f, coding = (contexts overhead) as from tracked-bits.
;; The setting becomes (L test label class note peak subs); for subs see
;; CONTEXT STREAMS below.
(define (make-class-node node settings gate class build describe)
  (let* ((stream (node-stream node))
         (test (setting-test (node-setting node)))
         (Ls (iota (+ 1 (length (caddr (node-divergence node))))))
         (candidates (filter cadr
                                  (map (lambda (L) (list L (build stream (node-dict node) L test)))
                                       Ls))))
    (and (pair? candidates)
         (let* ((best (argmin (lambda (c) (car (car (cadr c)))) candidates))
                (L (car best))
                (t (cadr best))
                (split (and (> (length t) 5)
                            (context-split stream (list-ref t 5) settings gate)))
                (stats (cond (split (with-data-bits (car t) (car split)))
                             ((> (length t) 5)
                              (with-data-bits (car t) (+ (list-ref (car t) 4) 1)))
                             (else (car t)))))
           (list (add-choice-bits stats (choice-bits settings gate))
                 stream (node-dict node) (cadr t) (caddr t)
                 (list L test (describe L) class
                       (let ((note (and (> (length t) 3) (list-ref t 3))))
                         (if split
                             (fold (lambda (sub acc)
                                     (string-append (or acc "") (if acc "; " "")
                                                    (context-sub-note sub)))
                                   note (cdr split))
                             note))
                       (and (> (length t) 4) (list-ref t 4))
                       (if split (cdr split) '()))
                 '())))))

;; CONTEXT STREAMS (README 6, step 3: class innovation at more than one
;; level). A tracked or register machine codes each symbol in a context
;; (its state, and what the register shows) with a Krichevsky-Trofimov
;; estimator, as if the symbols read in one context were independent. They
;; need not be: the counts a counter matches can follow a pattern of their
;; own. So the symbols read in each context, in order, form a stream,
;; which is read as RUNS of its most frequent symbol, each closed by
;; another symbol, one token per run: a a a b a b reads as a^3.b a^1.b. A
;; counter's choice between going on and stopping is such a stream, and
;; its tokens are the counts it matched: the register's values become the
;; alphabet of the level above (Crutchfield's renormalization, where the
;; new machine's resources become the next level's symbols). The tokens
;; are handed to a hierarchy search of their own, with every class open to
;; it: the level above a class machine can chunk, or innovate a class
;; again. (Searching the context stream itself, symbol by symbol, never
;; beat the runs reading on the streams here and doubled the run time, so
;; it is not tried.)
;;
;; The decoder knows each symbol's context before reading it, so it can
;; draw the symbol from that context's stream, decoded beforehand. Coding:
;; 1 bit says whether any context stream is searched; if so, each context
;; pays 1 bit to say how it is coded: by KT, as before, or by runs, at the
;; search's MDL plus gamma(tokens), the run symbol, and each kind of token
;; spelled (gamma(run + 1), then the closing symbol or the end of the
;; stream), since the search needs them and KT needs none. Only streams of
;; at least min-context-tokens tokens are searched, and only
;; max-class-depth class levels deep. Returns (data-bits . subs) or #f
;; when no context stream pays; subs = ((context symbols best kinds run)
;; ...), kinds = ((token run-length . closer) ...), run = the run symbol.
(define min-context-tokens 16)
(define max-class-depth 2)
(define class-depth 0)

(define (kt-sequence-bits xs alpha-size)
  (let loop ((xs xs) (counts '()) (n 0) (bits 0.0))
    (if (null? xs)
        bits
        (let* ((c (assv (car xs) counts))
               (p (/ (+ (if c (cdr c) 0) 0.5) (+ n (* 0.5 alpha-size)))))
          (if c (set-cdr! c (+ (cdr c) 1)))
          (loop (cdr xs)
                (if c counts (cons (cons (car xs) 1) counts))
                (+ n 1)
                (- bits (log2 p)))))))

;; ((context . symbols) ...), contexts in order of first use.
(define (context-streams stream contexts)
  (let loop ((xs stream) (cs contexts) (acc '()))
    (if (null? xs)
        (map (lambda (e) (cons (car e) (reverse (cdr e)))) (reverse acc))
        (let ((e (assoc (car cs) acc)))
          (if e
              (begin (set-cdr! e (cons (car xs) (cdr e))) (loop (cdr xs) (cdr cs) acc))
              (loop (cdr xs) (cdr cs) (cons (list (car cs) (car xs)) acc)))))))

;; The runs reading: (symbol tokens kinds), kinds = ((token run . closer)
;; ...) in order of first use, closer #f for a final run left open.
(define (run-token x k closer)
  (string->symbol (string-append (symbol->string x) "^" (number->string k)
                                 (if closer (string-append "." (symbol->string closer)) ""))))

(define (run-reading xs)
  (let ((x (car (argmax cdr (reverse (symbol-counts xs))))))
    (let loop ((xs xs) (k 0) (tokens '()) (kinds '()))
      (define (emit closer)
        (let ((t (run-token x k closer)))
          (values (cons t tokens)
                  (if (assq t kinds) kinds (cons (cons t (cons k closer)) kinds)))))
      (cond ((null? xs)
             (if (> k 0)
                 (call-with-values (lambda () (emit #f))
                   (lambda (ts ks) (list x (reverse ts) (reverse ks))))
                 (list x (reverse tokens) (reverse kinds))))
            ((eq? (car xs) x) (loop (cdr xs) (+ k 1) tokens kinds))
            (else (call-with-values (lambda () (emit (car xs)))
                    (lambda (ts ks) (loop (cdr xs) 0 ts ks))))))))

(define (runs->stream x tokens kinds)
  (append-map (lambda (t)
                (let ((kind (cdr (assq t kinds))))
                  (append (repeat-list (list x) (car kind))
                          (if (cdr kind) (list (cdr kind)) '()))))
              tokens))

(define (symbol-counts xs)
  (fold (lambda (x acc)
          (let ((c (assq x acc)))
            (if c (begin (set-cdr! c (+ (cdr c) 1)) acc) (cons (cons x 1) acc))))
        '() xs))

;; Context streams with the same symbols recur across the nodes of a
;; search; interning them lets search-hierarchy's cache (keyed on the
;; stream's identity) answer the repeats.
(define interned-streams (make-list-table))

(define (intern-stream xs)
  (or (hash-table-ref/default interned-streams xs #f)
      (begin (hash-table-set! interned-streams xs xs) xs)))

(define (sub-search xs settings gate)
  (set! class-depth (+ class-depth 1))
  (let ((r (search-hierarchy (intern-stream xs) 8 settings 6 4 6 gate)))
    (set! class-depth (- class-depth 1))
    (cadr r)))

;; The cheapest coding of one context stream: (bits best kinds run), best
;; #f for KT.
(define (code-context-stream xs alpha-size settings gate)
  (let* ((n (length xs))
         (kt (list (kt-sequence-bits xs alpha-size) #f '() #f))
         (runs (let* ((r (run-reading xs))
                      (tokens (cadr r))
                      (kinds (caddr r)))
                 (and (>= (length tokens) min-context-tokens)
                      (< (length tokens) n)
                      (let ((best (sub-search tokens settings gate)))
                        (list (+ (node-mdl best) (gamma-bits (length tokens))
                                 (log2 alpha-size)
                                 (gamma-bits (+ (length kinds) 1))
                                 (sum (map (lambda (k) (+ (gamma-bits (+ (cadr k) 1))
                                                          (log2 alpha-size)))
                                           kinds)))
                              best kinds (car r)))))))
    (if (and runs (< (car runs) (car kt))) runs kt)))

(define (context-split stream coding settings gate)
  (and (< class-depth max-class-depth)
       (eq? gate 'divergence)
       (let* ((alpha-size (alphabet-size stream))
              (rows                      ; (context symbols kt-bits coded)
               (map (lambda (e)
                      (list (car e) (cdr e) (kt-sequence-bits (cdr e) alpha-size)
                            (code-context-stream (cdr e) alpha-size settings gate)))
                    (context-streams stream (car coding))))
              (plain (+ (cadr coding) (sum (map caddr rows))))
              (split (+ (cadr coding) 1 (length rows)
                        (sum (map (lambda (r) (car (cadddr r))) rows)))))
         (and (< split plain)
              (cons split
                    (filter-map (lambda (r)
                                  (let ((c (cadddr r)))
                                    (and (cadr c)
                                         (list (car r) (cadr r) (cadr c) (caddr c) (cadddr c)))))
                                rows))))))

;; stats with the data part replaced.
;; "context S0/c>0 (200 symbols) read as runs of a: 40 tokens of 2 kinds,
;; coded at 45.36 bits by ...", what the search found for the tokens.
(define (context->string ctx)
  (cond ((not ctx) "start")
        ((integer? ctx) (symbol->string (symbol-with-index "S" ctx)))
        ((pair? ctx)
         (string-append (symbol->string (car ctx)) "/"
                        (cond ((eq? (cdr ctx) #t) "c=0")
                              ((eq? (cdr ctx) #f) "c>0")
                              ((eq? (cdr ctx) 'empty) "empty")
                              (else (string-append "top=" (symbol->string (cdr ctx)))))))
        (else "?")))

(define (context-sub-note sub)          ; (context symbols best kinds run)
  (let ((best (caddr sub))
        (kinds (cadddr sub)))
    (string-append
     "context " (context->string (car sub)) " (" (number->string (length (cadr sub)))
     " symbols) read as runs of " (symbol->string (list-ref sub 4)) ": "
     (number->string (length (cadr (run-reading (cadr sub))))) " tokens of "
     (number->string (length kinds)) " kinds"
     (if (<= (length kinds) 6)
         (string-append " (" (fold (lambda (k acc)
                                     (string-append acc (if (string=? acc "") "" " ")
                                                    (symbol->string (car k))))
                                   "" kinds) ")")
         "")
     ", coded at " (number->string (round2 (node-mdl best))) " bits by "
     (case (node-class best)
       ((order-L)
        (string-append "an order-" (number->string (node-L best)) " machine with "
                       (number->string (length (node-machine best))) " states"
                       (if (pair? (node-dict best))
                           (string-append " over " (number->string (length (node-dict best)))
                                          " macros")
                           "")))
       (else (string-append "a " (symbol->string (node-class best)) " machine"
                            (if (node-class-note best)
                                (string-append " [" (node-class-note best) "]")
                                "")))))))

(define (with-data-bits stats data)
  (list (+ (cadddr stats) data) (cadr stats) (caddr stats) (cadddr stats) data))

(define (make-tracked-node node settings gate)
  (make-class-node node settings gate 'tracked tracked-machine
                   (lambda (L)
                     (string-append "finite-state machine tracked from the start, built from the L="
                                    (number->string L) " machine"))))

(define (register-node-maker class register)
  (lambda (node settings gate)
    (make-class-node node settings gate class (register-machine register)
                     (lambda (L)
                       (string-append (register-name register) " machine: the L="
                                      (number->string L) " machine as finite control, plus one "
                                      (register-name register))))))

(define make-counter-node (register-node-maker 'counter counter-register))
(define make-stack-node (register-node-maker 'stack stack-register))

;; NESTED MACHINES (README 6, step 3, the last rung). At the onset of chaos
;; in the logistic map, the number of causal states grows without bound,
;; and chunking does not help: renormalizing the stream gives back the same
;; stream, relabelled, at every level (Crutchfield and Young 1989). What is
;; finite is the RENORMALIZATION ITSELF: a substitution sigma, mapping each
;; symbol to a word, whose fixed point F = sigma(F) contains the stream.
;; One rule then stands for every level of the hierarchy, however deep the
;; data go: the hierarchy has closed on itself.
;;
;; A measured stream need not start at the fixed point's first symbol, may
;; begin with a transient (an orbit approaching its attractor), and may be
;; misread anywhere, so the stream is coded as the window of F at an
;; offset k, plus exceptions:
;;   log2 |A|                     the seed (F's first symbol)
;;   |A| log2(m + 1)              each image's length, 0 for unused symbols
;;   sum |sigma(a)| log2 |A|      the images
;;   log2((span - 1) n + 1)       the offset, any start in F's first
;;                                span * n symbols (F's length is fixed by n)
;;   gamma(e + 1) + log2 C(n, e)  how many exceptions, and where
;;     + e log2(|A| - 1)          and what each one is instead
;; with images of at most m = max-image-len symbols. Given its length,
;; the stream follows. The exceptions are a binary channel whose rate is
;; learned (log2 C(n, e) is about n H(e/n)), so a transient costs a few
;; of them and symbols misread at random throughout cost about H(p) each.
;;
;; The stream may also be a RELABELLING of a fixed point: x = tau(F), with
;; F over a hidden alphabet that tau merges (a morphic sequence, such as
;; the Rudin-Shapiro sequence: sigma over four letters, tau onto two). No
;; substitution on x's own letters has x as its fixed point. If sigma is
;; K-uniform and tau(sigma(b)) tells the hidden letters b apart, though,
;; then cutting x into aligned blocks of K symbols gives a stream y over
;; the blocks that IS a fixed point, of tau sigma tau^-1 (recoded): a
;; macro level, aligned, below the nested machine. So every stream is also
;; read as its blocks of K = 2 .. max-lift symbols, at each phase, and the
;; readings compete by MDL. On a lifted reading the search looks only at
;; uniform substitutions (every image of 2, 3 or 4 blocks), the case the
;; lift is for, which keeps it small. A lifted reading pays for its blocks (each
;; spelled in the stream's alphabet), its phase, and the symbols before
;; the first block and after the last; blocks seen only once are not
;; letters of y but exceptions, spelled out.
(define max-image-len 4)
(define max-nested-alphabet 8)
(define max-nested-steps 20000)   ; closure tests of the image search, per reading
(define nested-span 4)            ; F is grown to nested-span * n symbols
(define nested-frequency-slack 0.1)
(define nested-noise 0.05)        ; closure may fail on this share of pairs
(define nested-probe 16)          ; length of the words that place F
(define nested-offsets 32)        ; offsets scored per seed, by votes
(define max-lift 4)               ; blocks of up to this many symbols
(define nested-fits 256)          ; candidates fitted per reading

(define (gamma-bits k)            ; Elias gamma code of an integer k >= 1
  (+ 1 (* 2 (exact (floor (+ 1e-9 (log2 k)))))))

(define (log2-choose n k)
  (let loop ((i 0) (acc 0.0))
    (if (= i k) acc (loop (+ i 1) (+ acc (log2 (/ (- n i) (+ i 1))))))))

(define (substitution-bits sigma alpha-size)
  (+ (log2 alpha-size)
     (* alpha-size (log2 (+ max-image-len 1)))
     (* (log2 alpha-size) (sum (map (lambda (e) (length (cdr e))) sigma)))))

;; How many exceptions and where; what each one is, is coded by the reading.
(define (exception-place-bits e n)
  (+ (gamma-bits (+ e 1)) (log2-choose n e)))

;; Words are coded as integers, base B = |A| + 1, with each symbol's digit
;; its index in the alphabet plus 1, so word sets of up to c symbols are
;; bit vectors of B^c entries rather than hash tables.
(define (word-code w index base)
  (fold (lambda (a acc) (+ (* acc base) (cdr (assq a index)))) 0 w))

;; The distinct words of length len in v[from..to), in order of first
;; appearance, each with its count: ((word . count) ...).
(define (factor-counts v from to len index base)
  (let ((counts (make-vector (expt base len) 0)))
    (let loop ((i from) (acc '()))
      (if (> (+ i len) to)
          (map (lambda (w) (cons w (vector-ref counts (word-code w index base))))
               (reverse acc))
          (let* ((w (vector->list v i (+ i len)))
                 (k (word-code w index base))
                 (c (vector-ref counts k)))
            (vector-set! counts k (+ c 1))
            (loop (+ i 1) (if (= c 0) (cons w acc) acc)))))))

;; Candidate substitutions, read off the stream's second half (past any
;; transient). Each of the given letters seen there gets an image among the
;; words seen there at least twice, of the given lengths; a letter
;; not seen there is unused, and so is any symbol that is not a letter. The
;; search assigns images letter by letter and prunes on CLOSURE: if x y
;; occurs, so does sigma(x) sigma(y), since F = sigma(F), so every word of
;; up to max-image-len + 1 symbols in it must occur too. A misread symbol
;; makes pairs that F lacks, so closure may fail on pairs that make up
;; nested-noise of the pairs seen. A candidate needs a seed: a letter
;; whose image starts with itself and is longer than 1. The search stops
;; after max-nested-steps closure tests.
(define (substitution-candidates v letters lengths)
  (let* ((n (vector-length v))
         (from (quotient n 2))
         (c (+ max-image-len 1))
         (symbols (delete-duplicates (vector->list v)))
         (index (map cons symbols (iota (length symbols) 1)))
         (base (+ 1 (length symbols)))
         (closure (make-vector (expt base c) #f))
         (letter? (lambda (a) (memq a letters)))
         (pairs (filter (lambda (p) (and (letter? (caar p)) (letter? (cadar p))))
                        (factor-counts v from n 2 index base)))
         (allowance (* nested-noise (sum (map cdr pairs))))
         (seen (filter letter? (map caar (factor-counts v from n 1 index base))))
         (words (append-map (lambda (len)
                              (filter-map (lambda (wc) (and (>= (cdr wc) 2) (every letter? (car wc))
                                                            (car wc)))
                                          (factor-counts v from n len index base)))
                            lengths))
         (steps 0)
         (found '()))
    (do ((len 2 (+ len 1))) ((> len c))
      (do ((i from (+ i 1))) ((> (+ i len) n))
        (vector-set! closure (word-code (vector->list v i (+ i len)) index base) #t)))
    (define (occurs? w)
      (let loop ((w w))
        (cond ((< (length w) 2) #t)
              ((<= (length w) c) (vector-ref closure (word-code w index base)))
              (else (and (vector-ref closure (word-code (take w c) index base))
                         (loop (cdr w)))))))
    ;; The pair occurrences sigma2 = ((a . w) . sigma) newly fails to close.
    (define (misses sigma2)
      (let ((a (caar sigma2)))
        (let loop ((ps pairs) (k 0))
          (if (null? ps)
              k
              (let* ((p (caar ps))
                     (x (and (or (eq? (car p) a) (eq? (cadr p) a)) (assq (car p) sigma2)))
                     (y (and x (assq (cadr p) sigma2))))
                (if y (set! steps (+ steps 1)))
                (loop (cdr ps)
                      (if (and y (not (occurs? (append (cdr x) (cdr y)))))
                          (+ k (cdar ps))
                          k)))))))
    (let assign ((syms letters) (sigma '()) (missed 0))
      (cond ((> steps max-nested-steps) #f)
            ((null? syms)
             (if (find (lambda (e) (and (> (length (cdr e)) 1) (eq? (cadr e) (car e)))) sigma)
                 (set! found (cons (reverse sigma) found))))
            ((memq (car syms) seen)
             (for-each (lambda (w)
                         (let* ((s2 (cons (cons (car syms) w) sigma))
                                (m2 (+ missed (misses s2))))
                           (if (<= m2 allowance) (assign (cdr syms) s2 m2))))
                       words))
            (else (assign (cdr syms) (cons (cons (car syms) '()) sigma) missed))))
    (reverse found)))

;; Letter frequencies of sigma^k(seed), for the first k at which it covers
;; n symbols, from counts alone (sigma is not applied to any word).
(define (substitution-frequencies sigma seed n)
  (let loop ((counts (list (cons seed 1))))
    (let ((total (sum (map cdr counts))))
      (if (>= total n)            ; the seed's image grows, so this ends
          (map (lambda (e) (cons (car e) (/ (cdr e) total))) counts)
          (let ((next (map (lambda (e) (cons (car e) 0)) sigma)))
            (for-each (lambda (e)
                        (for-each (lambda (b)
                                    (let ((cell (assq b next)))
                                      (set-cdr! cell (+ (cdr cell) (cdr e)))))
                                  (cdr (assq (car e) sigma))))
                      counts)
            (loop (filter (lambda (e) (> (cdr e) 0)) next)))))))

;; The decoder: the first n symbols of sigma's fixed point from seed, each
;; symbol written as the image of one already written.
(define (substitution-prefix sigma seed n)
  (let ((v (make-vector n seed)))
    (let loop ((i 0) (p 0))
      (if (>= p n)
          v
          (let put ((w (cdr (assq (vector-ref v i) sigma))) (p p))
            (cond ((null? w) (loop (+ i 1) p))
                  (else (if (< p n) (vector-set! v p (car w)))
                        (put (cdr w) (+ p 1)))))))))

;; Every position at which the word v[from..to) occurs in the vector f
;; (Knuth-Morris-Pratt).
(define (occurrences-of v from to f)
  (let* ((m (- to from))
         (fail (make-vector (+ m 1) 0))
         (pat (lambda (i) (vector-ref v (+ from i)))))
    (vector-set! fail 0 -1)
    (do ((i 1 (+ i 1))) ((> i m))
      (let loop ((k (vector-ref fail (- i 1))))
        (if (and (>= k 0) (not (eq? (pat k) (pat (- i 1)))))
            (loop (vector-ref fail k))
            (vector-set! fail i (+ k 1)))))
    (let scan ((j 0) (k 0) (acc '()))
      (cond ((= k m) (scan j (vector-ref fail m) (cons (- j m) acc)))
            ((= j (vector-length f)) (reverse acc))
            ((eq? (vector-ref f j) (pat k)) (scan (+ j 1) (+ k 1) acc))
            ((= k 0) (scan (+ j 1) 0 acc))
            (else (scan j (vector-ref fail k) acc))))))

(define (exceptions-at v f k)          ; ((i . v_i) ...) where v and F[k..] differ
  (let loop ((i (- (vector-length v) 1)) (acc '()))
    (if (< i 0)
        acc
        (loop (- i 1) (if (eq? (vector-ref v i) (vector-ref f (+ k i)))
                          acc
                          (cons (cons i (vector-ref v i)) acc))))))

;; Where the stream may sit in F: the stream's second half is cut into
;; words of nested-probe symbols, from the end, and each place a word
;; occurs in F votes for an offset. A word with a misread symbol in it
;; votes for nothing, or for the wrong place; the clean ones agree. The
;; nested-offsets offsets with the most votes are returned, or none if
;; not one of the last four words occurs in F at all.
(define (candidate-offsets v f)
  (candidate-offsets/from v f (quotient (vector-length v) 2)))

(define (candidate-offsets/from v f lo)
  (let* ((n (vector-length v))
         (last-k (- (vector-length f) n))
         (votes (make-hash-table eqv?)))
    (let loop ((start (- n nested-probe)) (j 0) (hits 0))
      (if (or (< start lo) (and (= j 4) (= hits 0)))
          (let ((ranked (sort-by (lambda (kv) (- (cdr kv))) <
                                 (sort-by car < (hash-table->alist votes)))))
            (map car (take ranked (min nested-offsets (length ranked)))))
          (let ((ks (filter (lambda (k) (and (>= k 0) (<= k last-k)))
                            (map (lambda (pos) (- pos start))
                                 (occurrences-of v start (+ start nested-probe) f)))))
            (for-each (lambda (k) (hash-table-update!/default votes k (lambda (c) (+ c 1)) 0))
                      ks)
            (loop (- start nested-probe) (+ j 1) (if (pair? ks) (+ hits 1) hits)))))))

;; The seeds of sigma: letters whose image starts with themselves and is
;; longer than 1.
(define (substitution-seeds sigma)
  (map car (filter (lambda (e) (and (> (length (cdr e)) 1) (eq? (cadr e) (car e)))) sigma)))

;; How far the letter frequencies of F (from seed) are from those of the
;; stream's second half: the largest difference, over sigma's letters.
(define (frequency-distance sigma seed v)
  (let* ((n (vector-length v))
         (from (quotient n 2))
         (freqs (substitution-frequencies sigma seed n)))
    (fold (lambda (a d)
            (let ((f (let ((e (assq a freqs))) (if e (cdr e) 0)))
                  (g (/ (let count ((i from) (k 0))
                          (if (= i n) k (count (+ i 1) (if (eq? (vector-ref v i) a) (+ k 1) k))))
                        (- n from))))
              (max d (abs (- f g)))))
          0 (map car sigma))))

(define (frequency-ok? sigma seed v)
  (<= (frequency-distance sigma seed v) nested-frequency-slack))

;; The candidates worth fitting: those whose best seed's frequencies are
;; within nested-frequency-slack, the nested-fits closest first.
(define (rank-candidates cands v)
  (let* ((scored (filter-map
                  (lambda (sigma)
                    (let ((ds (map (lambda (seed) (frequency-distance sigma seed v))
                                   (substitution-seeds sigma))))
                      (and (pair? ds)
                           (let ((d (fold min 1 ds)))
                             (and (<= d nested-frequency-slack) (cons d sigma))))))
                  cands))
         (ranked (sort-by car < scored)))
    (map cdr (take ranked (min nested-fits (length ranked))))))

;; The best fit of one substitution: (bits seed offset exceptions), or #f.
;; value-bits gives the cost of the exceptions' values. F is grown from
;; each possible seed to nested-span * n symbols, and the candidate
;; offsets are scored with their exceptions. A seed is rejected first if
;; F's letter frequencies differ from those of the stream's second half by
;; more than nested-frequency-slack.
(define (substitution-fit sigma v alpha-size value-bits)
  (let ((n (vector-length v)))
    (and
     (>= n (* 4 nested-probe))
     (let try ((seeds (filter (lambda (seed) (frequency-ok? sigma seed v))
                              (substitution-seeds sigma)))
               (best #f))
       (if (null? seeds)
           best
           (let* ((seed (car seeds))
                  (f (substitution-prefix sigma seed (* nested-span n)))
                  (fits (map (lambda (k)
                               (let ((ex (exceptions-at v f k)))
                                 (list (+ (substitution-bits sigma alpha-size)
                                          (log2 (+ (* (- nested-span 1) n) 1))
                                          (gamma-bits 1)          ; no slips
                                          (exception-place-bits (length ex) n)
                                          (value-bits ex))
                                       seed k ex)))
                             (candidate-offsets v f))))
             (try (cdr seeds)
                  (if (null? fits)
                      best
                      (let ((b (argmin car fits)))
                        (if (or (not best) (< (car b) (car best))) b best))))))))))

;; SLIPS: an inserted or dropped symbol shifts everything after it against
;; F, so one offset leaves every later symbol an exception. A slip is a
;; place where the offset changes: stream symbol i is F[k(i) + i], with
;; k(i) constant between slips. The offsets the stream may slip to are
;; those within nested-max-slip of the fit's own offset (a few inserted or
;; dropped symbols), and those its probe words vote for, now over the
;; whole stream (in a stream whose words recur all over F, the votes alone
;; spread too thin to reach the neighbours); a Viterbi
;; pass over positions and offsets finds where to switch, paying log2 n +
;; 3 bits a switch and log2 n bits an exception, and the result is then
;; costed exactly: gamma(slips + 1), log2 C(n - 1, slips) for where they
;; are, and per slip gamma(|shift|) plus 1 bit for its sign, in place of
;; the single offset's gamma(1). The first offset is coded as before. Only
;; a few fits of a node are refined this way (slipped-fits).
;; Returns (bits offset exceptions slips) or #f if no slip pays;
;; slips = ((position . offset) ...).
(define nested-slip-fits 4)
(define nested-max-slip 8)

(define (slip-fit sigma seed y offset value-bits model-bits)
  (let* ((m (vector-length y))
         (f (substitution-prefix sigma seed (* nested-span m)))
         (last-k (- (vector-length f) m))
         (ks (list->vector
              (delete-duplicates
               (append (filter (lambda (k) (<= 0 k last-k))
                               (map (lambda (d) (+ offset d))
                                    (iota (+ 1 (* 2 nested-max-slip)) (- nested-max-slip))))
                       (candidate-offsets/from y f 0)))))
         (nk (vector-length ks))
         (c-ex (log2 m))
         (c-sw (+ (log2 m) 3))
         (pred (make-vector (* m nk) 0))
         (mis (lambda (i j) (if (eq? (vector-ref y i) (vector-ref f (+ (vector-ref ks j) i)))
                                0 c-ex))))
    (let loop ((i 0) (cost (make-vector nk 0.0)))
      (if (< i m)
          (let* ((b (let scan ((j 1) (b 0))
                      (cond ((= j nk) b)
                            ((< (vector-ref cost j) (vector-ref cost b)) (scan (+ j 1) j))
                            (else (scan (+ j 1) b)))))
                 (next (make-vector nk 0.0)))
            (do ((j 0 (+ j 1))) ((= j nk))
              (let ((stay (vector-ref cost j))
                    (switch (if (= i 0) 1e300 (+ (vector-ref cost b) c-sw))))
                (vector-set! pred (+ (* i nk) j) (if (<= stay switch) j b))
                (vector-set! next j (+ (min stay switch) (mis i j)))))
            (loop (+ i 1) next))
          ;; backtrack: the offset index at every position
          (let* ((end (let scan ((j 1) (b 0))
                        (cond ((= j nk) b)
                              ((< (vector-ref cost j) (vector-ref cost b)) (scan (+ j 1) j))
                              (else (scan (+ j 1) b)))))
                 (path (let back ((i (- m 1)) (j end) (acc '()))
                         (if (< i 0) acc
                             (back (- i 1) (vector-ref pred (+ (* i nk) j))
                                   (cons (vector-ref ks j) acc)))))
                 (slips (let walk ((i 1) (prev (car path)) (rest (cdr path)) (acc '()))
                          (cond ((null? rest) (reverse acc))
                                ((= (car rest) prev) (walk (+ i 1) prev (cdr rest) acc))
                                (else (walk (+ i 1) (car rest) (cdr rest)
                                            (cons (cons i (car rest)) acc))))))
                 (ex (let collect ((i 0) (ks path) (acc '()))
                       (cond ((= i m) (reverse acc))
                             ((eq? (vector-ref y i) (vector-ref f (+ (car ks) i)))
                              (collect (+ i 1) (cdr ks) acc))
                             (else (collect (+ i 1) (cdr ks)
                                            (cons (cons i (vector-ref y i)) acc))))))
                 (shift-bits (let sum-shifts ((prev (car path)) (sl slips) (acc 0))
                               (if (null? sl) acc
                                   (sum-shifts (cdar sl) (cdr sl)
                                               (+ acc 1 (gamma-bits (abs (- (cdar sl) prev)))))))))
            (and (pair? slips)
                 (list (+ model-bits
                          (log2 (+ (* (- nested-span 1) m) 1))
                          (gamma-bits (+ (length slips) 1))
                          (log2-choose (- m 1) (length slips))
                          shift-bits
                          (exception-place-bits (length ex) m)
                          (value-bits ex))
                       (car path) ex slips)))))))

;; How many levels one rule stands for: the number of times sigma is applied
;; to the seed before the word covers offset + n symbols.
(define (substitution-depth sigma seed n)
  (let loop ((len-of (map (lambda (e) (cons (car e) 1)) sigma)) (k 0))
    (if (>= (cdr (assq seed len-of)) n)
        k
        (loop (map (lambda (e)
                     (cons (car e) (sum (map (lambda (a) (cdr (assq a len-of))) (cdr e)))))
                   sigma)
              (+ k 1)))))

(define (words->string w)
  (fold (lambda (a acc) (string-append acc (if (string=? acc "") "" " ") (symbol->string a)))
        "" w))

(define (substitution->string sigma)
  (fold (lambda (e acc)
          (if (null? (cdr e))
              acc
              (string-append acc (if (string=? acc "") "" "; ")
                             (symbol->string (car e)) " -> " (words->string (cdr e)))))
        "" sigma))

;; READINGS of a stream for the nested class: the stream itself, and its
;; aligned blocks of K = 2 .. max-lift symbols from each phase. A reading
;; is (y letters overhead value-bits lift): the vector to fit, the letters
;; that may have images, the bits spent before the fit, the cost of the
;; exceptions' values, and #f or the lift (K phase head tail m blocks),
;; where blocks maps each block symbol, named [a b ...], to its symbols.
;; The reading itself costs log2 max-lift (which K), then log2 K (phase).
(define (block-symbol w)
  (string->symbol (string-append "[" (words->string w) "]")))

(define (nested-readings stream)
  (let* ((v (list->vector stream))
         (n (vector-length v))
         (alpha (alphabet-size stream))
         (plain (list v (delete-duplicates stream) (log2 max-lift)
                      (lambda (ex) (* (length ex) (log2 (max 1 (- alpha 1)))))
                      #f)))
    (cons plain
          (append-map
           (lambda (K)
             (filter-map
              (lambda (phase)
                (let* ((m (quotient (- n phase) K))
                       (words (map (lambda (i) (vector->list v (+ phase (* K i))
                                                             (+ phase (* K (+ i 1)))))
                                   (iota m)))
                       (syms (map block-symbol words))
                       (blocks (delete-duplicates (map cons syms words)))
                       (letters (filter (lambda (s) (>= (count (lambda (t) (eq? s t)) syms) 2))
                                        (map car blocks)))
                       (b (length letters))
                       (rare? (< b (length blocks))))
                  (and (<= 2 b max-nested-alphabet)
                       (>= m (* 4 nested-probe))
                       (list (list->vector syms) letters
                             (+ (log2 max-lift) (log2 K) (gamma-bits b)
                                (* b K (log2 alpha))
                                (* (- n (* K m)) (log2 alpha)))
                             (lambda (ex)       ; 1 bit: may an exception be a rare block?
                               (+ 1 (sum (map (lambda (x)
                                                (if rare?
                                                    (+ (log2 b) (if (memq (cdr x) letters) 0
                                                                    (* K (log2 alpha))))
                                                    (log2 (max 1 (- b 1)))))
                                              ex))))
                             (list K phase (vector->list v 0 phase)
                                   (vector->list v (+ phase (* K m)) n) m blocks)))))
              (iota K)))
           (iota (- max-lift 1) 2)))))

;; The stream a nested node describes, rebuilt as a decoder would. fit =
;; (sigma seed offset exceptions lift slips).
(define (nested-slips fit) (if (> (length fit) 5) (list-ref fit 5) '()))

(define (nested-max-offset fit)
  (fold max (caddr fit) (map cdr (nested-slips fit))))

(define (nested-decode fit n)
  (let* ((lift (list-ref fit 4))
         (m (if lift (list-ref lift 4) n))
         (f (substitution-prefix (car fit) (cadr fit) (+ (nested-max-offset fit) m)))
         (y (make-vector m)))
    (let fill ((i 0) (k (caddr fit)) (slips (nested-slips fit)))
      (if (< i m)
          (let ((k (if (and (pair? slips) (= (caar slips) i)) (cdar slips) k)))
            (vector-set! y i (vector-ref f (+ k i)))
            (fill (+ i 1) k (if (and (pair? slips) (= (caar slips) i)) (cdr slips) slips)))))
    (for-each (lambda (x) (vector-set! y (car x) (cdr x))) (cadddr fit))
    (if lift
        (append (caddr lift)
                (append-map (lambda (s) (cdr (assq s (list-ref lift 5)))) (vector->list y))
                (cadddr lift))
        (vector->list y))))

;; The nested-slip-fits cheapest fits, and the cheapest of each reading,
;; refined with slips where they pay. A rule that only slips fit can rank
;; far down before it is refined, but it is usually its reading's best.
;; A fit here is (bits sigma seed offset exceptions lift slips reading).
(define (slipped-fits fits)
  (filter-map
   (lambda (fit)
     (let* ((reading (list-ref fit 7))
            (y (car reading))
            (sigma (cadr fit))
            (r (slip-fit sigma (caddr fit) y (cadddr fit) (cadddr reading)
                         (+ (caddr reading)
                            (substitution-bits sigma (max 2 (length (cadr reading))))))))
       (and r (list (car r) sigma (caddr fit) (cadr r) (caddr r) (list-ref fit 5)
                    (cadddr r) reading))))
   (let* ((ranked (sort-by car < fits))
          (per-reading (filter-map (lambda (reading)
                                     (find (lambda (f) (eq? (list-ref f 7) reading)) ranked))
                                   (delete-duplicates (map (lambda (f) (list-ref f 7)) ranked)))))
     (delete-duplicates (append (take ranked (min nested-slip-fits (length ranked)))
                                per-reading)))))

;; The innovation step for this class: a leaf node with no causal states
;; and C_mu reported as unbounded (#f), or #f if no substitution fits any
;; reading. The setting keeps (sigma seed offset exceptions lift) where a
;; register class keeps its peak.
(define (make-nested-node node settings gate)
  (let* ((stream (node-stream node))
         (alpha-size (alphabet-size stream)))
    (and (<= alpha-size max-nested-alphabet)
         (let ((fits
                (append-map
                 (lambda (reading)
                   (let ((y (car reading)) (letters (cadr reading)))
                     (filter-map
                      (lambda (sigma)
                        (let ((fit (substitution-fit sigma y (max 2 (length letters))
                                                     (cadddr reading))))
                          (and fit (list (+ (caddr reading) (car fit))
                                         sigma (cadr fit) (caddr fit) (cadddr fit)
                                         (list-ref reading 4) '() reading))))
                      (rank-candidates
                       (if (list-ref reading 4)
                           ;; rare blocks become one stand-in; images are uniform
                           (let ((y* (vector-map (lambda (s) (if (memq s letters) s '*)) y)))
                             (append-map (lambda (len) (substitution-candidates y* letters (list len)))
                                         (iota (- max-image-len 1) 2)))
                           (substitution-candidates y letters (iota max-image-len 1)))
                       y))))
                 (nested-readings stream))))
           (and (pair? fits)
                (let* ((best (argmin car (append fits (slipped-fits fits))))
                       (fit (take (cdr best) 6))
                       (sigma (car fit))
                       (seed (cadr fit))
                       (offset (caddr fit))
                       (ex (cadddr fit))
                       (lift (list-ref fit 4))
                       (m (if lift (list-ref lift 4) (length stream)))
                       (l-model (+ (dictionary-bits stream (node-dict node)) (car best)))
                       (note (string-append
                              (if lift
                                  (string-append "read as aligned blocks of "
                                                 (number->string (car lift)) " from phase "
                                                 (number->string (cadr lift)) "; ")
                                  "")
                              "substitution " (substitution->string sigma)
                              "; fixed point from " (symbol->string seed)
                              ", read from offset " (number->string offset)
                              (let ((slips (nested-slips fit)))
                                (if (null? slips)
                                    ""
                                    (string-append
                                     ", slipping at"
                                     (let walk ((prev offset) (sl slips) (acc ""))
                                       (if (null? sl)
                                           acc
                                           (walk (cdar sl) (cdr sl)
                                                 (string-append
                                                  acc " " (number->string (caar sl)) " ("
                                                  (if (> (cdar sl) prev) "+" "")
                                                  (number->string (- (cdar sl) prev)) ")")))))))
                              " with " (number->string (length ex)) " exception"
                              (if (= (length ex) 1) "" "s")
                              (cond ((null? ex) "")
                                    ((> (length ex) 12) " (scattered)")
                                    (else
                                     (string-append " (at "
                                                    (fold (lambda (x acc)
                                                            (string-append acc (if (string=? acc "") "" " ")
                                                                           (number->string (car x))))
                                                          "" ex)
                                                    ")")))
                              "; one rule for "
                              (number->string (substitution-depth sigma seed
                                                                  (+ (nested-max-offset fit) m)))
                              " levels (the stream is its own image)")))
                  (list (add-choice-bits (list l-model #f 0 l-model 0)
                                         (choice-bits settings gate))
                        stream (node-dict node) '() '()
                        (list 0 (setting-test (node-setting node))
                              "nested machine: a substitution and its fixed point"
                              'nested note fit)
                        '())))))))

(define (node-class node)
  (let ((st (node-setting node))) (if (> (length st) 3) (cadddr st) 'order-L)))
(define (node-class-note node)
  (let ((st (node-setting node))) (and (> (length st) 4) (list-ref st 4))))
(define (tracked-node? node) (eq? (node-class node) 'tracked))
(define (register-peak node) (list-ref (node-setting node) 5))
(define (node-substitution node) (list-ref (node-setting node) 5))
(define (leaf-node? node) (not (eq? (node-class node) 'order-L)))
(define (node-context-subs node)
  (let ((st (node-setting node)))
    (if (and (memq (node-class node) '(tracked counter stack)) (> (length st) 6))
        (list-ref st 6)
        '())))

;; The node's code reproduces `stream`: its top-level stream expands to
;; it; a nested machine decodes to its stream; and every context stream
;; coded by a search of its own is reproduced by that search's best node,
;; read back from runs.
(define (node-lossless? node stream)
  (and (equal? (expand-stream (node-stream node) (node-dict node)) stream)
       (or (not (eq? (node-class node) 'nested))
           (equal? (nested-decode (node-substitution node) (length (node-stream node)))
                   (node-stream node)))
       (every (lambda (sub)            ; (context symbols best kinds run)
                (let ((tokens (cadr (run-reading (cadr sub)))))
                  (and (node-lossless? (caddr sub) tokens)
                       (equal? (runs->stream (list-ref sub 4) tokens (cadddr sub))
                               (cadr sub)))))
              (node-context-subs node))))

;; Children of a node: under a strict gate only those that lower MDL; under
;; a divergence gate none unless the node's level diverges, and then also
;; one machine of each richer class (a new model class instead of a macro).
(define (expand-node node settings top-k max-cycle-len gate)
  (let* ((stream (node-stream node))
         (machine (node-machine node))
         (L (node-L node))
         (macro (fresh-macro-name (node-dict node)))
         (innovate? (and (not (leaf-node? node))
                         (or (not (eq? gate 'divergence))
                             (eq? (car (node-divergence node)) 'diverging))))
         (class-children
          (if (and innovate? (eq? gate 'divergence))
              (map (lambda (child)
                     (and child
                          (with-trail child
                                      (append (node-trail node)
                                              (list (cons node
                                                          (list 'class
                                                                (setting-label (node-setting child))
                                                                (- (node-mdl child)
                                                                   (node-mdl node)))))))))
                   (list (make-tracked-node node settings gate)
                         (make-counter-node node settings gate)
                         (make-stack-node node settings gate)
                         (make-nested-node node settings gate)))
              '())))
    (filter
     (lambda (child) (and child (or (not (eq? gate 'strict))
                                    (< (node-mdl child) (node-mdl node)))))
     (append class-children
      (map (lambda (c)               ; c = (macro anchor word count)
            (let* ((macro (car c))
                   (anchor (cadr c))
                   (word (caddr c))
                   (s2 (rewrite-anchored stream machine L macro anchor word)))
              (and (memq macro s2)
                   (let* ((child (make-node s2 (cons (cons macro word) (node-dict node)) '()
                                            settings gate))
                          (step (list macro anchor word (cadddr c)
                                      (- (node-mdl child) (node-mdl node)))))
                     (with-trail child (append (node-trail node) (list (cons node step))))))))
          (if innovate?
              (append (library-candidates stream machine L (node-dict node))
                      (map (lambda (c) (list macro (caar c) (cdar c) (cdr c)))
                           (let ((cands (find-cycle-candidates stream machine L max-cycle-len)))
                             (take cands (min top-k (length cands))))))
              '()))))))

(define (display-cycle anchor word)
  (show word "@" anchor))

;; The search itself. `history-len` and `test` may be single values or
;; lists (see above). Returns (root best nodes-searched).
;;
;; The tests ask for several searches twice (a level-by-level report, then
;; a row of Test 6e). A search is a function of its arguments and of three
;; globals, so its result is cached on all of them, the stream by identity,
;; together with the work it spent, which a cache hit adds to work-done
;; again (Test 8 measures it).
(define search-cache (make-hash-table eq?))   ; stream -> ((key result . work) ...)

(define (search-hierarchy stream max-levels settings top-k beam-width max-cycle-len gate)
  (let* ((key (list max-levels settings top-k beam-width max-cycle-len gate
                    max-register-edges current-library template-code? class-depth
                    max-class-depth))
         (hits (hash-table-ref/default search-cache stream '()))
         (hit (assoc key hits)))
    (if hit
        (begin (set! work-done (+ work-done (cddr hit)))
               (cadr hit))
        (let* ((w0 work-done)
               (result (search-hierarchy/uncached stream max-levels settings top-k
                                                  beam-width max-cycle-len gate)))
          (hash-table-set! search-cache stream
                           (cons (cons key (cons result (- work-done w0))) hits))
          result))))

(define (search-hierarchy/uncached stream max-levels settings top-k beam-width max-cycle-len gate)
  (let ((root (make-node stream '() '() settings gate))
        (searched 0))
    (let search ((frontier (list root)) (best root) (depth 0))
      (if (or (null? frontier) (>= depth max-levels))
          (list root best searched)
          (let ((children
                 (sort-by node-mdl <
                          (apply append
                                 (map (lambda (n) (expand-node n settings top-k
                                                               max-cycle-len gate))
                                      frontier)))))
            (set! searched (+ searched (length children)))
            (search (take children (min beam-width (length children)))
                    (if (and (pair? children) (< (node-mdl (car children)) (node-mdl best)))
                        (car children)
                        best)
                    (+ depth 1)))))))

;; The nodes on a search result's best path, root first.
(define (path-nodes best) (append (map car (node-trail best)) (list best)))

;; Runs the search, then replays the best path level by level.
;; Returns the number of macro levels on the best path.
(define (renormalize-hierarchy/beam title stream max-levels history-len test
                                    top-k beam-width max-cycle-len gate)
  (experiment-banner title)
  (let* ((settings (settings-grid history-len test))
         (tuned? (> (length settings) 1))
         (result (search-hierarchy stream max-levels settings top-k beam-width
                                   max-cycle-len gate))
         (root (car result))
         (best (cadr result))
         (searched (caddr result)))
    (let replay ((trail (node-trail best)) (lvl 0))
      (if (pair? trail)
          (let ((step (cdar trail)))
            (print-node-report lvl (caar trail) tuned? gate)
            (if (eq? (car step) 'class)
                (show-line ">> NEW MODEL CLASS: " (cadr step) "  Delta = "
                           (round2 (caddr step)) " bits")
                (begin
                  (show ">> MINT " (car step) " := ")
                  (display-cycle (cadr step) (caddr step))
                  (show-line "  (" (cadddr step) " occurrences)  Delta = "
                             (round2 (car (cddddr step))) " bits")))
            (newline)
            (replay (cdr trail) (+ lvl 1)))
          (begin
            (print-node-report lvl best tuned? gate)
            (show-line ">> "
                       (cond ((= max-levels 0) "renormalization disabled (max-levels 0).")
                             ((and (= lvl 0) (eq? gate 'divergence)
                                   (eq? (car (node-divergence root)) 'converged))
                              "[DIVERGENCE GATE: NO INNOVATION] this level converges; memory suffices.")
                             ((and (= lvl 0) (eq? gate 'divergence)
                                   (eq? (car (node-divergence root)) 'too-short))
                              "[DIVERGENCE GATE: NO INNOVATION] too little data to test for divergence.")
                             ((and (= lvl 0) (eq? gate 'divergence))
                              "[DIVERGENCE GATE: STUCK] the level diverges, but no new alphabet, tracked finite-state machine, counter, stack or nested machine lowers MDL; it needs a richer class still (README 6, step 3).")
                             ((= lvl 0)
                              "[MDL GATE: REJECTED] no path lowers total MDL; alphabet unchanged.")
                             (else
                              "[MDL GATE: ACCEPTED] this path has the lowest total MDL found.")))
            (show-line "   Total MDL: " (round2 (node-mdl root)) " -> "
                       (round2 (node-mdl best)) " bits")
            (show-line "   Search: " searched " nodes, "
                       (case gate
                         ((strict) "strict gate")
                         ((lookahead) "lookahead")
                         (else "lookahead, divergence-triggered"))
                       ", beam width " beam-width ", top-k " top-k
                       (if tuned? (string-append ", " (number->string (length settings))
                                                 " inference settings per node")
                           ""))
            (print-final-dictionary (node-dict best))
            (show-line "Lossless check (expand final stream == input): "
                       (if (node-lossless? best stream) "passed" "FAILED"))
            (newline)
            lvl)))))

;; Greedy renormalization: one macro per level, the most frequent cycle.
(define (renormalize-hierarchy title stream max-levels history-len test)
  (renormalize-hierarchy/beam title stream max-levels history-len test 1 1 6 'strict))

;; --- PERSISTENT HIERARCHY (README 6, step 4) ---
;;
;; The stream arrives in segments, and the hierarchy is rebuilt on each one
;; by the same lookahead search, with the library of macros learned so far
;; offered as extra candidates: re-using one costs 1 + log2 |library| bits
;; instead of its spelling, so known structure is cheaper the second time.
;; After each segment:
;;   1. every library macro's value decays by `decay`;
;;   2. each macro on the best path is credited with its own marginal
;;      saving, counted before its dictionary cost: the MDL of the best
;;      node with that macro alone inlined (in the stream and in the other
;;      macros' words), less the best node's MDL, plus the dictionary bits
;;      the macro's entry takes (macro-credits). A macro that others are
;;      spelled with is credited with its uses inside their words too;
;;   3. new macros join the library, valued at their credit;
;;   4. a macro whose value has fallen below its spelling cost (what it
;;      would take to learn it again) is RETIRED, unless a live macro is
;;      spelled with it. A macro is never retired on the segment it joined.
;; Every rule uses only quantities a decoder can recompute from earlier
;; segments, so the per-segment code lengths add up to a code for the whole
;; stream. The depth of the hierarchy is chosen afresh on each segment, so
;; it grows and sheds levels as the stream changes.
(define (with-library entries next thunk)
  (let ((saved-entries current-library)
        (saved-next library-next-index))
    (set! current-library entries)
    (set! library-next-index next)
    (let ((result (thunk)))
      (set! current-library saved-entries)
      (set! library-next-index saved-next)
      result)))

(define (macro-index m)                ; k for Mk, else #f
  (let ((str (symbol->string m)))
    (and (> (string-length str) 1) (char=? (string-ref str 0) #\M)
         (string->number (substring str 1 (string-length str))))))

(define (spelled-with? m entries)
  (find (lambda (e) (memq m (cadr e))) entries))

;; Retires library entries (macro word value spelling) that no longer pay,
;; returning (kept . retired). `fresh` lists the macros that joined just now.
(define (retire-entries library fresh)
  (let loop ((lib library) (retired '()))
    (let ((victim (find (lambda (e)
                                (and (< (caddr e) (cadddr e))
                                     (not (memq (car e) fresh))
                                     (not (spelled-with? (car e)
                                                         (filter (lambda (x) (not (eq? x e)))
                                                                      lib)))))
                              lib)))
      (if victim
          (loop (filter (lambda (x) (not (eq? x victim))) lib) (cons victim retired))
          (cons lib (reverse retired))))))

;; `decay` may be a list. The decay is then handled ONLINE, by a Bayesian
;; mixture: one library is kept per decay value, each updated by every
;; segment, and each segment is coded with the mixture of their codes,
;; weighted by 2^-(each decay's code length on the earlier segments), from
;; a uniform prior. A decoder rebuilds every library from the segments it
;; has decoded, so it can follow, and no choice is ever named. The total is
;; -log2 of the average of 2^-total over the decays: at most log2(number of
;; values) bits above the best decay in hindsight, and less when several
;; decays are about as good. For comparison, the batch choice (the best
;; decay in hindsight plus log2(number of values) bits to name it) is
;; printed too. The detailed table is the run of the decay with the most
;; weight at the end. Returns the per-segment mixture costs.
(define (log2-sum-exp2 xs)             ; log2 of the sum of 2^x, computed stably
  (let ((m (apply max xs)))
    (+ m (log2 (sum (map (lambda (x) (expt 2.0 (- x m))) xs))))))

;; Per segment, (cost favourite-index) of the mixture over runs, one run
;; (a list of per-segment costs) per decay.
(define (decay-mixture runs)
  (let* ((k (length (car runs)))
         (n (length runs))
         (prior (- (log2 n))))
    (let loop ((t 0) (past (map (lambda (r) 0.0) runs)) (acc '()))
      (if (= t k)
          (reverse acc)
          (let* ((w (map (lambda (c) (- prior c)) past))       ; log2 weights
                 (z (log2-sum-exp2 w))
                 (now (map (lambda (run) (list-ref run t)) runs))
                 (cost (- z (log2-sum-exp2 (map - w now))))
                 (fav (cdr (argmax car (map cons w (iota n))))))   ; ties: earlier
            (loop (+ t 1) (map + past now) (cons (list cost fav) acc)))))))

(define (online-hierarchy title segments history-len test decay)
  (experiment-banner title)
  (if (pair? decay)
      (let* ((runs (map (lambda (d) (online-run segments history-len test d #f)) decay))
             (k (length segments))
             (n (length decay))
             (mixture (decay-mixture runs))
             (totals (map sum runs))
             (batch (argmin car (map cons totals decay)))
             (final (cdr (argmin car (map cons totals (iota n))))))
        (show-line "  Library decay handled online by a Bayesian mixture, bits per segment:")
        (show-line "  " (pad "seg" 6)
                   (fold (lambda (d acc) (string-append acc (pad (number->string d) 9)))
                              "" decay)
                   (pad "favourite" 11) "mixture")
        (for-each (lambda (t m)
                    (show-line "  " (pad (+ t 1) 6)
                               (fold (lambda (run acc)
                                            (string-append
                                             acc (pad (number->string (round2 (list-ref run t)))
                                                      9)))
                                          "" runs)
                               (pad (list-ref decay (cadr m)) 11) (round2 (car m))))
                  (iota k) mixture)
        (show-line "  " (pad "total" 6)
                   (fold (lambda (tot acc)
                                (string-append acc (pad (number->string (round2 tot)) 9)))
                              "" totals)
                   (pad "" 11) (round2 (sum (map car mixture))))
        (show-line "  Online mixture: " (round2 (sum (map car mixture)))
                   " bits, no choice to name. Batch: decay " (cdr batch) " in hindsight, "
                   (round2 (car batch)) " + log2 " n " = "
                   (round2 (+ (car batch) (log2 n))) " bits.")
        (show-line "  Detailed run of the decay with the most weight at the end, "
                   (list-ref decay final) ":")
        (online-run segments history-len test (list-ref decay final) #t)
        (map car mixture))
      (online-run segments history-len test decay #t)))

;; Leave-one-out credit of every macro of `best`'s dictionary: ((macro .
;; credit) ...). The credits need not add up to the path's saving: two
;; macros that do one job between them each get credit for all of it, and
;; a macro the search kept only on the way to a better one gets about none.
(define (macro-credits best settings gate)
  (let* ((stream (node-stream best))
         (dict (node-dict best))
         (bits (dictionary-bits stream dict)))
    (map (lambda (e)
           (let* ((m (car e))
                  (word (cdr e))
                  (stream2 (inline-macro stream m word))
                  (dict2 (map (lambda (x) (cons (car x) (inline-macro (cdr x) m word)))
                              (filter (lambda (x) (not (eq? (car x) m))) dict)))
                  (without (make-node stream2 dict2 '() settings gate)))
             (cons m (+ (- (node-mdl without) (node-mdl best))
                        (- bits (dictionary-bits stream2 dict2))))))
         dict)))

(define (online-run segments history-len test decay print?)
  (let ((settings (settings-grid history-len test)))
    (define (say . items) (if print? (apply show items)))
    (define (say-line . items) (if print? (apply show-line items)))
    (define (search seg library next)
      (with-library library next
                    (lambda () (search-hierarchy seg 8 settings 6 4 6 'lookahead))))
    (say-line "  " (pad "seg" 5) (pad "regime" 9) (pad "fresh" 9) (pad "library" 9)
               (pad "levels" 8) (pad "macros (= re-used, + new)" 28) "library after")
    (let loop ((segs segments) (i 1) (library '()) (next 0)
               (fresh-total 0.0) (lib-total 0.0) (lossless? #t) (costs '()))
      (if (null? segs)
          (begin
            (say-line "  Total over " (- i 1) " segments: fresh " (round2 fresh-total)
                       " bits, with library " (round2 lib-total) " bits (saves "
                       (round2 (- fresh-total lib-total)) ")")
            (say-line "  Final library:")
            (for-each (lambda (e)
                        (say-line "    " (car e) " := " (cadr e) "  value " (round2 (caddr e))
                                   " bits, spelling " (round2 (cadddr e)) " bits"))
                      library)
            (say-line "Lossless check (every segment): " (if lossless? "passed" "FAILED"))
            (say-line)
            (reverse costs))
          (let* ((name (caar segs))
                 (seg (cdar segs))
                 (fresh (cadr (search seg '() 0)))
                 (result (search seg library next))
                 (root (car result))
                 (best (cadr result))
                 (path (path-nodes best))
                 (steps (map cdr (node-trail best)))
                 (dict (node-dict best))
                 (reused (filter (lambda (e) (assq (car e) library)) dict))
                 (new (filter (lambda (e) (not (assq (car e) library))) dict))
                 (credits (with-library library next
                                        (lambda () (macro-credits best settings 'lookahead))))
                 (credit (lambda (m) (cdr (assq m credits))))
                 (new-entries
                  (apply append
                         (map (lambda (step child)
                                (if (assq (car step) new)
                                    (list (list (car step) (caddr step) (credit (car step))
                                                (spelling-bits (cons (car step) (caddr step))
                                                               (alphabet-size (node-stream child))
                                                               (length (node-dict child)))))
                                    '()))
                              steps (cdr path))))
                 (updated (append
                           (map (lambda (e)
                                  (list (car e) (cadr e)
                                        (+ (* decay (caddr e))
                                           (if (assq (car e) dict) (credit (car e)) 0.0))
                                        (cadddr e)))
                                library)
                           new-entries))
                 (kept+retired (retire-entries updated (map car new-entries)))
                 (library2 (car kept+retired)))
            (say-line "  " (pad i 5) (pad name 9) (pad (round2 (node-mdl fresh)) 9)
                       (pad (round2 (node-mdl best)) 9) (pad (length steps) 8)
                       (pad (fold (lambda (step acc)
                                         (string-append acc (if (assq (car step) library) "=" "+")
                                                        (symbol->string (car step)) " "))
                                       "" steps)
                            28)
                       (fold (lambda (e acc) (string-append acc (symbol->string (car e)) " "))
                                  "" library2))
            (for-each (lambda (e)
                        (say-line "        RETIRE " (car e) " := " (cadr e) ": value "
                                   (round2 (caddr e)) " bits < spelling "
                                   (round2 (cadddr e)) " bits"))
                       (cdr kept+retired))
            (loop (cdr segs) (+ i 1) library2
                  (fold (lambda (e n) (max n (+ 1 (macro-index (car e))))) next new-entries)
                  (+ fresh-total (node-mdl fresh)) (+ lib-total (node-mdl best))
                  (and lossless? (equal? (expand-stream (node-stream best) dict) seg))
                  (cons (node-mdl best) costs)))))))

;; --- SEGMENT BOUNDARIES (README 6, step 4) ---
;;
;; Where does the stream change regime? Cutting it is itself a description:
;; each segment is coded on its own, by an adaptive Krichevsky-Trofimov code
;; of order L = 0, 1 or 2 (log2 3 bits to say which), its counts starting
;; from zero, and the segment's length takes an Elias gamma code. A cut
;; pays when the statistics on either side differ enough that coding them
;; apart saves more than the cut costs. Dynamic programming finds the
;; cheapest set of cuts exactly. Two adjacent segments of one regime are
;; one segment to this code, which is right: no cut is needed between
;; them. The code is a cheap stand-in for the hierarchy's own; the
;; hierarchy is then searched on the segments it finds.
(define max-segment-order 2)

;; costs[j] = KT code length of v[i..j) for every j > i, for one order L.
(define (kt-costs v i L alpha)
  (let* ((n (vector-length v))
         (counts (make-vector (expt alpha (+ L 1)) 0))
         (totals (make-vector (expt alpha L) 0))
         (out (make-vector (+ n 1) 0.0)))
    (let loop ((j i) (bits 0.0))
      (vector-set! out j bits)
      (if (= j n)
          out
          (let ((row (and (>= (- j i) L)  ; the first L symbols have no context
                          (let c ((t (- j L)) (acc 0))
                            (if (= t j) acc (c (+ t 1) (+ (* acc alpha) (vector-ref v t))))))))
            (if row
                (let* ((cell (+ (* row alpha) (vector-ref v j)))
                       (c (vector-ref counts cell))
                       (tot (vector-ref totals row)))
                  (vector-set! counts cell (+ c 1))
                  (vector-set! totals row (+ tot 1))
                  (loop (+ j 1) (- bits (log2 (/ (+ c 0.5) (+ tot (* 0.5 alpha)))))))
                ;; too early for a full context: the symbol is coded uniformly
                (loop (+ j 1) (+ bits (log2 alpha)))))))))

;; The cheapest segmentation of stream: (cost . lengths).
(define (segment-stream stream)
  (let* ((symbols (delete-duplicates stream))
         (alpha (length symbols))
         (v (list->vector (map (lambda (s) (- (length symbols) (length (memq s symbols))))
                               stream)))
         (n (vector-length v))
         (best (make-vector (+ n 1) #f))      ; best[j] = (cost . start)
         (order-bits (log2 (+ max-segment-order 1))))
    (vector-set! best 0 (cons 0.0 #f))
    (do ((i 0 (+ i 1))) ((= i n))
      (let ((tables (map (lambda (L) (kt-costs v i L alpha)) (iota (+ max-segment-order 1))))
            (base (car (vector-ref best i))))
        (do ((j (+ i 1) (+ j 1))) ((> j n))
          (let ((c (+ base order-bits (gamma-bits (- j i))
                      (fold (lambda (t m) (min m (vector-ref t j))) 1e300 tables))))
            (if (or (not (vector-ref best j)) (< c (car (vector-ref best j))))
                (vector-set! best j (cons c i)))))))
    (let back ((j n) (lengths '()))
      (if (= j 0)
          (cons (car (vector-ref best n)) lengths)
          (let ((i (cdr (vector-ref best j))))
            (back i (cons (- j i) lengths)))))))

(define (split-at-lengths stream lengths)
  (let loop ((s stream) (ls lengths) (acc '()))
    (if (null? ls)
        (reverse acc)
        (loop (drop s (car ls)) (cdr ls) (cons (take s (car ls)) acc)))))

;; --- SELF-TUNED SEARCH (README 6, step 5) ---
;;
;; How hard to search is itself chosen by description length. Compute is
;; counted as WORK: the symbols scanned by inference, summed over every
;; machine inferred (stream length x settings tried, per node). It is a
;; deterministic stand-in for time, so the output stays reproducible. A
;; search's cost is Levin's Kt = total MDL + log2(work): doubling the
;; compute must buy at least one bit of compression.
;;
;; The search is best-first over MOVES, generated lazily. Every node has a
;; ranked list of moves of each kind:
;;   cycle     mint a macro for one of its cycles (library macros first,
;;             then cycles by count, of any length);
;;   refactor  (with refactor? set) one inline, factor or mint move on its
;;             dictionary (see REFACTORING below).
;; The k-th move of a list is tried at priority parent MDL + log2 k, as if
;; naming it cost log2 k bits (Levin's weighting of programs by length),
;; and a child, once made, opens its own lists at its own MDL. So there is
;; no top-k, beam width or maximum word length: a long list is simply
;; explored more slowly. Refactoring moves are ordinary children, so they
;; are searched non-greedily, interleaved with new macros. A node whose
;; stream and dictionary (up to names) were seen before is not inferred
;; again. Cycle moves stop after max-levels macro levels.
;;
;; The budget is set as in Levin search, by doubling, starting from the
;; root's own inference. The search is deterministic, so a search with
;; budget 2B is the search with budget B continued: one search runs, and Kt
;; is checked each time its work passes the next doubling. There is no
;; fixed patience: the search keeps going while the bits lost to waiting
;; (Kt now minus the best Kt so far) are fewer than the largest Kt gain
;; it has seen at a checkpoint (at least 1 bit). A search that has seen a
;; payoff of G bits will bet up to G bits of compute on another; one that
;; has seen none stops after about one wasted doubling. It also stops when
;; no move is left, or at levin-cap root inferences, a limit on compute
;; rather than a model constant. The best node at the checkpoint with the
;; lowest Kt wins. Spent = the work done when it stopped.
(define work-done 0)
(define levin-cap 256)               ; a compute limit, in root inferences

(define (kt-bits node work) (+ (node-mdl node) (log2 (max 1 work))))

(define (better-node a b) (if (< (node-mdl b) (node-mdl a)) b a))

;; A node's identity up to macro names, for one input: how the top level
;; segments the input (the expansion length of each top-level symbol), and
;; the expansion of every symbol of every dictionary word (as a set). The
;; key starts with cheap counts, so most comparisons stop there.
(define (node-key stream dict)
  (let ((table (map (lambda (e) (cons (car e) (expand-stream (list (car e)) dict))) dict)))
    (define (ex sym) (let ((x (assq sym table))) (if x (cdr x) (list sym))))
    (list (length stream) (length dict)
          (map (lambda (sym) (length (ex sym))) stream)
          (map (lambda (e) (map ex (cdr e))) dict))))

(define (step-names step)            ; the macro names a trail step uses
  (cond ((eq? (car step) 'class) '())
        ((eq? (car step) 'refactor)
         (append-map (lambda (m) (filter symbol? (cdr m))) (cadr step)))
        (else (list (car step)))))

(define (mint-levels node)
  (length (filter (lambda (t) (not (memq (cadr t) '(class refactor)))) (node-trail node))))

;; A name no ancestor on this branch has used.
(define (branch-name node)
  (macro-name
   (fold (lambda (m n) (if (and (symbol? m) (macro-index m)) (max n (+ 1 (macro-index m))) n))
              library-next-index
              (append (map car (node-dict node))
                      (append-map (lambda (t) (step-names (cdr t))) (node-trail node))))))

;; Moves are thunks returning #f or (key stream dictionary make-step),
;; where (make-step child) is the trail step.
(define (cycle-moves node)
  (let* ((stream (node-stream node))
         (machine (node-machine node))
         (L (node-L node))
         (dict (node-dict node))
         (macro (branch-name node)))
    (map (lambda (c)                 ; c = (macro anchor word count)
           (lambda ()
             (let ((s2 (rewrite-anchored stream machine L (car c) (cadr c) (caddr c))))
               (and (memq (car c) s2)
                    (let ((d2 (cons (cons (car c) (caddr c)) dict)))
                      (list (node-key s2 d2) s2 d2
                            (lambda (child)
                              (list (car c) (cadr c) (caddr c) (cadddr c)
                                    (- (node-mdl child) (node-mdl node))))))))))
         (append (library-candidates stream machine L dict)
                 (map (lambda (c) (list macro (caar c) (cdar c) (cdr c)))
                      (find-cycle-candidates stream machine L (length stream)))))))

(define (refactor-moves node)
  (map (lambda (r)
         (lambda ()
           (let ((sd ((cdr r))))
             (list (node-key (car sd) (cadr sd)) (car sd) (cadr sd)
                   (lambda (child)
                     (list 'refactor (list (car r)) (- (node-mdl child) (node-mdl node))))))))
       (refactorings (node-stream node) (node-dict node) (branch-name node))))

;; A leftist heap: () or (rank element left right), smallest element on
;; top under `less?`. Insert, merge and pop take O(log n).
(define (heap-rank h) (if (null? h) 0 (car h)))
(define (heap-merge a b less?)
  (cond ((null? a) b)
        ((null? b) a)
        ((less? (cadr b) (cadr a)) (heap-merge b a less?))
        (else (let ((merged (heap-merge (cadddr a) b less?))
                    (left (caddr a)))
                (if (>= (heap-rank left) (heap-rank merged))
                    (list (+ 1 (heap-rank merged)) (cadr a) left merged)
                    (list (+ 1 (heap-rank left)) (cadr a) merged left))))))
(define (heap-insert h x less?) (heap-merge (list 1 x '() '()) h less?))
(define (heap-min h) (cadr h))
(define (heap-pop h less?) (heap-merge (caddr h) (cadddr h) less?))

;; The seen set. A key has been seen if some stored key with the same
;; lengths and top-level segmentation has dictionary expansions that are
;; all among its own. Stored keys are hashed by the segmentation, then by
;; an order-independent hash of their DISTINCT expansions: when the stored
;; expansions have no repeats and are all among the new key's (as many of
;; them), the two sets are equal, so only one bucket can hold a match.
;; Stored keys with repeated expansions are kept apart and always checked.
;; Per segmentation: (hash-alist . keys-with-repeats).
(define (make-seen) (make-list-table))

(define (expansion-set-hash exps)
  (fold (lambda (x h) (modulo (+ h (deep-hash x)) 4194301)) 0 exps))

(define (seen? seen key)
  (let ((slot (hash-table-ref/default seen (list (car key) (cadr key) (caddr key)) #f))
        (mine (cadddr key)))
    (define (within? exps) (every (lambda (x) (member x mine)) exps))
    (and slot
         (or (let ((bucket (assv (expansion-set-hash (delete-duplicates mine)) (car slot))))
               (and bucket (find within? (cdr bucket)) #t))
             (and (find within? (cdr slot)) #t)))))

(define (mark-seen! seen key)
  (let* ((k (list (car key) (cadr key) (caddr key)))
         (slot (or (hash-table-ref/default seen k #f)
                   (let ((new (cons '() '()))) (hash-table-set! seen k new) new)))
         (exps (cadddr key))
         (distinct (delete-duplicates exps)))
    (if (< (length distinct) (length exps))
        (set-cdr! slot (cons exps (cdr slot)))
        (let* ((h (expansion-set-hash distinct))
               (bucket (assv h (car slot))))
          (if bucket
              (set-cdr! bucket (cons exps (cdr bucket)))
              (set-car! slot (cons (list h exps) (car slot))))))))

;; Returns (best work-at-choice spent checkpoints). Frontier items are
;; (priority order node moves k), ordered by priority, then by `order`
;; (when they were pushed), so ties go to the older item.
(define (levin-search stream max-levels settings gate refactor?)
  (let* ((start work-done)
         (root (make-node stream '() '() settings gate))
         (unit (- work-done start))
         (seen (make-seen))
         (pushed 0))
    (define (work) (- work-done start))
    (define (earlier? x y)
      (or (< (car x) (car y)) (and (= (car x) (car y)) (< (cadr x) (cadr y)))))
    (define (item priority node moves k)
      (set! pushed (+ pushed 1))
      (list priority pushed node moves k))
    (define (push items frontier)
      (fold (lambda (x h) (heap-insert h x earlier?)) frontier items))
    (define (open node)              ; the move list is a thunk until first popped
      (append
       (if (and (< (mint-levels node) max-levels) (not (leaf-node? node)))
           (list (item (node-mdl node) node (lambda () (cycle-moves node)) 1))
           '())
       (if (and refactor? (pair? (node-dict node)) (not (leaf-node? node)))
           (list (item (node-mdl node) node (lambda () (refactor-moves node)) 1))
           '())))
    (define (finish best win win-work checks)
      (if (or (not win) (< (kt-bits best (work)) (kt-bits win win-work)))
          (list best (work) (work) checks)
          (list win win-work (work) checks)))
    (mark-seen! seen (node-key stream '()))
    (let loop ((frontier (push (open root) '())) (best root) (checkpoint (* 2 unit))
               (win #f) (win-work 0) (gain 0.0) (checks 0))
      (cond ((or (null? frontier) (> checkpoint (* levin-cap unit)))
             (finish best win win-work checks))
            ((>= (work) checkpoint)    ; does the best so far pay for the compute?
             (let ((kt-now (kt-bits best (work)))
                   (kt-win (and win (kt-bits win win-work))))
               (cond ((not win)
                      (loop frontier best (* 2 checkpoint) best (work) gain (+ checks 1)))
                     ((< kt-now kt-win)
                      (loop frontier best (* 2 checkpoint) best (work)
                            (max gain (- kt-win kt-now)) (+ checks 1)))
                     ((>= (- kt-now kt-win) (max 1.0 gain))   ; waiting has cost more
                      (finish best win win-work (+ checks 1)))  ; than any payoff seen
                     (else
                      (loop frontier best (* 2 checkpoint) win win-work gain (+ checks 1))))))
            ((procedure? (cadddr (heap-min frontier)))      ; list the moves now
             (let* ((g (heap-min frontier))
                    (moves ((cadddr g)))
                    (rest (heap-pop frontier earlier?)))
               (loop (if (pair? moves)     ; same priority and order: still on top
                         (heap-insert rest (list (car g) (cadr g) (caddr g) moves
                                                 (list-ref g 4))
                                      earlier?)
                         rest)
                     best checkpoint win win-work gain checks)))
            (else
             (let* ((g (heap-min frontier))
                    (node (caddr g))
                    (moves (cadddr g))
                    (k (list-ref g 4))
                    (rest (if (pair? (cdr moves))
                              (push (list (item (+ (node-mdl node) (log2 (+ k 1))) node
                                                (cdr moves) (+ k 1)))
                                    (heap-pop frontier earlier?))
                              (heap-pop frontier earlier?)))
                    (m ((car moves))))
               (if (or (not m) (seen? seen (car m)))
                   (loop rest best checkpoint win win-work gain checks)
                   (let* ((child0 (make-node (cadr m) (caddr m) '() settings gate))
                          (child (with-trail child0
                                             (append (node-trail node)
                                                     (list (cons node ((cadddr m) child0)))))))
                     (mark-seen! seen (car m))
                     (loop (push (open child) rest) (better-node best child)
                           checkpoint win win-work gain checks)))))))))

;; REFACTORING. A search mints macros bottom-up, so an early macro may
;; end up used only inside later ones, and a later macro may spell out a
;; word that an earlier one already names. After the search, the
;; dictionary is refactored greedily, each move kept only if it lowers
;; total MDL (the top level is re-inferred every time):
;;   inline m     replace m by its word everywhere and drop it;
;;   factor e f   rewrite e's word inside f's word as e;
;;   mint m w     name a piece w that repeats inside the dictionary's
;;                words (not already a word), and rewrite it everywhere,
;;                as in Re-Pair grammar compression. Candidates are all
;;                such pieces, of any length, ranked by (count - 1)(length - 1).
;; Both moves leave the expansion unchanged, so the result stays lossless
;; (and acyclic: f cannot already be inside e).
(define (substitute-word lst word macro)
  (let loop ((rem lst) (acc '()))
    (cond ((null? rem) (reverse acc))
          ((prefix? word rem) (loop (drop rem (length word)) (cons macro acc)))
          (else (loop (cdr rem) (cons (car rem) acc))))))

(define (inline-macro lst macro word)
  (append-map (lambda (x) (if (eq? x macro) word (list x))) lst))

(define (sub-word? word lst)
  (and (pair? lst) (or (prefix? word lst) (sub-word? word (cdr lst)))))

;; Pieces repeated across the dictionary's words: ((piece . count) ...).
(define (occurrences piece lst)       ; overlapping occurrences of piece in lst
  (let loop ((l lst) (n 0))
    (if (null? l) n (loop (cdr l) (if (prefix? piece l) (+ n 1) n)))))

;; Pieces of the dictionary's words, counted in the words and in the top
;; level stream (a piece that occurs once in a word and once in the stream
;; is repeated too): ((piece . count) ...).
(define (dictionary-pieces dict max-len stream)
  (let ((table '()))
    (for-each (lambda (e)
                (let loop ((w (cdr e)))
                  (if (pair? w)
                      (begin
                        (do ((k 2 (+ k 1))) ((or (> k max-len) (> k (length w))))
                          (let* ((piece (take w k))
                                 (c (assoc piece table)))
                            (if c
                                (set-cdr! c (+ (cdr c) 1))
                                (set! table (cons (cons piece 1) table)))))
                        (loop (cdr w))))))
              dict)
    (for-each (lambda (pc) (set-cdr! pc (+ (cdr pc) (occurrences (car pc) stream)))) table)
    (sort-by (lambda (pc) (* (- (cdr pc) 1) (- (length (car pc)) 1))) >
             (filter (lambda (pc)
                            (and (>= (cdr pc) 2)
                                 (not (find (lambda (e) (equal? (cdr e) (car pc))) dict))))
                          (reverse table)))))

;; ((move . thunk) ...), where (thunk) gives (stream dictionary) after the
;; move; the rewriting is done only when a move is tried. A mint is named
;; `m`.
(define (refactorings stream dict m)
  (append
   (map (lambda (pc)
          (let ((piece (car pc)))
            (cons (list 'mint m piece)
                  (lambda ()
                    (list (substitute-word stream piece m)
                          (cons (cons m piece)
                                (map (lambda (f) (cons (car f) (substitute-word (cdr f) piece m)))
                                     dict)))))))
        (dictionary-pieces dict (apply max 0 (map (lambda (e) (length (cdr e))) dict)) stream))
   (map (lambda (e)
          (cons (list 'inline (car e))
                (lambda ()
                  (list (inline-macro stream (car e) (cdr e))
                        (map (lambda (f) (cons (car f) (inline-macro (cdr f) (car e) (cdr e))))
                             (filter (lambda (f) (not (eq? f e))) dict))))))
        dict)
   (apply append
          (map (lambda (e)
                 (map (lambda (f)
                        (cons (list 'factor (car e) (car f))
                              (lambda ()
                                (list stream
                                      (map (lambda (g)
                                             (if (eq? g f)
                                                 (cons (car f)
                                                       (substitute-word (cdr f) (cdr e) (car e)))
                                                 g))
                                           dict)))))
                      (filter (lambda (f) (and (< (length (cdr e)) (length (cdr f)))
                                                    (sub-word? (cdr e) (cdr f))))
                                   dict)))
               dict))))

;; Returns (node . steps), steps = ((move delta) ...). Leaf (class) nodes
;; are left alone.
(define (refactor-node node settings gate)
  (if (leaf-node? node)
      (cons node '())
      (let loop ((node node) (steps '())
                 (next (fold (lambda (e n) (max n (+ 1 (macro-index (car e)))))
                                  library-next-index (node-dict node))))
        (let ((cands (map (lambda (r)
                            (let ((sd ((cdr r))))
                              (cons (car r) (make-node (car sd) (cadr sd) (node-trail node)
                                                       settings gate))))
                          (refactorings (node-stream node) (node-dict node)
                                        (macro-name next)))))
          (if (null? cands)
              (cons node (reverse steps))
              (let ((c (argmin (lambda (c) (node-mdl (cdr c))) cands)))
                (if (< (node-mdl (cdr c)) (- (node-mdl node) 1e-9))
                    (loop (cdr c) (cons (list (car c) (- (node-mdl (cdr c)) (node-mdl node)))
                                        steps)
                          (if (eq? (caar c) 'mint) (+ next 1) next))
                    (cons node (reverse steps)))))))))

(define (display-move move)
  (case (car move)
    ((inline) (show "INLINE " (cadr move)))
    ((factor) (show "FACTOR " (cadr move) " out of " (caddr move)))
    (else (show "MINT " (cadr move) " := " (caddr move)))))

;; --- 9. Online Epsilon-Machine: Decay, Split, Merge, Forget (README 5.1) ---
;;
;; The statistics are a history count table whose counts decay by `decay`
;; every tick; the partition is a separate list of (history . state)
;; labels, as in the batch code. Every tick:
;;   1. the surprise -log2 P(x | state) of the new symbol is measured
;;      (smoothed); a jump to >= cp-bits after a calm period is logged as a
;;      change-point;
;;   2. the table decays, then counts the new symbol;
;;   3. symbol counts and whole histories whose mass falls below `floor`
;;      are forgotten; states with no histories left die;
;;   4. the current history is (re)assigned: a new history joins its best
;;      matching state or founds one; a known history that the test says no
;;      longer agrees with the rest of its state is split out;
;;   5. every `merge-every` ticks, states that the test cannot tell apart
;;      are merged.

(define (online-epsilon-machine title stream history-len test decay floor
                                merge-every checkpoints cp-bits)
  (experiment-banner title)
  (let ((test (as-test test))
        (v (list->vector stream))
        (table (make-count-table))   ; context = history, decayed counts
        (labels (make-list-table))   ; history -> state
        (next-id 0)
        (alphabet '())
        (ema 0.0)
        (last-cp -1000))
    (define (log-event tick . items)
      (show "  [t=" tick "] ")
      (apply show-line items))
    (define (fresh-state!)
      (let ((id (symbol-with-index "S" next-id)))
        (set! next-id (+ next-id 1))
        id))
    (define (label-of e) (hash-table-ref/default labels (entry-context e) #f))
    (define (set-label! e st)
      (hash-table-set! labels (entry-context e) st))
    (define (members st)
      (filter (lambda (e) (eq? (label-of e) st)) (table-entries table)))
    (define (others-in st e)
      (filter (lambda (x) (not (eq? x e))) (members st)))
    (define (state-ids)
      (filter (lambda (x) x) (delete-duplicates/last (map label-of (table-entries table)))))
    (define (pooled entries)          ; -> (total . counts)
      (cons (apply + 0.0 (map entry-total entries))
            (sum-counts (map entry-counts entries))))
    (define (score-against e entries) ; e's counts vs. the pooled entries
      (let ((p (pooled entries)))
        (if (<= (car p) 0.0) 2.0 (test (entry-counts e) (entry-total e) (cdr p) (car p)))))
    (define (best-state-for e exclude)
      (best-match (lambda (id) (score-against e (others-in id e)))
                  (filter (lambda (id) (not (eq? id exclude))) (state-ids))))
    (define (snapshot)               ; same record layout as the batch machine
      (map (lambda (id)
             (let ((p (pooled (members id))))
               (list id (counts->probs (cdr p) (car p)) (car p) (cdr p)
                     (map entry-context (members id)))))
           (state-ids)))
    (define (print-snapshot tick)
      (let ((m (snapshot)))
        (show-line "  -- snapshot at t=" tick ": " (length (table-entries table))
                   " live histories, " (length m) " states, C_mu = "
                   (round2 (compute-statistical-complexity m))
                   " bits, h_mu = " (round2 (compute-entropy-rate m)) " bits/sym")
        (print-states m #t)))
    (do ((i history-len (+ i 1))) ((>= i (vector-length v)))
      (let* ((hist (vector->list v (- i history-len) (+ (- i history-len) history-len)))
             (x (vector-ref v i))
             (entry (table-entry table hist)))
        (if (not (memq x alphabet)) (set! alphabet (cons x alphabet)))
        ;; 1. surprise against the current state's prediction
        (if (and entry (label-of entry))
            (let* ((p (pooled (members (label-of entry))))
                   (px (/ (+ (assoc-ref x (cdr p) 0.0) 0.5)
                          (+ (car p) (* 0.5 (length alphabet)))))
                   (s (- (log2 px))))
              (if (and (>= s cp-bits) (< ema 1.0) (> (- i last-cp) 10))
                  (begin (set! last-cp i)
                         (log-event i "CHANGE-POINT: surprise " (round2 s) " bits on "
                                    hist " -> " x)))
              (set! ema (+ (* 0.7 ema) (* 0.3 s)))))
        ;; 2. decay everything, then count the new observation
        (table-scale! table decay)
        (count! table hist x 1.0)
        (set! entry (table-entry table hist))
        ;; 3. forget faint symbol counts and faint histories
        (let ((before (state-ids)))
          (table-prune! table floor)
          (for-each (lambda (h) (if (not (table-entry table h)) (hash-table-delete! labels h)))
                    (hash-table-keys labels))
          (for-each (lambda (id)
                      (if (not (memq id (state-ids)))
                          (log-event i "FORGET: state " id " has no live histories left")))
                    before))
        ;; 4. assign / split the current history
        (let ((st (label-of entry)))
          (if (not st)
              (let ((best (best-state-for entry #f)))
                (if best
                    (set-label! entry best)
                    (let ((id (fresh-state!)))
                      (set-label! entry id)
                      (log-event i "NEW STATE " id " for history " hist))))
              (let ((others (others-in st entry)))
                (if (and (pair? others) (> (score-against entry others) 1.0))
                    (let* ((best (best-state-for entry st))
                           (target (or best (fresh-state!))))
                      (set-label! entry target)
                      (log-event i "SPLIT: history " hist " leaves " st " for "
                                 target (if best "" " (new)")))))))
        ;; 5. periodic merge pass
        (if (= 0 (modulo i merge-every))
            (let merge-loop ((ids (state-ids)))
              (if (and (pair? ids) (pair? (cdr ids)))
                  (let* ((a (car ids))
                         (pa (pooled (members a)))
                         (partner
                          (find (lambda (b)
                                        (let ((pb (pooled (members b))))
                                          (<= (test (cdr pa) (car pa) (cdr pb) (car pb)) 1.0)))
                                      (cdr ids))))
                    (if partner
                        (begin
                          (for-each (lambda (e) (set-label! e a)) (members partner))
                          (log-event i "MERGE: " partner " into " a)
                          (merge-loop (state-ids)))
                        (merge-loop (cdr ids)))))))
        (if (memv i checkpoints) (print-snapshot i))))
    (newline)))

;; --- 10. Epsilon-Transducer & Option Discovery (README 5.3) ---
;;
;; The transducer is an epsilon-machine over (action . observation)
;; symbols, reconstructed with a different equivalence test: two histories
;; match when, for every action both have tried, their observation counts
;; after that action pass the base test. Everything else (merging,
;; determinization, transition graph) is the code in sections 3-4.

;; ((obs . count) ...) for the symbols in `counts` whose action is `a`.
(define (action-counts counts a)
  (map (lambda (e) (cons (cdar e) (cdr e)))
       (filter (lambda (e) (equal? (caar e) a)) counts)))

;; Score = worst score over the actions both samples have tried; 2.0 (not
;; comparable) if they share none.
(define (make-transducer-test test)
  (let ((test (as-test test)))
    (lambda (c1 n1 c2 n2)
      (let loop ((actions (delete-duplicates/last (map caar c1))) (worst #f))
        (if (null? actions)
            (or worst 2.0)
            (let ((o1 (action-counts c1 (car actions)))
                  (o2 (action-counts c2 (car actions))))
              (loop (cdr actions)
                    (if (null? o2)
                        worst
                        (max (or worst 0.0)
                             (test o1 (sum (map cdr o1)) o2 (sum (map cdr o2))))))))))))

(define (infer-epsilon-transducer pairs history-len test)
  (infer-epsilon-machine pairs history-len (make-transducer-test test)))

;; P(obs | state, action) as an alist, '() if the action was never tried.
(define (transducer-predict transducer s a)
  (let ((obs (action-counts (state-counts (assq s transducer)) a)))
    (if (null? obs) '() (counts->probs obs (sum (map cdr obs))))))

;; Pushes a distribution over states through one action. Probability mass
;; that reaches an unseen transition is dropped (counts as failure).
;; Returns (next-state-dist . obs-dist).
(define (transducer-step transducer edges dist a)
  (let loop ((d dist) (next '()) (obs '()))
    (if (null? d)
        (cons next obs)
        (let* ((s (caar d)) (ps (cdar d)))
          (let inner ((xs (transducer-predict transducer s a)) (next next) (obs obs))
            (if (null? xs)
                (loop (cdr d) next obs)
                (let* ((x (caar xs))
                       (p (* ps (cdar xs)))
                       (to (assoc-ref (cons s (cons a x)) edges #f)))
                  (inner (cdr xs)
                         (if to (merge-counts next (list (cons to p))) next)
                         (merge-counts obs (list (cons x p)))))))))))

;; Probability, under the inferred transducer, that executing `word` from
;; state s ends with observation `target`.
(define (option-success transducer edges s word target)
  (let loop ((dist (list (cons s 1.0))) (w word))
    (let ((r (transducer-step transducer edges dist (car w))))
      (if (null? (cdr w))
          (assoc-ref target (cdr r) 0.0)
          (loop (car r) (cdr w))))))

(define (all-words alphabet len)
  (if (= len 0) '(())
      (append-map (lambda (w) (map (lambda (a) (cons a w)) alphabet))
                         (all-words alphabet (- len 1)))))

;; Shortest action word whose worst-case success over all well-visited
;; states (visits >= min-visits) is >= threshold. Returns
;; (word . worst-success) or #f.
(define (discover-option transducer edges actions target max-len threshold min-visits)
  (let ((starts (map state-id (filter (lambda (s) (>= (state-count s) min-visits))
                                           transducer))))
    (let loop ((len 1))
      (if (> len max-len)
          #f
          (let* ((scored (map (lambda (w)
                                (cons w (apply min (map (lambda (s) (option-success transducer edges s w target))
                                                        starts))))
                              (all-words actions len)))
                 (best (argmax cdr scored)))
            (if (>= (cdr best) threshold) best (loop (+ len 1))))))))

;; Toy environment: a 5-cell corridor. Moving into a wall leaves you in
;; place. Only the two ends are visible: cell 0 shows `door`, cell 4 shows
;; `goal`, cells 1-3 all look `dark`.
(define (corridor-move pos a)
  (if (eq? a 'R) (min 4 (+ pos 1)) (max 0 (- pos 1))))

(define (corridor-obs pos)
  (cond ((= pos 0) 'door) ((= pos 4) 'goal) (else 'dark)))

(define (corridor-log steps seed)
  (let ((rng (make-rng seed)))
    (let loop ((k 0) (pos 2) (acc '()))
      (if (>= k steps)
          (reverse acc)
          (let* ((a (if (< (rng) 0.5) 'L 'R))
                 (p2 (corridor-move pos a)))
            (loop (+ k 1) p2 (cons (cons a (corridor-obs p2)) acc)))))))

(define (corridor-ground-truth word target)
  (let ((hits (filter (lambda (start)
                             (let loop ((pos start) (w word))
                               (if (null? w)
                                   (eq? (corridor-obs pos) target)
                                   (loop (corridor-move pos (car w)) (cdr w)))))
                           (iota 5))))
    (/ (length hits) 5.0)))

(define (transducer-experiment title pairs history-len test targets)
  (experiment-banner title)
  (let* ((td (infer-epsilon-transducer pairs history-len test))
         (edges (build-transition-graph pairs td history-len))
         (bad (non-unifilar-transitions edges)))
    (show-line "  Interaction log: " (length pairs)
               " (action . observation) pairs, history length " history-len)
    (show-line "  Transducer states: " (length td)
               ", C_mu = " (round2 (compute-statistical-complexity td))
               " bits, unifilar: " (if (null? bad) "yes" (string-append "NO (" (number->string (length bad)) ")")))
    (let loop ((ts targets) (k 0))
      (if (pair? ts)
          (let ((opt (discover-option td edges '(L R) (car ts) 6 0.95 5)))
            (show "  OPTION O" k " -> reach '" (car ts) "': ")
            (if opt
                (show-line (car opt) "  model worst-case success " (round2 (cdr opt))
                           ", true success from all 5 cells "
                           (round2 (corridor-ground-truth (car opt) (car ts))))
                (show-line "none found up to length 6"))
            (loop (cdr ts) (+ k 1)))))
    (newline)))

;; --- 11. Vector-Quantization Front-End (README 5.5) ---
;;
;; Lloyd's k-means on lists of numbers, deterministic farthest-first
;; initialisation, and k chosen by BIC under a shared spherical Gaussian.

(define (vadd a b) (map + a b))
(define (vscale a k) (map (lambda (x) (* x k)) a))
(define (dist2 a b) (apply + (map (lambda (x y) (* (- x y) (- x y))) a b)))

(define (vmean pts)
  (vscale (let loop ((ps (cdr pts)) (acc (car pts)))
            (if (null? ps) acc (loop (cdr ps) (vadd acc (car ps)))))
          (/ 1.0 (length pts))))

(define (nearest-index p cents)
  (argmin (lambda (i) (dist2 p (list-ref cents i))) (iota (length cents))))

;; Items whose label equals `key` (labels and items are parallel lists).
(define (select-by-label labels items key)
  (let loop ((ls labels) (xs items) (acc '()))
    (cond ((null? ls) acc)
          ((equal? (car ls) key) (loop (cdr ls) (cdr xs) (cons (car xs) acc)))
          (else (loop (cdr ls) (cdr xs) acc)))))

(define (farthest-first-init pts k)
  (let loop ((cents (list (car pts))))
    (if (>= (length cents) k)
        (reverse cents)
        (loop (cons (argmax (lambda (p) (apply min (map (lambda (c) (dist2 p c)) cents))) pts)
                    cents)))))

(define (vq-fit pts k)
  (let loop ((cents (farthest-first-init pts k)) (iter 0))
    (let* ((labels (map (lambda (p) (nearest-index p cents)) pts))
           (new (map (lambda (j c)
                       (let ((mine (select-by-label labels pts j)))
                         (if (null? mine) c (vmean mine))))
                     (iota k) cents)))
      (if (or (equal? new cents) (>= iter 50))
          new
          (loop new (+ iter 1))))))

;; BIC in bits for a hard-assignment Gaussian mixture with shared spherical
;; variance: params = k*d means + (k-1) weights + 1 variance.
(define (vq-bic pts cents)
  (let* ((n (length pts))
         (d (length (car pts)))
         (labels (map (lambda (p) (nearest-index p cents)) pts))
         (rss (apply + (map (lambda (p l) (dist2 p (list-ref cents l))) pts labels)))
         (var (max 1e-9 (/ rss (* n d))))
         (sizes (map (lambda (j) (length (select-by-label labels labels j)))
                     (iota (length cents))))
         (ll (- (apply + (map (lambda (l) (log (/ (list-ref sizes l) n))) labels))
                (* 0.5 n d (+ 1.0 (log (* 2.0 3.141592653589793 var))))))
         (params (+ (* (length cents) d) (- (length cents) 1) 1)))
    (/ (+ (* -2.0 ll) (* params (log n))) (log 2.0))))

;; Returns (best-k centroids ((k . bic) ...)), centroids sorted so symbol
;; names are stable.
(define (vq-select pts kmax)
  (let* ((fits (map (lambda (k) (let ((c (vq-fit pts k))) (list k c (vq-bic pts c))))
                    (iota kmax 1)))
         (best (argmin caddr fits))
         (sorted (merge-sort (lambda (a b)
                               (let lex ((x a) (y b))
                                 (cond ((null? x) #f)
                                       ((< (car x) (car y)) #t)
                                       ((> (car x) (car y)) #f)
                                       (else (lex (cdr x) (cdr y))))))
                             (cadr best))))
    (list (car best) sorted (map (lambda (f) (cons (car f) (caddr f))) fits))))

(define (vq-encode pts cents)
  (map (lambda (p) (symbol-with-index "q" (nearest-index p cents))) pts))

;; Fraction of samples whose code agrees with the majority code of their
;; true symbol.
(define (purity truth codes)
  (let ((syms (delete-duplicates/last truth)))
    (/ (apply + (map (lambda (s)
                       (let* ((mine (select-by-label truth codes s))
                              (tally (map (lambda (q) (length (select-by-label mine mine q)))
                                          (delete-duplicates/last mine))))
                         (apply max tally)))
                     syms))
       (inexact (length truth)))))

(define (vq-experiment title truth embedding noise seed)
  (let* ((rng (make-rng seed))
         (pts (map (lambda (s)
                     (map (lambda (x) (+ x (* noise (rng-gaussian rng))))
                          (cdr (assq s embedding))))
                   truth))
         (sel (vq-select pts 6))
         (codes (vq-encode pts (cadr sel))))
    (experiment-banner title)
    (show-line "  " (length pts) " noisy " (length (car pts)) "-D samples, noise sd " noise)
    (show "  BIC (bits) by k: ")
    (for-each (lambda (kb) (show (car kb) ":" (round2 (cdr kb)) " ")) (caddr sel))
    (newline)
    (show-line "  Chosen k = " (car sel) ", centroids: " (map (lambda (c) (map round2 c)) (cadr sel)))
    (show-line "  Purity of codes vs. hidden symbols: " (round2 (purity truth codes)))
    (show-line "  First 12 codes: " (take codes 12))
    (newline)
    codes))

;; =====================================================================
;; PART I: CORE EXPERIMENTS (history-len 2, G-test, prequential MDL)
;; =====================================================================

;; ---------------------------------------------------------------------
;; TEST 1: Hierarchical Block Grammar (structured-stream)
;; ---------------------------------------------------------------------
;; Alternating 3-symbol blocks `(a b c)` and `(a b d)`, 96 symbols.
;; With history-len = 2 the history `(a b)` is followed 50/50 by `c` and
;; `d` (h_mu > 0). Minting a macro for a 3-symbol cycle makes the
;; alternation visible inside the 2-symbol window (h_mu -> 0); a second
;; macro then covers the whole 6-symbol period.
(define structured-stream
  '(a b c a b d a b c a b d a b c a b d a b c a b d
    a b c a b d a b c a b d a b c a b d a b c a b d
    a b c a b d a b c a b d a b c a b d a b c a b d
    a b c a b d a b c a b d a b c a b d a b c a b d))

;; ---------------------------------------------------------------------
;; TEST 2: Hand-Typed "Coin-Flip" Sequence (random-coin-stream)
;; ---------------------------------------------------------------------
;; 120 symbols over {h, t}, typed by hand to look random. They are not a
;; fair i.i.d. sample: hh is followed by t about 90% of the time and tt by
;; h about 83%. The reconstruction keeps that real structure (4 states), but
;; no cycle compresses it, so the alphabet is left unchanged. Part II (5.4)
;; tests genuinely pseudo-random coins.
(define random-coin-stream
  '(h t t h h h t h t t h t h h t t t h t h h t h t
    t t h h t h t t h h h t t h t h t h h t t h t h
    h t h t t h h t h t t t h h t h h t t h t h h t
    t h t h h t t h h t t h t h h t t t h h t h t t
    h h t t h t h h t t h t h t h h t t h h t t h t))

;; ---------------------------------------------------------------------
;; TEST 3: Non-Stationary Regime Shift (regime-shift-stream)
;; ---------------------------------------------------------------------
;; Switches at tick 60 of 120 from the period-3 cycle `(x y z)` to the
;; period-3 cycle `(u v w)` over a disjoint alphabet. Batch reconstruction
;; pools both regimes into one 6-state machine (C_mu = log2 6, i.e. +1 bit
;; over a single regime). One macro is minted per regime, on consecutive
;; levels.
(define regime-shift-stream
  '(;; Regime A: 20 repetitions of (x y z) = 60 ticks
    x y z x y z x y z x y z x y z x y z x y z x y z x y z x y z
    x y z x y z x y z x y z x y z x y z x y z x y z x y z x y z
    ;; --- ABRUPT REGIME SHIFT AT TICK 60 ---
    ;; Regime B: 20 repetitions of (u v w) = 60 ticks
    u v w u v w u v w u v w u v w u v w u v w u v w u v w u v w
    u v w u v w u v w u v w u v w u v w u v w u v w u v w u v w))

;; ---------------------------------------------------------------------
;; TEST 4: Deeply Nested Block Grammar (nested-stream)
;; ---------------------------------------------------------------------
;; Starting from P = (a b c), Q = (a b d), the rule (P, Q) -> (P P Q, P Q Q)
;; is applied twice, giving blocks of length 3, 9 and 27; the stream is
;; eight repetitions of the 54-symbol period (432 symbols). With a 2-symbol
;; window, every level of blocks hides the choice at the level above, so
;; minting one macro first *raises* MDL: greedy renormalization stops at
;; once, while the lookahead beam climbs several levels.
(define (nested-blocks depth)
  (let loop ((p '(a b c)) (q '(a b d)) (d depth))
    (if (= d 0)
        (append p q)
        (loop (append p p q) (append p q q) (- d 1)))))

(define nested-stream (repeat-list (nested-blocks 2) 8))

;; All core experiments: history-len 2, G-test at alpha 0.01.
(define g-test (make-g-test 0.01))

(show-line "#################### PART I: CORE EXPERIMENTS ####################")

(renormalize-hierarchy "TEST 1: Hierarchical Block Grammar (Accepts Abstraction)"
                       structured-stream 8 2 g-test)

(renormalize-hierarchy "TEST 2: Hand-Typed Coin Stream (Rejects Macro)"
                       random-coin-stream 8 2 g-test)

(renormalize-hierarchy "TEST 3: Non-Stationary Mid-Stream Regime Shift (Mixture Ontology)"
                       regime-shift-stream 8 2 g-test)

(renormalize-hierarchy "TEST 4a: Deeply Nested Grammar, greedy (strict gate)"
                       nested-stream 8 2 g-test)

(renormalize-hierarchy/beam "TEST 4b: Deeply Nested Grammar, lookahead beam"
                            nested-stream 8 2 g-test 6 4 6 'lookahead)

;; ---------------------------------------------------------------------
;; TEST 5: Self-Tuned Inference (README 6, step 1)
;; ---------------------------------------------------------------------
;; Every node now chooses its own history length L in {0..4} and G-test
;; alpha in {0.01, 0.001, 0.05} by total MDL, paying log2 15 = 3.91 bits to
;; record the choice. Ties go to the earlier setting: the shorter history,
;; and the default alpha 0.01, so any other alpha shown was strictly better. 5a: in the period-4 stream (a a a b), the history
;; (a a) is ambiguous at L = 2; a macro fixes that, but so does L = 3, and
;; MDL decides which (or both) is cheaper. 5b compares fixed L = 2 with the
;; tuned machine on every stream, using the same lookahead beam.
(define (generate-process n seed step)  ; step: rng state -> (symbol . state)
  (let ((rng (make-rng seed)))
    (let loop ((i 0) (st 'A) (acc '()))
      (if (= i n)
          (reverse acc)
          (let ((r (step rng st)))
            (loop (+ i 1) (cdr r) (cons (car r) acc)))))))

(define period-4-stream (repeat-list '(a a a b) 30))

;; Golden mean process: never two b's in a row (Markov order 1).
(define golden-mean-stream
  (generate-process 300 7 (lambda (rng st)
                            (cond ((eq? st 'B) (cons 'a 'A))
                                  ((< (rng) 0.5) (cons 'a 'A))
                                  (else (cons 'b 'B))))))

;; a^n b^n with geometric n (mean 2.5): matching the counts needs a counter.
(define (counter-stream blocks seed)
  (let ((rng (make-rng seed)))
    (let loop ((k 0) (acc '()))
      (if (= k blocks)
          acc
          (let count-up ((n 1))
            (if (< (rng) 0.6)
                (count-up (+ n 1))
                (loop (+ k 1) (append acc (repeat-list '(a) n) (repeat-list '(b) n)))))))))

(define anbn-stream (counter-stream 50 11))

;; a^n b^n whose counts follow a pattern of their own: n is 3 or 9, and
;; switches from one block to the next with probability 0.9.
(define (switching-count-stream blocks seed)
  (let ((rng (make-rng seed)))
    (let loop ((k 0) (long? #f) (acc '()))
      (if (= k blocks)
          acc
          (let* ((long? (if (< (rng) 0.9) (not long?) long?))
                 (n (if long? 9 3)))
            (loop (+ k 1) long? (append acc (repeat-list '(a) n) (repeat-list '(b) n))))))))

(define switching-counts (switching-count-stream 40 5))

;; The program's own syntax tree as a bracket stream. Each list becomes an
;; open token, its elements' tokens, and a close token, of one of two kinds:
;; special forms (define, let, lambda, if, ...) and everything else (calls
;; and data). Atoms are dropped. Which kind closes next depends on what is
;; still open, which needs a stack: a counter knows how deep the nesting is,
;; but not which kind is open. Read from this file with R7RS `read`, so run
;; the program from its own directory.
(define special-forms
  '(define let let* letrec do lambda if cond case and or begin set! quote))

(define (ast-tokens form)
  (if (pair? form)
      (let ((special? (memq (car form) special-forms)))
        (append (list (if special? 'open-s 'open-c))
                (let loop ((x form) (acc '()))
                  (if (pair? x)
                      (loop (cdr x) (append acc (ast-tokens (car x))))
                      acc))
                (list (if special? 'close-s 'close-c))))
      '()))

;; The first `limit` tokens of the forms in `file`.
(define (source-tokens file limit)
  (let ((port (open-input-file file)))
    (let loop ((acc '()))
      (let ((form (read port)))
        (if (or (eof-object? form) (>= (length acc) limit))
            (begin (close-input-port port)
                   (take acc (min limit (length acc))))
            (loop (append acc (ast-tokens form))))))))

(define ast-stream (source-tokens "hierarchical-epsilon-machine.scm" 1000))

;; Even process: b's come in even-length runs (infinite Markov order).
(define even-process-stream
  (generate-process 300 7 (lambda (rng st)
                            (cond ((eq? st 'B) (cons 'b 'A))
                                  ((< (rng) 0.5) (cons 'a 'A))
                                  (else (cons 'b 'B))))))

;; Two self-similar processes, computed in floating point rather than from a
;; rule, and observed from a generic starting point, as a measurement would
;; be. The logistic map x -> r x (1 - x) at the onset of chaos, r =
;; 3.5699456718709449 (the accumulation point of period doubling), read as
;; b if x > 1/2 and a otherwise. From the critical value r/4 its orbit
;; matches the period-doubling substitution's fixed point exactly for at
;; least 16384 symbols; from x0 = 0.3 it starts with a transient, then
;; follows the fixed point from further in. A rotation of the circle by
;; w = 1/phi^2 from phase x0, read as a on [0, 1 - w) and b otherwise: a
;; one-dimensional quasicrystal (the Fibonacci word, from phase w).
(define (logistic-stream n r x0)
  (let loop ((i 0) (x x0) (acc '()))
    (if (= i n)
        (reverse acc)
        (loop (+ i 1) (* r x (- 1 x)) (cons (if (> x 0.5) 'b 'a) acc)))))

(define (rotation-stream n w x0)
  (let loop ((i 0) (x x0) (acc '()))
    (if (= i n)
        (reverse acc)
        (let ((y (+ x w)))
          (loop (+ i 1) (if (>= y 1) (- y 1) y) (cons (if (< x (- 1 w)) 'a 'b) acc))))))

(define onset-stream (logistic-stream 512 3.5699456718709449 0.3))
(define quasicrystal-stream (rotation-stream 512 (/ (- 3 (sqrt 5)) 2) 0.3))

;; The same orbit with each symbol misread (a for b, b for a) with
;; probability 0.02, at random throughout.
(define (misread stream p seed)
  (let ((rng (make-rng seed)))
    (map (lambda (s) (if (< (rng) p) (if (eq? s 'a) 'b 'a) s)) stream)))

(define noisy-onset-stream (misread onset-stream 0.02 11))

;; The stream with a symbol dropped, or a random one inserted, at k random
;; places (each 50/50), away from the ends.
(define (slip stream k seed)
  (let* ((rng (make-rng seed))
         (n (length stream))
         (places (sort-by (lambda (x) x) <
                          (map (lambda (i) (+ 20 (exact (floor (* (rng) (- n 40))))))
                               (iota k)))))
    (let loop ((i 0) (xs stream) (ps places) (acc '()))
      (cond ((null? xs) (reverse acc))
            ((and (pair? ps) (= (car ps) i))
             (if (< (rng) 0.5)
                 (loop (+ i 1) (cdr xs) (cdr ps) acc)
                 (let ((extra (if (< (rng) 0.5) 'a 'b)))
                   (loop (+ i 1) (cdr xs) (cdr ps) (cons (car xs) (cons extra acc))))))
            (else (loop (+ i 1) (cdr xs) ps (cons (car xs) acc)))))))

(define slipped-onset-stream (slip onset-stream 4 3))

;; The Rudin-Shapiro sequence, from its definition: symbol i is a if the
;; binary digits of i contain an even number of adjacent 1 1 pairs, b if
;; odd; here from i = 777. It is morphic, not a fixed point: a substitution
;; on four hidden letters, relabelled two to one.
(define (rudin-shapiro-stream n start)
  (map (lambda (i)
         (let loop ((m (+ start i)) (prev 0) (pairs 0))
           (if (= m 0)
               (if (even? pairs) 'a 'b)
               (let ((bit (remainder m 2)))
                 (loop (quotient m 2) bit (if (= 1 bit prev) (+ pairs 1) pairs))))))
       (iota n)))

(define rudin-shapiro (rudin-shapiro-stream 512 777))

(define tuned-L '(0 1 2 3 4))
(define tuned-tests (g-test-grid '(0.01 0.001 0.05)))

(renormalize-hierarchy/beam "TEST 5a: Period-4 stream, self-tuned inference"
                            period-4-stream 6 tuned-L tuned-tests 6 4 6 'lookahead)

(define (pad x width)                  ; x: a string, number, or list of numbers
  (let ((str (cond ((string? x) x)
                   ((number? x) (number->string x))
                   (else (fold (lambda (n acc)
                                      (string-append acc (if (string=? acc "") "" " ")
                                                     (number->string n)))
                                    "" x)))))
    (string-append str (make-string (max 0 (- width (string-length str))) #\space))))

(define (tuning-row name stream levels)
  (define (run L test)
    (cadr (search-hierarchy stream levels (settings-grid L test) 6 4 6 'lookahead)))
  (let* ((fixed (run 2 g-test))
         (tuned (run tuned-L tuned-tests))
         (path (path-nodes tuned)))
    (show-line "  " (pad name 18)
               (pad (round2 (node-mdl fixed)) 9) (pad (length (node-dict fixed)) 8)
               (pad (round2 (node-mdl tuned)) 9) (pad (length (node-dict tuned)) 8)
               (pad (map node-L path) 14)
               (pad (delete-duplicates
                (map (lambda (n) (cadr (assq (setting-test (node-setting n))
                                             (map (lambda (a t) (list (cdr t) a))
                                                  '(0.01 0.001 0.05) tuned-tests))))
                     path)) 0))
    tuned))

(experiment-banner "TEST 5b: Fixed L = 2 vs. self-tuned, lookahead beam on both")
(show-line "                      fixed L = 2       self-tuned")
(show-line "  " (pad "stream" 18) (pad "MDL" 9) (pad "macros" 8) (pad "MDL" 9) (pad "macros" 8)
           (pad "L by level" 14) "alpha")
(define test-names '("block grammar" "hand-typed coin" "regime shift" "nested grammar"
                     "period-4" "golden mean" "even process" "a^n b^n" "own syntax tree"
                     "onset of chaos" "quasicrystal"))
(define test-streams (list structured-stream random-coin-stream regime-shift-stream
                           nested-stream period-4-stream golden-mean-stream
                           even-process-stream anbn-stream ast-stream
                           onset-stream quasicrystal-stream))
;; The syntax tree is searched 2 levels deep: 8 levels take about 11 s and
;; give the same result (no macro).
(define test-levels '(8 8 8 8 8 8 8 8 2 8 8))
(define tuned-results (map tuning-row test-names test-streams test-levels))
(newline)

;; ---------------------------------------------------------------------
;; TEST 6: Divergence-Triggered Innovation (README 6, step 2)
;; ---------------------------------------------------------------------
;; The same self-tuned search, but a level may mint a macro only if its
;; finite-state description diverges: S(L), the number of causal states at
;; history length L, is still changing at the largest L the data support.
;; 6a-6d show the nested grammar, the even process, a^n b^n and the
;; program's own syntax tree level by level; 6f-6k add a larger counter
;; control, self-similar streams (clean, misread, relabelled, slipped) and
;; a level above a counter. 6e, printed last, compares the divergence gate
;; with the MDL-only search of Test 5b and reads off WHY each stream did or
;; did not innovate.
(renormalize-hierarchy/beam "TEST 6a: Nested grammar, divergence-triggered innovation"
                            nested-stream 8 tuned-L tuned-tests 6 4 6 'divergence)

(define (divergence-row name stream mdl-only)
  (let* ((gated (cadr (search-hierarchy stream 8 (settings-grid tuned-L tuned-tests)
                                        6 4 6 'divergence)))
         (d (diagnose-divergence stream g-test))
         (macros (length (node-dict gated))))
    (show-line "  " (pad name 17) (pad (caddr d) 32)
               (pad (if (eq? (car d) 'converged)
                        (string-append "converged, L*=" (number->string (cadr d)))
                        (if (eq? (car d) 'diverging) "diverging" "too few lengths"))
                    17)
               (pad (round2 (node-mdl gated)) 9) (pad macros 4)
               (pad (round2 (node-mdl mdl-only)) 9) (pad (length (node-dict mdl-only)) 4)
               (cond ((eq? (car d) 'too-short) "too little data to tell")
                     ((not (eq? (car d) 'diverging))
                      (if (> (length (node-dict mdl-only)) 0)
                          "memory suffices; macros would only compress"
                          "memory suffices"))
                     ((tracked-node? gated)
                      (string-append "new model class: tracked finite-state machine, "
                                     (number->string (length (node-machine gated))) " states"))
                     ((memq (node-class gated) '(counter stack))
                      (string-append "new model class: " (symbol->string (node-class gated))
                                     " machine, depth " (number->string (register-peak gated))))
                     ((eq? (node-class gated) 'nested)
                      (string-append "new model class: nested machine, "
                                     (substitution->string (car (node-substitution gated)))))
                     ((> macros 0) "hidden levels: new alphabet until a level converges")
                     (else "STUCK: needs a richer class still (step 3)")))))

(renormalize-hierarchy/beam "TEST 6b: Even process, model-class innovation"
                            even-process-stream 8 tuned-L tuned-tests 6 4 6 'divergence)

(renormalize-hierarchy/beam "TEST 6c: a^n b^n, counter-machine innovation"
                            anbn-stream 8 tuned-L tuned-tests 6 4 6 'divergence)

(renormalize-hierarchy/beam "TEST 6d: The program's own syntax tree, stack-machine innovation"
                            ast-stream 8 tuned-L tuned-tests 6 4 6 'divergence)

;; 6f: two kinds of matched blocks, a^n b^n then c^m d^m (n, m geometric,
;; mean 2.5), 30 rounds. Telling the four phases apart needs an order-1
;; control with 8 edges, beyond the 6 that can be searched exhaustively;
;; the pairwise local search handles it. For comparison, the same search
;; with register controls capped at 6 edges.
(define (two-block-stream rounds seed)
  (let ((rng (make-rng seed)))
    (define (run) (let loop ((n 1)) (if (< (rng) 0.6) (loop (+ n 1)) n)))
    (let loop ((r 0) (acc '()))
      (if (= r rounds)
          acc
          (let* ((n (run)) (m (run)))
            (loop (+ r 1) (append acc (repeat-list '(a) n) (repeat-list '(b) n)
                                  (repeat-list '(c) m) (repeat-list '(d) m))))))))

(define two-block (two-block-stream 30 5))

(renormalize-hierarchy/beam "TEST 6f: Two kinds of matched blocks, an 8-edge counter control"
                            two-block 8 tuned-L tuned-tests 6 4 6 'divergence)
(let ((saved max-register-edges))
  (set! max-register-edges 6)
  (show-line "With register controls capped at 6 edges (the exhaustive limit): "
             (round2 (node-mdl (cadr (search-hierarchy two-block 8 (settings-grid tuned-L tuned-tests)
                                                       6 4 6 'divergence))))
             " bits")
  (set! max-register-edges saved)
  (newline))

(renormalize-hierarchy/beam "TEST 6g: Logistic map at the onset of chaos, nested-machine innovation"
                            onset-stream 8 tuned-L tuned-tests 6 4 6 'divergence)

;; 6h: the same orbit with 2% of its symbols misread; 6i: a relabelled
;; fixed point, found below a level of aligned blocks.
(renormalize-hierarchy/beam "TEST 6h: The onset of chaos with 2% of symbols misread"
                            noisy-onset-stream 8 tuned-L tuned-tests 6 4 6 'divergence)

(renormalize-hierarchy/beam "TEST 6i: The Rudin-Shapiro sequence, a morphic sequence"
                            rudin-shapiro 8 tuned-L tuned-tests 6 4 6 'divergence)

;; 6j: the counter matches each block, and the counts it matches follow a
;; pattern, which a search over the counter's context streams finds (see
;; CONTEXT STREAMS). For comparison, the same search with context streams
;; switched off.
(renormalize-hierarchy/beam "TEST 6j: a^n b^n with patterned counts, a level above the counter"
                            switching-counts 8 tuned-L tuned-tests 6 4 6 'divergence)
(let ((saved max-class-depth))
  (set! max-class-depth 0)
  (show-line "With context streams switched off (max-class-depth 0): "
             (round2 (node-mdl (cadr (search-hierarchy switching-counts 8
                                                       (settings-grid tuned-L tuned-tests)
                                                       6 4 6 'divergence))))
             " bits")
  (set! max-class-depth saved)
  (newline))

;; 6k: the onset of chaos with one symbol inserted and three dropped.
(renormalize-hierarchy/beam "TEST 6k: The onset of chaos with symbols inserted and dropped"
                            slipped-onset-stream 8 tuned-L tuned-tests 6 4 6 'divergence)

(experiment-banner "TEST 6e: Divergence gate vs. MDL-only (Test 5b, self-tuned)")
(show-line "  " (pad "" 66) (pad "divergence" 13) "MDL-only")
(show-line "  " (pad "stream" 17) (pad "S(L), L = 1, 2, ..." 32) (pad "level 0" 17)
           (pad "MDL" 9) (pad "mac" 4) (pad "MDL" 9) (pad "mac" 4) "reading")
(for-each divergence-row test-names test-streams tuned-results)
(newline)

(define (coin-stream seed n)
  (let ((rng (make-rng seed)))
    (map (lambda (i) (if (< (rng) 0.5) 'h 't)) (iota n))))

;; ---------------------------------------------------------------------
;; TEST 7: Persistent Hierarchy (README 6, step 4)
;; ---------------------------------------------------------------------
;; One stream in nine 72-symbol segments from three regimes: the block
;; grammar of Test 1 (two levels of structure), a period-3 cycle (one
;; level) and a pseudo-random coin (none). Each segment is renormalized
;; with the library learned so far ("library") and, for comparison, from
;; scratch ("fresh"); fixed L = 2, lookahead beam. The library decay is
;; not chosen: the segments are coded online by a Bayesian mixture over the
;; decays 0.5..0.9 (see online-hierarchy). A re-used macro costs 1 + log2 |library| bits
;; instead of its spelling; a new one pays 1 extra bit for the flag.
(define block-segment (repeat-list '(a b c a b d) 12))
(define cycle-segment (repeat-list '(x y z) 24))
(define persistent-segments
  (list (cons "block" block-segment) (cons "block" block-segment)
        (cons "cycle" cycle-segment) (cons "block" block-segment)
        (cons "cycle" cycle-segment) (cons "cycle" cycle-segment)
        (cons "coin" (coin-stream 7 72)) (cons "coin" (coin-stream 8 72))
        (cons "block" block-segment)))

(online-hierarchy "TEST 7: Persistent hierarchy over a changing stream"
                  persistent-segments 2 g-test '(0.5 0.6 0.7 0.8 0.9))

;; 7b: are the boundaries worth cutting? Each stream is coded three ways,
;; each segment's length in an Elias gamma code (one segment: the whole
;; stream's length): uncut, by one hierarchy search over the whole stream;
;; cut where the stream's regimes really change, as Test 7 is given them;
;; and cut where segment-stream finds them. Cut streams are coded with the
;; persistent library and the mixture over decays, as in Test 7.
(define (ab-coin-stream seed n)
  (let ((rng (make-rng seed)))
    (map (lambda (i) (if (< (rng) 0.5) 'a 'b)) (iota n))))

(define shared-segments            ; regimes over one alphabet, uneven lengths
  (list (cons "block" (repeat-list '(a b c a b d) 12)) (cons "coin" (ab-coin-stream 7 60))
        (cons "cycle" (repeat-list '(c b a) 16)) (cons "block" (repeat-list '(a b c a b d) 15))
        (cons "cycle" (repeat-list '(c b a) 17)) (cons "coin" (ab-coin-stream 8 72))
        (cons "block" (repeat-list '(a b c a b d) 12))))

(define long-segments              ; block and coin, three times as long
  (list (cons "block" (repeat-list '(a b c a b d) 36)) (cons "coin" (ab-coin-stream 7 180))
        (cons "block" (repeat-list '(a b c a b d) 40)) (cons "coin" (ab-coin-stream 8 200))))

(define (boundary-row name segments)
  (let* ((decays '(0.5 0.6 0.7 0.8 0.9))
         (whole (append-map cdr segments))
         (uncut (+ (gamma-bits (length whole))
                   (node-mdl (cadr (search-hierarchy whole 8 (settings-grid 2 g-test)
                                                     6 4 6 'lookahead)))))
         (found (segment-stream whole))
         (cut-cost
          (lambda (segs)
            (+ (sum (map (lambda (s) (gamma-bits (length s))) segs))
               (sum (map car (decay-mixture
                              (map (lambda (d)
                                     (online-run (map (lambda (s) (cons "" s)) segs)
                                                 2 g-test d #f))
                                   decays)))))))
         (given (cut-cost (map cdr segments)))
         (detected (if (null? (cdr (cdr found)))
                       uncut
                       (cut-cost (split-at-lengths whole (cdr found))))))
    (show-line "  " (pad name 18) (pad (map (lambda (s) (length (cdr s))) segments) 28)
               (pad (cdr found) 22) (pad (round2 uncut) 9) (pad (round2 given) 9)
               (pad (round2 detected) 10)
               (cdr (argmin car (list (cons uncut "uncut") (cons given "given cuts")
                                      (cons detected "detected cuts")))))))

(experiment-banner "TEST 7b: Are the boundaries worth cutting?")
(show-line "  " (pad "" 18) (pad "segment lengths" 28) (pad "" 22) (pad "bits" 0))
(show-line "  " (pad "stream" 18) (pad "given" 28) (pad "detected" 22) (pad "uncut" 9)
           (pad "given" 9) (pad "detected" 10) "cheapest")
(boundary-row "Test 7" persistent-segments)
(boundary-row "shared alphabet" shared-segments)
(boundary-row "long regimes" long-segments)
(newline)

;; ---------------------------------------------------------------------
;; TEST 8: Self-Tuned Search and Refactoring (README 6, step 5)
;; ---------------------------------------------------------------------
;; 8a: the nested grammar's lookahead dictionary (Test 4b), refactored
;; greedily after the search. 8b: the same stream with refactoring moves
;; searched as children, interleaved with new macros. 8c: on every core
;; stream (fixed L = 2), the hand-set beam (top-k 6, beam 4, cycles <= 6)
;; against Levin search, refactoring after it, and refactoring inside it.
(define (print-refactoring before r stream)
  (let ((after (car r)))
    (show-line "Before: " (round2 (node-mdl before)) " bits, " (length (node-dict before))
               " macros")
    (print-final-dictionary (node-dict before))
    (for-each (lambda (step)
                (show ">> ")
                (display-move (car step))
                (show-line "  Delta = " (round2 (cadr step)) " bits"))
              (cdr r))
    (show-line "After: " (round2 (node-mdl after)) " bits, " (length (node-dict after)) " macros")
    (show-line "Top-level stream: " (node-stream after))
    (print-final-dictionary (node-dict after))
    (show-line "Lossless check (expand final stream == input): "
               (if (equal? (expand-stream (node-stream after) (node-dict after)) stream)
                   "passed" "FAILED"))
    (newline)))

(define core-settings (settings-grid 2 g-test))

(experiment-banner "TEST 8a: Refactoring the nested grammar's dictionary after the search")
(let ((best (cadr (search-hierarchy nested-stream 8 core-settings 6 4 6 'lookahead))))
  (print-refactoring best (refactor-node best core-settings 'lookahead) nested-stream))

(experiment-banner "TEST 8b: Nested grammar, Levin search over new macros and refactorings")
(let* ((tuned (levin-search nested-stream 8 core-settings 'lookahead #t))
       (best (car tuned)))
  (for-each (lambda (step)
              (show ">> ")
              (if (eq? (car step) 'refactor)
                  (begin (show "REFACTOR:")
                         (for-each (lambda (m) (show " ") (display-move m)) (cadr step))
                         (show-line "  Delta = " (round2 (caddr step)) " bits"))
                  (begin (show "MINT " (car step) " := ")
                         (display-cycle (cadr step) (caddr step))
                         (show-line "  Delta = " (round2 (list-ref step 4)) " bits"))))
            (map cdr (node-trail best)))
  (show-line "Chosen at work " (cadr tuned) "; spent " (caddr tuned) " over "
             (cadddr tuned) " checkpoints")
  (print-refactoring best (refactor-node best core-settings 'lookahead) nested-stream))

(define (search-tuning-row name stream)
  (let* ((w0 work-done)
         (fixed (cadr (search-hierarchy stream 8 core-settings 6 4 6 'lookahead)))
         (fixed-work (- work-done w0))
         (tuned (levin-search stream 8 core-settings 'lookahead #f))
         (after (car (refactor-node (car tuned) core-settings 'lookahead)))
         (inside (levin-search stream 8 core-settings 'lookahead #t))
         (final (car inside)))
    (show-line "  " (pad name 16)
               (pad (round2 (node-mdl fixed)) 9) (pad fixed-work 8)
               (pad (round2 (node-mdl (car tuned))) 9) (pad (cadr tuned) 8)
               (pad (caddr tuned) 8)
               (pad (round2 (node-mdl after)) 9)
               (pad (round2 (node-mdl final)) 9) (pad (caddr inside) 8)
               (pad (string-append (number->string (length (node-dict (car tuned)))) " / "
                                   (number->string (length (node-dict after)))  " / "
                                   (number->string (length (node-dict final))))
                    11)
               (if (and (equal? (expand-stream (node-stream after) (node-dict after)) stream)
                        (equal? (expand-stream (node-stream final) (node-dict final)) stream))
                   "passed" "FAILED"))))

(experiment-banner "TEST 8c: Hand-set beam vs. Levin search, refactoring after or inside")
(show-line "  " (pad "" 16) (pad "hand-set beam" 17) (pad "Levin search" 25)
           (pad "after" 9) (pad "inside" 17) "macros")
(show-line "  " (pad "stream" 16) (pad "MDL" 9) (pad "work" 8) (pad "MDL" 9) (pad "work" 8)
           (pad "spent" 8) (pad "MDL" 9) (pad "MDL" 9) (pad "spent" 8) (pad "L/A/I" 11)
           "lossless")
(for-each search-tuning-row
          '("block grammar" "hand-typed coin" "regime shift" "nested grammar"
            "period-4" "golden mean")
          (list structured-stream random-coin-stream regime-shift-stream nested-stream
                period-4-stream golden-mean-stream))
(newline)

;; 8d: does the search find the generator's own levels? The nested
;; grammar's generator is P0 = (a b c), Q0 = (a b d), Pk = Pk-1 Pk-1 Qk-1,
;; Qk = Pk-1 Qk-1 Qk-1. For depths 2-4 (streams of 432, 648 and 972
;; symbols), the search with refactoring moves is compared with the
;; generator's own grammar (every level named, top level (Pd Qd)*),
;; priced by the plain dictionary code and by the template code, which
;; lets Pk and Qk share the templates (x x y) and (x y y) across levels.
(define (generator-grammar depth)
  (let loop ((k 1) (acc (list (cons 'Q0 '(a b d)) (cons 'P0 '(a b c)))))
    (if (> k depth)
        acc
        (let ((p (symbol-with-index "P" (- k 1)))
              (q (symbol-with-index "Q" (- k 1))))
          (loop (+ k 1) (cons (cons (symbol-with-index "Q" k) (list p q q))
                              (cons (cons (symbol-with-index "P" k) (list p p q)) acc)))))))

(define (generator-row depth reps)
  (let* ((stream (repeat-list (nested-blocks depth) reps))
         (found (car (levin-search stream 8 core-settings 'lookahead #t)))
         (dict (generator-grammar depth))
         (top (repeat-list (list (symbol-with-index "P" depth) (symbol-with-index "Q" depth))
                           reps))
         (plain (node-mdl (make-node top dict '() core-settings 'lookahead)))
         (templated (begin (set! template-code? #t)
                           (let ((m (node-mdl (make-node top dict '() core-settings
                                                         'lookahead))))
                             (set! template-code? #f)
                             m))))
    (show-line "  " (pad depth 7) (pad (length stream) 8)
               (pad (round2 (node-mdl found)) 9) (pad (length (node-dict found)) 8)
               (pad (round2 plain) 9) (pad (round2 templated) 10)
               (pad (length dict) 8)
               (if (equal? (expand-stream top dict) stream) "passed" "FAILED"))))

(experiment-banner "TEST 8d: The search's grammar vs. the generator's own levels")
(show-line "  " (pad "" 15) (pad "search" 17) (pad "generator's grammar" 27) "generator")
(show-line "  " (pad "depth" 7) (pad "length" 8) (pad "MDL" 9) (pad "macros" 8)
           (pad "plain" 9) (pad "template" 10) (pad "macros" 8) "lossless")
(generator-row 2 8)
(generator-row 3 4)
(generator-row 4 2)
(newline)

;; =====================================================================
;; PART II: EXTENSIONS
;; =====================================================================

(show-line "#################### PART II: EXTENSIONS ####################")

;; 5.4  G-test vs. TV threshold: how often does a fair coin (true machine:
;; one state) get split into several states? 100 seeds x 120 flips, L = 2.
(define (coin-split-summary label infer test)
  (let loop ((seed 1) (split 0) (total 0))
    (if (> seed 100)
        (show-line "  " label ": " split "/100 streams over-split, mean states = "
                   (/ total 100.0))
        (let ((k (length (infer (coin-stream (* seed 7919) 120) 2 test))))
          (loop (+ seed 1) (if (> k 1) (+ split 1) split) (+ total k))))))

(experiment-banner "5.4a Fair-coin over-splitting, 100 seeds x 120 flips")
(coin-split-summary "TV 0.15, merge only          " infer-epsilon-machine/merge 0.15)
(coin-split-summary "G-test 0.01, merge only      " infer-epsilon-machine/merge g-test)
(coin-split-summary "G-test 0.01 + determinization" infer-epsilon-machine g-test)
(newline)

(renormalize-hierarchy/beam "5.4b Lookahead beam on a pseudo-random coin"
                            (coin-stream 20261201 120) 8 2 g-test 6 4 6 'lookahead)

;; 5.1  Online machine with forgetting.
(online-epsilon-machine "5.1a Online machine on the regime shift (disjoint alphabets)"
                        regime-shift-stream 2 g-test 0.95 0.5 10 '(59 75 119) 3.0)

;; Same alphabet, reversed cycle: batch pooling blurs a->b and a->c together.
(define reversal-stream (append (repeat-list '(a b c) 20) (repeat-list '(a c b) 20)))

(renormalize-hierarchy "5.1b Batch machine on a reversed cycle (for comparison)"
                       reversal-stream 0 1 g-test)

(online-epsilon-machine "5.1c Online machine on the reversed cycle"
                        reversal-stream 1 g-test 0.95 0.5 10 '(59 75 119) 3.0)

;; 5.3  Epsilon-transducer and option discovery in a corridor.
(transducer-experiment "5.3 Epsilon-transducer: 5-cell corridor, random policy"
                       (corridor-log 1500 7) 3 g-test '(goal door))

;; 5.5  Vector-quantization front-end feeding the hierarchy.
(define vq-codes
  (vq-experiment "5.5 Vector quantizer on noisy 2-D embedding of the block grammar"
                 structured-stream
                 '((a 0.0 0.0) (b 1.0 0.0) (c 0.0 1.0) (d 1.0 1.0))
                 0.15 99))

(renormalize-hierarchy/beam "5.5 (cont.) Beam renormalization on the quantized stream"
                            vq-codes 8 2 g-test 6 4 6 'lookahead)
