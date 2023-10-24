(import "CHelpers.cake")

(c-import
 "<stddef.h>" "<string.h>"
 &with-decls "<stdbool.h>")

;; Locale? We don't need no stinkin' locale!
(defmacro set-character-to-lower (character any)
  (tokenize-push output
    (when (and (<= (token-splice character) 'Z')
               (>= (token-splice character) 'A'))
      (set (token-splice character) (+ (token-splice character) (- 'a' 'A')))))
  (return true))

(defun find-string-case-insensitive
    (haystack (addr (const char))
     needle (addr (const char))
     &return (addr (const char)))
  (unless (and haystack needle)
    (return null))
  (var needle-end (addr (const char)) (+ needle (strlen needle)))
  (var match-start (addr (const char)) null)
  (each-char-in-string-const haystack haystack-char
    (var match (addr (const char)) needle)
    (var match-lower-char char (deref match))
    (set-character-to-lower match-lower-char)
    (var run-char (addr (const char)) haystack-char)
    (var run-lower-char char (deref run-char))
    (set-character-to-lower run-lower-char)
    (while (= match-lower-char run-lower-char)
      (incr match)
      (when (= match needle-end)
        (return haystack-char))
      (set match-lower-char (deref match))
      (set-character-to-lower match-lower-char)
      (incr run-char)
      (set run-lower-char (deref run-char))
      (set-character-to-lower run-lower-char)))
  (return null))

(defun fuzzy-pass-filter
    (text (addr (const char))
     filters (addr (addr (const char)))
     num-filters int
     &return bool)
  (each-item-in-array-size filters num-filters filter-index filter (addr (const char))
    (unless (find-string-case-insensitive text filter)
      (return false)))
  ;; Note that if there are no filters, this counts as a pass. That is intentional.
  (return true))

;; Modifies text to have null-terminators at spaces
;; filters will point to strings in text
;; Returns the number of filters
(defun split-text-into-filters
    (text (addr char)
     filters (addr (addr (const char)))
     max-num-filters int
     &return int)
  (var start-filter (addr (const char)) null)
  (var num-used-filters int 0)
  (each-char-in-string text current-char
    (if (= (deref current-char) ' ')
        (scope
         (set (deref current-char) 0)
         (when start-filter
           (if (<= num-used-filters (- max-num-filters 1))
               (scope
                (set (at num-used-filters filters) start-filter)
                (incr num-used-filters))
               (scope
                (return num-used-filters)))
           (set start-filter null)))
        (scope
         (unless start-filter
           (set start-filter current-char)))))
  (when (and start-filter
             (<= num-used-filters (- max-num-filters 1)))
    (set (at num-used-filters filters) start-filter)
    (incr num-used-filters))
  (return num-used-filters))
