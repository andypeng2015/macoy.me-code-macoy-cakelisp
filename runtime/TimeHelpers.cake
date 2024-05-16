(c-import "<stdio.h>" "<time.h>")

(defun format-past-time-for-humans-hide-seconds
    (out-buffer (addr char)
     out-buffer-size int
     time-since-epoch (long (long int)))
  (var timestamp (array 64 char) (array 0))
  (var local-time (struct tm)
    (deref (localtime (type-cast (addr time-since-epoch) (addr time_t)))))
  (strftime timestamp (sizeof timestamp)
            "%Y-%m-%d %H:%M"
            (addr local-time))
  (var current-time time_t (time null))
  (var-cast-to seconds-since-submitted int
    (difftime current-time (type-cast time-since-epoch time_t)))
  (defstruct conversion-t
    threshold-seconds int
    units (addr (const char)))
  (var conversions (array conversion-t)
    (array (array 60 "minute")
           (array (* 60 60) "hour")
           (array (* 60 60 24) "day")
           (array (* 7 60 60 24) "week")
           (array (* 30 60 60 24) "month")
           (array (* 365 60 60 24) "year")))
  (var simplified-time int seconds-since-submitted)
  (var units (addr (const char)) "second")
  (each-item-addr-in-array conversions conversion-index conversion (addr conversion-t)
    (when (>= seconds-since-submitted (path conversion > threshold-seconds))
      (set simplified-time (/ seconds-since-submitted (path conversion > threshold-seconds)))
      (set units (path conversion > units))))
  (if (= simplified-time seconds-since-submitted)
      (snprintf ;; Be less precise because seeing seconds tick is distracting
       out-buffer out-buffer-size "a few moments ago (%s)" timestamp)
      (snprintf
       out-buffer out-buffer-size "%d %s%s ago (%s)"
       simplified-time units
       (? (!= simplified-time 1) "s" "") timestamp)))

(defun format-past-time-for-humans
    (out-buffer (addr char)
     out-buffer-size int
     time-since-epoch (long (long int)))
  (var timestamp (array 64 char) (array 0))
  (var local-time (struct tm)
    (deref (localtime (type-cast (addr time-since-epoch) (addr time_t)))))
  (strftime timestamp (sizeof timestamp)
            "%Y-%m-%d %H:%M"
            (addr local-time))
  (var current-time time_t (time null))
  (var-cast-to seconds-since-submitted int
    (difftime current-time (type-cast time-since-epoch time_t)))
  (defstruct conversion-t
    threshold-seconds int
    units (addr (const char)))
  (var conversions (array conversion-t)
    (array (array 60 "minute")
           (array (* 60 60) "hour")
           (array (* 60 60 24) "day")
           (array (* 7 60 60 24) "week")
           (array (* 30 60 60 24) "month")
           (array (* 365 60 60 24) "year")))
  (var simplified-time int seconds-since-submitted)
  (var units (addr (const char)) "second")
  (each-item-addr-in-array conversions conversion-index conversion (addr conversion-t)
    (when (>= seconds-since-submitted (path conversion > threshold-seconds))
      (set simplified-time (/ seconds-since-submitted (path conversion > threshold-seconds)))
      (set units (path conversion > units))))
  (snprintf
   out-buffer out-buffer-size "%d %s%s ago (%s)"
   simplified-time units
   (? (!= simplified-time 1) "s" "") timestamp))
