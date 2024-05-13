(c-import "<stdio.h>")
(defun main (&return int)
  (var a (unsigned int) (bit-shift-<< 0xf 4))
  (var b (unsigned int) (bit-not a))
  (printf "Multiple steps:\t%x\n"
          (bit-and b 0x12345678))
  (var c (unsigned int) (bit-not (bit-shift-<< 0xf 4)))
  (printf "In one step:\t%x\n"
          (bit-and c 0x12345678))
  (return 0))
