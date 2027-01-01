(in-package #:asql)
;;; Entry point: ASQL_MODE = eval | batch | slt | version | recover | server

;;;; ---------------------------------------------------------------------------
;;;; Helpers
;;;; ---------------------------------------------------------------------------

(defun char-utf8-len (ch)
  (let ((c (char-code ch)))
    (cond ((< c #x80) 1)
          ((< c #x800) 2)
          ((< c #x10000) 3)
          (t 4))))

(defun read-all-stdin ()
  (let ((out (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t)))
    (loop
      (let ((ch (read-char *standard-input* nil :eof)))
        (when (eq ch :eof)
          (return (coerce out 'string)))
        (vector-push-extend ch out)))))

(defun sanitize-msg (s)
  "Collapse newlines so an error message stays on one protocol line."
  (let ((out (make-string (length s))))
    (dotimes (i (length s) out)
      (let ((c (char s i)))
        (setf (char out i)
              (if (or (char= c #\Newline) (char= c #\Return)) #\Space c))))))

;;;; ---------------------------------------------------------------------------
;;;; ASQL_MODE=slt  (sqllogictest framed protocol)
;;;; ---------------------------------------------------------------------------

(defun slt-string-bytes (s)
  "UTF-8 byte length of S."
  (let ((n (length s)))
    (do ((i 0 (1+ i))
         (total 0 (+ total (char-utf8-len (char s i)))))
        ((>= i n) total))))

(defparameter +newline-string+ (string #\Newline))

(defun slt-utf8-prefix (s nbytes)
  "Longest prefix of S holding at most NBYTES UTF-8 octets."
  (let ((n (length s))
        (total 0)
        (i 0))
    (do ()
        ((>= i n) (subseq s 0 i))
      (let ((w (char-utf8-len (char s i))))
        (when (> (+ total w) nbytes) (return (subseq s 0 i)))
        (incf total w)
        (incf i)))))

(defun slt-read-payload (stream nbytes)
  "Read a framed UTF-8 payload of NBYTES bytes from STREAM.
The payload is newline-terminated on the wire; buffered READ-LINE framing
replaces per-character reads.  The newline that ends the frame is consumed by
the final line read, so callers must not read a terminator afterwards."
  (let ((need nbytes)
        (parts nil))
    (loop
      (let ((line (read-line stream nil :eof)))
        (when (eq line :eof)
          (return (if parts
                      (apply #'concatenate 'string (nreverse parts))
                      "")))
        (let ((nb (slt-string-bytes line)))
          (cond
            ((= nb need)
             ;; this line completes the payload; its newline is the frame's
             (if parts
                 (progn (push line parts)
                        (return (apply #'concatenate 'string (nreverse parts))))
                 (return line)))
            ((< nb need)
             ;; the newline after this line belongs to the payload
             (push line parts)
             (push +newline-string+ parts)
             (setq need (- need nb 1)))
            (t
             ;; defensive: a line longer than the remaining byte budget
             (push (slt-utf8-prefix line need) parts)
             (return (apply #'concatenate 'string (nreverse parts))))))))))

(defparameter *slt-int-buf* (make-string 32)
  "Scratch buffer for rendering INTEGER SLT cells without temporary strings.")

(defun slt-uint-digit-count (n)
  "Number of decimal digits of non-negative integer N (at least 1)."
  (let ((d 1))
    (do ((x n (truncate x 10)))
        ((< x 10) d)
      (incf d))))

(defun slt-render-uint (n buf)
  "Right-align the decimal digits of non-negative N in BUF.
Returns (values START END), or NIL for NIL when N does not fit."
  (let* ((cap (length buf))
         (nd (slt-uint-digit-count n)))
    (when (> nd cap)
      (return-from slt-render-uint nil))
    (let ((pos cap))
      (do ((x n))
          ((= x 0))
        (multiple-value-bind (q r) (truncate x 10)
          (setq x q)
          (decf pos)
          (setf (char buf pos) (code-char (+ 48 r)))))
      (when (= n 0)
        (decf pos)
        (setf (char buf pos) #\0))
      (values pos cap))))

(defun slt-write-integer-cell (v)
  "Write INTEGER V as a VAL frame, reusing a small scratch buffer."
  (let* ((neg (< v 0))
         (mag (if neg (- v) v))
         (nd (slt-uint-digit-count mag))
         (total (+ nd (if neg 1 0)))
         (buf *slt-int-buf*))
    (if (> total (length buf))
        ;; pathological bignum: fall back to the general formatter
        (let ((s (format-sql-value v)))
          (write-string "VAL " *standard-output*)
          (princ (asql.util::utf8-byte-length s) *standard-output*)
          (terpri *standard-output*)
          (write-string s *standard-output*)
          (terpri *standard-output*))
        (progn
          (write-string "VAL " *standard-output*)
          (multiple-value-bind (hs he) (slt-render-uint total buf)
            (write-string buf *standard-output* :start hs :end he))
          (terpri *standard-output*)
          (when neg (write-char #\- *standard-output*))
          (multiple-value-bind (vs ve) (slt-render-uint mag buf)
            (write-string buf *standard-output* :start vs :end ve))
          (terpri *standard-output*)))))

(defun slt-write-cell (v)
  (cond
    ((sql-null-p v)
     (write-line "NULL" *standard-output*))
    ((sql-blob-p v)
     (let ((h (bytes-to-hex v)))
       (write-string "BLOBHEX " *standard-output*)
       (princ (length h) *standard-output*)
       (terpri *standard-output*)
       (write-string h *standard-output*)
       (terpri *standard-output*)))
    ((integerp v)
     (slt-write-integer-cell v))
    (t (let* ((s (if (stringp v) v (format-sql-value v))))
         (write-string "VAL " *standard-output*)
         (princ (asql.util::utf8-byte-length s) *standard-output*)
         (terpri *standard-output*)
         (write-string s *standard-output*)
         (terpri *standard-output*)))))

(defun slt-error-response (code msg)
  (format *standard-output* "ERR ~A ~A~%" code (sanitize-msg msg))
  (finish-output *standard-output*))

(defun slt-handle (db is-query sql)
  (handler-case
      (let ((res (execute-sql db sql)))
        (if is-query
            (let ((cols (result-columns res))
                  (rows (result-rows res)))
              (if (and (null cols) (result-command-p res))
                  (write-line "ROWS 0 0" *standard-output*)
                  (progn
                    (write-string "ROWS " *standard-output*)
                    (princ (length rows) *standard-output*)
                    (write-char #\Space *standard-output*)
                    (princ (length cols) *standard-output*)
                    (terpri *standard-output*)
                    (dolist (r rows) (slt-write-cell-row r)))))
            (write-line "OK" *standard-output*))
        (finish-output *standard-output*))
    (asql-error (e)
      (slt-error-response (asql-error-code e) (asql-error-message e)))
    (error (e)
      (slt-error-response "XX000" (format nil "internal error: ~A" e)))))

(defun slt-write-cell-row (row)
  (dolist (v row) (slt-write-cell v)))

(defun slt-loop (db)
  (let ((in *standard-input*))
    (loop
      (let ((line (read-line in nil :eof)))
        (when (eq line :eof) (return))
        (let ((line (string-right-trim '(#\Return) line)))
          (cond
            ((string= line "QUIT") (return))
            ((string= (string-trim-ws line) "") nil)
            ((or (string-starts-with-p line "QUERY ")
                 (string-starts-with-p line "EXEC "))
             (let* ((is-query (string-starts-with-p line "QUERY "))
                    (rest (string-trim-ws (subseq line (if is-query 6 5))))
                    (n (parse-integer rest))
                    (sql (slt-read-payload in n)))
               (slt-handle db is-query sql)))
            (t (slt-error-response "42601"
                                   (format nil "unknown slt request: ~A" line)))))))))

(defun slt-main ()
  (let ((db (open-db (or (get-env "ASQL_DB") ":memory:"))))
    (unwind-protect
         (progn
           (write-line "READY" *standard-output*)
           (finish-output *standard-output*)
           (slt-loop db))
      (ignore-errors (close-db db)))))

;;;; ---------------------------------------------------------------------------
;;;; ASQL_MODE=eval  (single SQL text, tab-separated rows)
;;;; ---------------------------------------------------------------------------

(defun eval-print-result (res)
  (when (result-columns res)
    (dolist (r (result-rows res))
      (let ((first t))
        (dolist (v r)
          (unless first (write-char #\Tab *standard-output*))
          (setq first nil)
          (write-string (format-sql-value v "\\N") *standard-output*))
        (terpri *standard-output*)))))

(defun eval-main ()
  (let* ((sql (or (get-env "ASQL_SQL")
                  (let ((f (get-env "ASQL_SQL_FILE")))
                    (if f
                        (with-open-file (s f :direction :input :external-format :utf-8)
                          (read-all-stdin-from s))
                        (read-all-stdin)))))
         (db (open-db (or (get-env "ASQL_DB") ":memory:"))))
    (unwind-protect
         (let ((results (execute-sql-multi db sql)))
           (dolist (res results)
             (eval-print-result res))
           (finish-output *standard-output*))
      (ignore-errors (close-db db)))))

(defun read-all-stdin-from (stream)
  (let ((out (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t)))
    (loop
      (let ((ch (read-char stream nil :eof)))
        (when (eq ch :eof)
          (return (coerce out 'string)))
        (vector-push-extend ch out)))))

;;;; ---------------------------------------------------------------------------
;;;; ASQL_MODE=recover  (open the DB, replay the WAL, report)
;;;; ---------------------------------------------------------------------------

(defun recover-main ()
  "Open ASQL_DB, run WAL recovery, and report the replayed transaction count.
A corrupt log signals ASQL.UTIL:WAL-CORRUPT-ERROR, which MAIN maps to exit 2."
  (let* ((db-path (or (get-env "ASQL_DB") ":memory:"))
         (db (open-db db-path))
         (n (asql.exec::asql-db-recovered db)))
    (format *standard-output* "RECOVERED ok=~D~%" n)
    (finish-output *standard-output*)
    (exit-process 0)))

;;;; ---------------------------------------------------------------------------
;;;; ASQL_MODE=shell  (interactive SQL REPL)
;;;; ---------------------------------------------------------------------------

(defun shell-csv-escape (s)
  "Escape S for RFC-4180 CSV output when it contains delimiter, quote, or newline."
  (let ((needs-quote nil)
        (n (length s)))
    (dotimes (i n)
      (let ((c (char s i)))
        (when (or (char= c #\,) (char= c #\") (char= c #\Newline) (char= c #\Return))
          (setq needs-quote t)
          (return))))
    (if (not needs-quote)
        s
        (let ((out (make-array (+ n 4) :element-type 'character :fill-pointer 0 :adjustable t)))
          (vector-push-extend #\" out)
          (dotimes (i n)
            (let ((c (char s i)))
              (when (char= c #\")
                (vector-push-extend #\" out))
              (vector-push-extend c out)))
          (vector-push-extend #\" out)
          (coerce out 'string)))))

(defun shell-print-result (res &optional (mode :list))
  (when (result-columns res)
    (let ((sep (case mode
                 (:tabs #\Tab)
                 (:csv #\,)
                 (t #\|))))
      (dolist (r (result-rows res))
        (let ((first t))
          (dolist (v r)
            (unless first (write-char sep *standard-output*))
            (setq first nil)
            (let ((s (format-sql-value v "")))
              (write-string (if (eq mode :csv) (shell-csv-escape s) s)
                            *standard-output*)))
          (terpri *standard-output*))))))

(defun shell-run-sql (db sql &optional (mode :list))
  (handler-case
      (let ((results (execute-sql-multi db sql)))
        (dolist (res results)
          (shell-print-result res mode))
        (finish-output *standard-output*))
    (asql-error (e)
      (format *error-output* "Error (~A): ~A~%" (asql-error-code e) (asql-error-message e))
      (finish-output *error-output*))
    (error (e)
      (format *error-output* "Error: ~A~%" e)
      (finish-output *error-output*))))

(defun shell-sql-escape-literal (s)
  (let ((out (make-array (+ (length s) 2) :element-type 'character :fill-pointer 0 :adjustable t)))
    (dotimes (i (length s))
      (let ((c (char s i)))
        (when (char= c #\')
          (vector-push-extend #\' out))
        (vector-push-extend c out)))
    (coerce out 'string)))

(defun shell-sql-complete-p (buf)
  "Return T when BUF ends with a semicolon outside single-quoted strings."
  (let ((in-quote nil)
        (last-non-ws nil)
        (n (length buf))
        (i 0))
    (loop while (< i n) do
      (let ((c (char buf i)))
        (cond
          (in-quote
           (if (char= c #\')
               (if (and (< (1+ i) n) (char= (char buf (1+ i)) #\'))
                   (incf i)
                   (setq in-quote nil))
               nil))
          ((char= c #\')
           (setq in-quote t)
           (setq last-non-ws c))
          ((or (char= c #\Space) (char= c #\Tab) (char= c #\Return) (char= c #\Newline))
           nil)
          (t
           (setq last-non-ws c)))
        (incf i)))
    (and (not in-quote) (eql last-non-ws #\;))))

(defun shell-split-dot (trimmed)
  "Split a dot command line into (values CMD ARG-OR-EMPTY)."
  (let ((pos (position-if (lambda (c) (or (char= c #\Space) (char= c #\Tab))) trimmed)))
    (if pos
        (values (subseq trimmed 0 pos)
                (string-trim-ws (subseq trimmed (1+ pos))))
        (values trimmed ""))))

(defun shell-mode-keyword (name)
  (let ((low (string-downcase name)))
    (cond
      ((string= low "list") :list)
      ((string= low "tabs") :tabs)
      ((string= low "csv") :csv)
      (t nil))))

(defun shell-main ()
  (let* ((db-path (or (get-env "ASQL_DB") ":memory:"))
         (db (open-db db-path))
         (buf "")
         (mode :list))
    (unwind-protect
         (progn
           (format *standard-output* "arterial-sql 0.1.0 (~A)~%Type .help for commands, .quit to exit.~%" db-path)
           (finish-output *standard-output*)
           (loop
             (write-string (if (string= buf "") "arterial-sql> " "          ...> ") *standard-output*)
             (finish-output *standard-output*)
             (let ((line (read-line *standard-input* nil :eof)))
               (when (eq line :eof)
                 (terpri *standard-output*)
                 (return))
               (let ((trimmed (string-trim-ws (string-right-trim '(#\Return) line))))
                 (cond
                   ((and (string= buf "") (string= trimmed "")) nil)
                   ((and (string= buf "") (> (length trimmed) 0) (char= (char trimmed 0) #\.))
                    (multiple-value-bind (cmd arg) (shell-split-dot trimmed)
                      (cond
                        ((or (string= cmd ".quit") (string= cmd ".exit"))
                         (return))
                        ((string= cmd ".help")
                         (format *standard-output*
                                 ".help             Show this help~%.tables           List tables~%.schema [TABLE]   Show table definitions~%.mode [FORMAT]    Get or set output mode (list, tabs, csv)~%.quit             Exit the shell~%.exit             Exit the shell~%")
                         (finish-output *standard-output*))
                        ((string= cmd ".tables")
                         (shell-run-sql db "SELECT name FROM sqlite_master WHERE type='table' ORDER BY name;" mode))
                        ((string= cmd ".schema")
                         (if (string= arg "")
                             (shell-run-sql db "SELECT sql FROM sqlite_master WHERE sql IS NOT NULL ORDER BY name;" mode)
                             (shell-run-sql db
                                            (format nil "SELECT sql FROM sqlite_master WHERE sql IS NOT NULL AND name='~A' ORDER BY name;"
                                                    (shell-sql-escape-literal arg))
                                            mode)))
                        ((string= cmd ".mode")
                         (if (string= arg "")
                             (progn
                               (format *standard-output* "~A~%" (string-downcase (symbol-name mode)))
                               (finish-output *standard-output*))
                             (let ((kw (shell-mode-keyword arg)))
                               (if kw
                                   (setq mode kw)
                                   (progn
                                     (format *error-output* "Error: unknown mode '~A' (expected list, tabs, or csv)~%" arg)
                                     (finish-output *error-output*))))))
                        (t
                         (format *error-output* "Error: unknown command '~A' (type .help for help)~%" cmd)
                         (finish-output *error-output*)))))
                   (t
                    (setq buf (if (string= buf "")
                                  trimmed
                                  (concatenate 'string buf " " trimmed)))
                    (when (shell-sql-complete-p buf)
                      (shell-run-sql db buf mode)
                      (setq buf ""))))))))
      (ignore-errors (close-db db)))))

;;;; ---------------------------------------------------------------------------
;;;; Main dispatch
;;;; ---------------------------------------------------------------------------

(defun main ()
  (handler-case
      (let* ((dialect-env (get-env "ASQL_DIALECT"))
             (dialect (if (and dialect-env (> (length dialect-env) 0))
                          (or (parse-dialect-name dialect-env)
                              (progn
                                (format *error-output* "ERROR: unknown ASQL_DIALECT ~S (expected sqlite or pg)~%" dialect-env)
                                (exit-process 2)))
                          :postgres))
             (*sql-dialect* dialect)
             (mode (or (get-env "ASQL_MODE") "eval")))
        (cond
          ((string= mode "version")
           (format t "arterial-sql 0.1.0~%")
           (finish-output)
           (exit-process 0))
          ((string= mode "shell")
           (shell-main)
           (exit-process 0))
          ((string= mode "eval")
           (eval-main)
           (exit-process 0))
          ((string= mode "batch")
           (eval-main)
           (exit-process 0))
          ((string= mode "slt")
           (slt-main)
           (exit-process 0))
          ((string= mode "recover")
           (recover-main))
          ((string= mode "server")
           (run-pgwire-server)
           (exit-process 0))
          (t
           (format *error-output* "ERROR: unknown ASQL_MODE ~S~%" mode)
           (exit-process 2))))
    (sql-unsupported-error (e)
      (format *error-output* "UNSUPPORTED: ~A~%" e)
      (exit-process 3))
    (wal-corrupt-error (e)
      (format *error-output* "CORRUPT: ~A~%" e)
      (exit-process 2))
    (io-error (e)
      (format *error-output* "IO_ERROR: ~A~%" e)
      (exit-process 2))
    (asql-error (e)
      (format *error-output* "ERROR: ~A~%" e)
      (exit-process 1))
    (error (e)
      (format *error-output* "INTERNAL_ERROR: ~A~%" e)
      (exit-process 1))))

(when (get-env "ASQL_MODE")
  (main))
