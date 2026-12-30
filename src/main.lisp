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

(defun slt-read-payload (stream nbytes)
  "Read exactly NBYTES of UTF-8 payload from STREAM as a string."
  (let ((out (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t))
        (got 0))
    (loop while (< got nbytes)
          do (let ((ch (read-char stream nil :eof)))
               (when (eq ch :eof) (return))
               (vector-push-extend ch out)
               (incf got (char-utf8-len ch))))
    (coerce out 'string)))

(defun slt-write-cell (v)
  (cond
    ((sql-null-p v)
     (write-line "NULL" *standard-output*))
    ((sql-blob-p v)
     (format *standard-output* "BLOB ~D~%" (length v))
     (dotimes (i (length v))
       (write-char (code-char (aref v i)) *standard-output*))
     (terpri *standard-output*))
    (t (let* ((s (if (stringp v) v (format-sql-value v)))
              (bytes (string-to-utf8 s)))
         (format *standard-output* "VAL ~D~%" (length bytes))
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
                    (format *standard-output* "ROWS ~D ~D~%"
                            (length rows) (length cols))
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
               ;; consume the trailing newline that terminates the payload
               (read-char in nil :eof)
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
;;;; Main dispatch
;;;; ---------------------------------------------------------------------------

(defun main ()
  (handler-case
      (let ((mode (or (get-env "ASQL_MODE") "eval")))
        (cond
          ((string= mode "version")
           (format t "arterial-sql 0.1.0~%")
           (finish-output)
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
           (error 'sql-unsupported-error :message "pgwire server not yet implemented (M4)"))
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
