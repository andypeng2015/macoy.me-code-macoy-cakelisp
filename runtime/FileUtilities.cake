(c-import "<stdio.h>" "<string.h>" "<assert.h>" "<malloc.h>"
          ;; FILE*, bool TODO: How can I remove this from header?
          &with-decls "<stdio.h>" "<stdbool.h>")

(c-preprocessor-define MAX_PATH_LENGTH 1024)

(comptime-cond
 ('Unix
  (c-preprocessor-define __USE_XOPEN_EXTENDED) ;; for realpath to return (addr char), strdup
  (c-import "<stdlib.h>" "<libgen.h>" "<string.h>")
  (declare-extern-function realpath
      (path (addr (const char))
       resolved_path (addr char)
       &return (addr char))))
 ('Windows
  (c-preprocessor-define WIN32_LEAN_AND_MEAN)
  (c-import "<windows.h>" "<stdlib.h>" "<fileapi.h>"))
 (true
  ;; If you're hitting this, you may need to port this over to whatever new platform you are on
  (comptime-error
   "This module requires platform-specific code. Please define your platform before importing" \
   " this module, e.g.: (comptime-define-symbol 'Unix). Supported platforms: 'Unix, 'Windows")))

(defun path-convert-to-forward-slashes (path-str (addr char))
  (each-char-in-string path-str current-char
	(when (= (deref current-char) '\\')
	  (set (deref current-char) '/'))))

(defun path-convert-to-backward-slashes (path-str (addr char))
  (each-char-in-string path-str current-char
	(when (= (deref current-char) '/')
	  (set (deref current-char) '\\'))))

;; Converts to forward slashes!
(defun make-absolute-path-allocated (fromDirectory (addr (const char)) filePath (addr (const char))
                                     &return (addr char))
  (comptime-cond
   ('Unix
	;; Second condition allows for absolute paths
	(if (and fromDirectory (!= (at 0 filePath) '/'))
        (scope
		 (var relativePath (array MAX_PATH_LENGTH char) (array 0))
		 (safe-string-print relativePath (sizeof relativePath) "%s/%s" fromDirectory filePath)
		 (return (realpath relativePath null)))
        (scope
		 ;; The path will be relative to the binary's working directory
		 (return (realpath filePath null)))))
   ('Windows
	(var absolutePath (addr char) (type-cast (malloc MAX_PATH_LENGTH) (addr char)))
	(var isValid bool false)
	(if fromDirectory
        (scope
		 (var relativePath (array MAX_PATH_LENGTH char) (array 0))
		 (safe-string-print relativePath (sizeof relativePath) "%s/%s" fromDirectory filePath)
		 (set isValid (_fullpath absolutePath relativePath MAX_PATH_LENGTH)))
		(set isValid (_fullpath absolutePath filePath MAX_PATH_LENGTH)))

	(unless isValid
	  (free absolutePath)
	  (return null))

    ;; Save the user from a whole lot of complexity by keeping slashes consistent with Unix style
    ;; Note that this means you may need to convert back to backslashes in some cases
    (path-convert-to-forward-slashes absolutePath)
	(return absolutePath))
   (true
    (comptime-error "Need to be able to normalize path on this platform")
	(return null))))

;; Expects: forward slash path. Returns: forward slash path
(defun get-directory-from-path (path (addr (const char)) bufferOut (addr char) bufferSize int)
  (comptime-cond
   ('Unix
    (declare-extern-function strdup (str (addr (const char)) &return (addr char)))
	(var pathCopy (addr char) (string-duplicate path))
	(var dirName (addr (const char)) (dirname pathCopy))
	(safe-string-print bufferOut bufferSize "%s" dirName)
	(free pathCopy))
   ('Windows
    (var converted-path (array MAX_PATH_LENGTH char) (array 0))
    (var num-printed size_t
	  (snprintf converted-path (sizeof converted-path) "%s" path))
	(when (= (at (- num-printed 1) converted-path) '/')
	  (set (at (- num-printed 1) converted-path) 0))
    (path-convert-to-backward-slashes converted-path)

	(var drive (array 4 char))
	(var dir (array MAX_PATH_LENGTH char))
	(var filename (array 256 char) (array 0))
	(var extension (array 256 char) (array 0))
	(_splitpath_s converted-path drive (sizeof drive) dir (sizeof dir)
	              filename (sizeof filename)
	              extension (sizeof extension))
	(_makepath_s bufferOut bufferSize drive dir
                 null ;; fname
	             null) ;; extension

    (path-convert-to-forward-slashes bufferOut)

    ;; Remove trailing slash to match dirname
    (var bufferOut-length size_t (strlen bufferOut))
    (when (and (> bufferOut-length 1)
               (= (at (- bufferOut-length 1) bufferOut) '/'))
	  (set (at (- bufferOut-length 1) bufferOut) 0)))
   (true
    (comptime-error "Need to be able to strip path on this platform"))))

(defun get-filename-from-path
    (path-to-file (addr (const char))
     &return (addr (const char)))
  (var start-filename (addr (const char)) path-to-file)
  ;; We traverse forwards because going in reverse would require taking the string's length anyways
  (each-char-in-string-const path-to-file current-char
    (when (or (= (deref current-char) '/')
              (= (deref current-char) '\\'))
      (set start-filename (+ current-char 1))))
  (return start-filename))

(defmacro safe-string-print (buffer any size any
                             format string &rest args any)
  (tokenize-push output
   (scope
    (var num-printed int (snprintf (token-splice buffer size format)
                                   (token-splice-rest args tokens)))
    (set (at num-printed (token-splice buffer)) '\0')))
 (return true))

(defmacro string-duplicate (string-to-dup any)
  (comptime-cond
   ('Unix
    (tokenize-push output
                   (strdup (token-splice string-to-dup))))
   ('Windows
    (tokenize-push output
                   (_strdup (token-splice string-to-dup)))))
  (return true))

(comptime-cond
 ('Unix
  (c-import "<unistd.h>")))

(defun file-exists (filename (addr (const char)) &return bool)
  (comptime-cond
   ('Unix
    (return (!= -1 (access filename F_OK))))
   ('Windows
	(return (!= (GetFileAttributes filename) INVALID_FILE_ATTRIBUTES))))
  (return false))

(defun read-file-into-memory-ex (in-file (addr FILE)
                                 ;; If file is larger than this, quit early
                                 ;; This allows the program to decide to handle large files differently
                                 ;; Pass 0 for no max
                                 maximum-size size_t
                                 size-out (addr size_t)
                                 &return (addr char))
  (fseek in-file 0 SEEK_END)
  (set (deref size-out) (ftell in-file))
  (rewind in-file)
  (when (and maximum-size (> (deref size-out) maximum-size))
    (return null))
  (var-cast-to out-buffer (addr char) (malloc (+ 1 (deref size-out))))
  (unless (= 1 (fread out-buffer (deref size-out) 1 in-file))
    (return null))
  (set (at (deref size-out) out-buffer) 0)
  (return out-buffer))

;; Returns out-buffer if data fits, null if buffer is too small
(defun read-file-into-buffer-ex (in-file (addr FILE)
                                 out-buffer (addr char)
                                 ;; If file is larger than this, quit early
                                 ;; This allows the program to decide to handle large files differently
                                 ;; Pass 0 for no max
                                 maximum-size size_t
                                 size-out (addr size_t)
                                 &return (addr char))
  (fseek in-file 0 SEEK_END)
  (set (deref size-out) (ftell in-file))
  (rewind in-file)
  (when (and maximum-size (> (deref size-out) maximum-size))
    (return null))
  (unless (= 1 (fread out-buffer (deref size-out) 1 in-file))
    (return null))
  (return out-buffer))

;; TODO: Windows CreateFile version of this
(defun read-file-into-memory (in-file (addr FILE) &return (addr char))
  (var file-size size_t)
  (return (read-file-into-memory-ex in-file 0 (addr file-size))))

;; Useful when you know exactly how large the file should be
(defun open-read-file-into-buffer (filename (addr (const char))
                                   buffer (addr void)
                                   buffer-size size_t
                                   &return bool)
  (if-open-file-scoped filename "rb" in-file
    (scope
     ;; Necessary because if we return right away our deferred close will close the file before we read!
     (var result int (fread buffer buffer-size 1 in-file))
     (return (= 1 result)))
    (scope
     (return false))))

(defun open-read-variable-length-file-into-buffer
    (filename (addr (const char))
     buffer (addr void)
     max-buffer-size size_t
     result-size (addr size_t)
     &return bool)
  (if-open-file-scoped filename "rb" in-file
    (scope
     (var result (addr char) (read-file-into-buffer-ex in-file buffer max-buffer-size result-size))
     (return (!= result null)))
    (scope
     (return false))))

(defun write-to-file (filename (addr (const char))
                      buffer (addr (const void))
                      buffer-size size_t
                      &return bool)
  (if-open-file-scoped filename "wb" out-file
    (scope
     ;; Necessary because if we return right away our deferred close will close the file before we write!
     (var result int (fwrite buffer buffer-size 1 out-file))
     (return (= 1 result)))
    (scope
     (return false))))

(defun open-read-file-into-heap (filename (addr (const char))
                                 ;; Pass 0 for no max
                                 maximum-size size_t
                                 file-size-out (addr size_t)
                                 &return (addr char))
  (if-open-file-scoped filename "rb" in-file
    (scope
     ;; Necessary because if we return right away our deferred close will close the file before we read!
     (var result (addr char) (read-file-into-memory-ex in-file maximum-size file-size-out))
     (return result))
    (scope
     (return null))))

(defun write-string (out-file (addr FILE) out-string (addr (const char)))
  (var string-length size_t (strlen out-string))
  ;; (fprintf stderr "%s has length %d\n" out-string (type-cast string-length int))
  (fwrite (addr string-length) (sizeof string-length) 1 out-file)
  (fwrite out-string string-length 1 out-file))

(defun read-string
    (in-file (addr FILE)
     out-string-buffer (addr char)
     out-string-buffer-length size_t
     &return bool)
  (var string-length size_t 0)
  (unless (= 1 (fread (addr string-length) (sizeof string-length) 1 in-file))
    (return false))
  ;; (fprintf stderr "Next string has length %d\n" (type-cast string-length int))
  (assert (<= string-length out-string-buffer-length))
  (unless (= 1 (fread out-string-buffer string-length 1 in-file))
    (return false))
  (return true))

;; Plain old data with a known size
(defmacro write-pod (item any out-file any)
  (tokenize-push output
    (fwrite (addr (token-splice item)) (sizeof (token-splice item)) 1 (token-splice out-file)))
  (return true))

(defmacro read-pod (item any in-file any)
  (tokenize-push output
    (fread (addr (token-splice item)) (sizeof (token-splice item)) 1 (token-splice in-file)))
  (return true))

;; Automatically closes the file when exited
;; Note that the on-failure-block is intentionally not optional to encourage error handling
(defmacro if-open-file-scoped (filename any flags string file-pointer-name symbol
                               on-success-block array on-failure-block array)
  (tokenize-push output
    (scope
     (var (token-splice file-pointer-name) (addr FILE)
       (fopen (token-splice filename) (token-splice flags)))
     (if (token-splice file-pointer-name)
         (scope
          ;; We need defer in case the user returns out of this block etc.
          (defer (fclose (token-splice file-pointer-name)))
          (token-splice on-success-block))
         (scope
          (token-splice on-failure-block)))))
  (return true))

(defun copy-file
    (from (addr (const char))
     to (addr (const char))
     &return bool)
  (if-open-file-scoped from "rb" in-file
    (scope
     (if-open-file-scoped to "wb" out-file
       (scope
        (var buffer (array 4096 char) (array 0))
        (while 1
          (var num-read size_t (fread buffer 1 (sizeof buffer) in-file))
          (unless num-read
            (break))
          (unless (= num-read (fwrite buffer 1 num-read out-file))
            (return false))))
       (scope
        (return false))))
    (scope
     (return false)))
  (return true))

(comptime-cond
 ('Unix
  (c-import "<dirent.h>" "<errno.h>" "<sys/stat.h>" "<assert.h>")))

(defun make-directory (path (addr (const char)) &return bool)
  (comptime-cond
   ('Unix
	(when (= -1 (mkdir path 0755))
	  ;; We don't care about EEXIST, we just want the dir
	  (when (!= errno EEXIST)
		(perror "make-directory: ")
        (return false))))
   ('Windows
	(unless (CreateDirectory path null)
	  (when (!= (GetLastError) ERROR_ALREADY_EXISTS)
		(fprintf stderr "make-directory failed to make %s" path)
		(return false))))
   (true
    (comptime-error "Need to be able to make directories on this platform")))
  (return true))

(defstruct file-entry-details
  path (addr char)
  entry-name (addr (const char))
  size size_t
  modified-time-ms (long (long int))
  is-directory bool ;; TODO: Use flags to save space
  can-read bool)

(comptime-cond
 ('Unix
  ;; Generally, os-agnostic-entry-variable should be used because it papers over OS differences
  (defmacro each-entry-in-directory (start-directory-name any os-directory-variable symbol
                                     os-entry-variable symbol os-agnostic-entry-variable symbol
                                     entry-full-path-variable symbol
                                     on-error array
                                     body array)
    (tokenize-push output
      (var (token-splice os-directory-variable) (addr DIR)
        (opendir (token-splice start-directory-name)))
      (defer (closedir (token-splice os-directory-variable)))
      (var (token-splice os-agnostic-entry-variable) file-entry-details (array 0))
      (if (token-splice os-directory-variable)
          (scope
           (var (token-splice entry-full-path-variable) (array 2048 char) (array 0))
           (c-for (var (token-splice os-entry-variable) (addr (struct dirent))
                    (readdir (token-splice os-directory-variable)))
               (token-splice os-entry-variable)
               (set (token-splice os-entry-variable) (readdir (token-splice os-directory-variable)))
             ;; Filter current dir and parent dir
             (when (or (= 0 (strcmp (path (token-splice os-entry-variable) > d_name) ".."))
                       (= 0 (strcmp (path (token-splice os-entry-variable) > d_name) ".")))
               (continue))
             (snprintf (token-splice entry-full-path-variable)
                       (sizeof (token-splice entry-full-path-variable))
                       "%s/%s" (token-splice start-directory-name)
                       (path (token-splice os-entry-variable) > d_name))
             (var entry-stat-details (struct stat))
             ;; Use lstat to treat symlinks as files
	         (when (and (= -1 (lstat (token-splice entry-full-path-variable) (addr entry-stat-details)))
                        (!= errno ENOENT))
		       (token-splice on-error)
               (continue))
             (set-fields (token-splice os-agnostic-entry-variable)
               path (token-splice entry-full-path-variable)
               entry-name (path (token-splice os-entry-variable) > d_name)
               is-directory (S_ISDIR (field entry-stat-details st_mode))
               size (field entry-stat-details st_size)
               can-read (bit-and (field entry-stat-details st_mode) S_IROTH)
               modified-time-ms (* (field entry-stat-details st_mtime)
                                   ;; seconds to milliseconds
                                   1000))
             (token-splice body)))
          (token-splice on-error)))
    (return true)))
 ('Windows
  (defmacro each-entry-in-directory (start-directory-name any os-directory-variable symbol
                                     os-entry-variable symbol os-agnostic-entry-variable symbol
                                     entry-full-path-variable symbol
                                     on-error array
                                     body array)
    (tokenize-push output
      (scope
       (var search-directory-path (array 1024 char) (array 0))
       ;; Required by FindFirstFile; see https://docs.microsoft.com/en-us/windows/win32/fileio/listing-the-files-in-a-directory
       (snprintf search-directory-path (sizeof search-directory-path) "%s/*" (token-splice start-directory-name))
       (var directory-name-length size_t (strlen (token-splice start-directory-name)))
       (var has-slash bool (= (at (- directory-name-length 1) (token-splice start-directory-name)) '/'))
       (var (token-splice os-directory-variable) WIN32_FIND_DATA)
       (var find-handle HANDLE
         (FindFirstFile search-directory-path (addr (token-splice os-directory-variable))))
       (defer (FindClose find-handle))
       (var (token-splice os-agnostic-entry-variable) file-entry-details (array 0))
       (if (!= find-handle INVALID_HANDLE_VALUE)
           (scope
            (var (token-splice entry-full-path-variable) (array 2048 char) (array 0))
            (while true
              ;; Filter current dir and parent dir
              ;; Ignore links? Doesn't appear to be necessary, at least not on my system
              (unless (or ;; (bit-and (field find-data dwFileAttributes) FILE_ATTRIBUTE_REPARSE_POINT)
                       (= 0 (strcmp (field (token-splice os-directory-variable) cFileName) ".."))
                       (= 0 (strcmp (field (token-splice os-directory-variable) cFileName) ".")))
                (var is-directory bool (bit-and (field (token-splice os-directory-variable)
                                                       dwFileAttributes)
                                                FILE_ATTRIBUTE_DIRECTORY))
                (snprintf (token-splice entry-full-path-variable)
                          (sizeof (token-splice entry-full-path-variable))
                          "%s%s%s"
                          (token-splice start-directory-name)
				          (? has-slash "" "/")
				          (field (token-splice os-directory-variable) cFileName))
		        (path-convert-to-forward-slashes
                 (token-splice entry-full-path-variable))
                (var file-size LARGE_INTEGER)
                (set (field file-size LowPart)
                     (field (token-splice os-directory-variable) nFileSizeLow))
                (set (field file-size HighPart)
                     (field (token-splice os-directory-variable) nFileSizeHigh))
                (set-fields (token-splice os-agnostic-entry-variable)
                  path (token-splice entry-full-path-variable)
                  entry-name (field (token-splice os-directory-variable) cFileName)
                  is-directory is-directory
                  size (type-cast (field file-size QuadPart) size_t)
                  can-read true ;; <-- Probably not correct
                  modified-time-ms (/ (bit-or (bit-shift-<<
                                               (type-cast (field (token-splice os-directory-variable) ftLastWriteTime dwHighDateTime) (long (long int))) 32)
                                              (type-cast (field (token-splice os-directory-variable) ftLastWriteTime dwLowDateTime) (long (long int))))
                                      ;; 100 nanoseconds to milliseconds
                                      10000LL))
                (token-splice body))

              (unless (FindNextFile find-handle (addr (token-splice os-directory-variable)))
                (break))))
           ;; Note that empty directories will return ERROR_ACCESS_DENIED
           (token-splice on-error))))
    (return true))))

(def-function-signature-global each-entry-in-directory-callback
    (entry (addr file-entry-details)
     entry-was-detailed-successfully bool
     userdata (addr void)))
(defun each-entry-in-directory-call (start-directory-name (addr (const char))
                                     callback each-entry-in-directory-callback
                                     userdata (addr void))
  (each-entry-in-directory
   start-directory-name os-directory os-entry entry entry-full-path
   ;; On error
   (callback (addr entry) false userdata)
   ;; On success
   (scope
    (callback (addr entry) true userdata)
    (when (field entry is-directory)
      ;; TODO: Make an iterative version?
      (each-entry-in-directory-call entry-full-path callback userdata)))))

;; Can't get this compiling without warnings
;; (comptime-cond
;;  ('Windows
;;   (declare-extern-function SetFileAttributesA
;;       (filename (addr (const char))
;;        fileAttributes DWORD
;;        &return BOOL))
;;   (c-preprocessor-define FILE_ATTRIBUTE_READONLY 0x1)
;;   (c-preprocessor-define FILE_ATTRIBUTE_NORMAL 0x80)))

(defun set-file-read-only
    (filename (addr (const char))
     is-read-only bool
     &return bool)
  (comptime-cond
   ('Windows
    (var attributes int (? is-read-only
                           FILE_ATTRIBUTE_READONLY
                           FILE_ATTRIBUTE_NORMAL))
    (return (SetFileAttributesA filename attributes)))
   ('Unix
    (var attributes int (? is-read-only
                           (bit-or S_IRUSR S_IRGRP S_IROTH)
                           (bit-or S_IRUSR S_IWUSR S_IRGRP S_IWGRP S_IROTH S_IWOTH)))
    (return (!= -1 (chmod filename attributes))))))

(ignore ;; For reference
 (defun-local test--load-save ()
   (scope
    (var test-file (addr FILE) (fopen "Test.bin" "wb"))
    (unless test-file
      (return 1))
    (write-string test-file "This is a test string")
    (fclose test-file)

    (var read-file (addr FILE) (fopen "Test.bin" "rb"))
    (unless read-file
      (return 1))
    (var read-buffer (array 256 char) (array 0))
    (read-string read-file read-buffer (sizeof read-buffer))
    (fprintf stderr "Got \"%s\"\n" read-buffer)
    (fclose read-file))))
