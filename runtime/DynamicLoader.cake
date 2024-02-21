;; Dynamically load code from shared objects (.so) or dynamic libraries (.dll)
(c-import "<stdio.h>" "<string.h>" "<stdlib.h>")

(import "FileUtilities.cake")

(comptime-cond
 ('Unix
  (c-import "<dlfcn.h>"))
 ('Windows
  (c-preprocessor-define WIN32_LEAN_AND_MEAN)
  (c-import "<windows.h>"))
 (true
  ;; If you're hitting this, you may need to port this over to whatever new platform you are on
  (comptime-error
   "This module requires platform-specific code. Please define your platform before importing" \
   " this module, e.g.: (comptime-define-symbol 'Unix). Supported platforms: 'Unix, 'Windows")))

(def-type-alias-global dynamic-library-handle (addr void))

(c-preprocessor-define MAX_PATH_LENGTH 1024)

;; allow-global-linking = Allow subsequently loaded libraries to resolve from this library. You do
;;  NOT want this if you intend to reload the library, because it may resolve to the old version
(defun dynamic-library-load
    (library-path (addr (const char))
     allow-global-linking int
     &return dynamic-library-handle)
  (var lib-handle (addr void) null)

  (comptime-cond
   ('Unix
    ;; Clear error
    (dlerror)

    (var absolute-path (addr char)
      (make-absolute-path-allocated null library-path))
    (defer (free absolute-path))

    ;; RTLD_LAZY: Don't look up symbols the shared library needs until it encounters them
    ;; RTLD_GLOBAL: Allow subsequently loaded libraries to resolve from this library
    ;; Note that this requires linking with -Wl,-rpath,. in order to turn up relative path .so files
    (set lib-handle
         (dlopen absolute-path (bit-or RTLD_LAZY (? allow-global-linking RTLD_GLOBAL RTLD_LOCAL))))

    (var error (addr (const char)) (dlerror))
    (when (or (not lib-handle) error)
      (fprintf stderr "DynamicLoader Error:\n%s\n" error)
      (return null)))
   ('Windows
    ;; TODO Clean this up! Only the cakelispBin is necessary I think (need to double check that)
    ;; TODO Clear added dirs after? (RemoveDllDirectory())
    (var absolute-path (addr char)
      (make-absolute-path-allocated null library-path))
    (defer (free absolute-path))
    (var dllDirectory (array MAX_PATH_LENGTH char) (array 0))
    (get-directory-from-path absolute-path dllDirectory (sizeof dllDirectory))
    (path-convert-to-backward-slashes absolute-path)
    (var dll-directory-length size_t (strlen dllDirectory))
    ;; Append the trailing slash for Windows
    (set (at dll-directory-length dllDirectory) '/')
    (set (at (+ 1 dll-directory-length) dllDirectory) 0)
    (path-convert-to-backward-slashes dllDirectory)
    (scope ;; DLL directory
     (var wchars_num int (MultiByteToWideChar CP_UTF8 0 dllDirectory -1 null 0))
     (var wstrDllDirectory (addr wchar_t) (malloc (* (sizeof wchar_t) wchars_num)))
     (defer (free wstrDllDirectory))
     (MultiByteToWideChar CP_UTF8 0 dllDirectory -1 wstrDllDirectory wchars_num)
     (AddDllDirectory wstrDllDirectory))

    ;; When loading cakelisp.lib, it will actually need to find cakelisp.exe for the symbols
    ;; This is only necessary for Cakelisp itself; left here for reference
    ;; (scope ;; Cakelisp directory
    ;;  (var cakelispBinDirectory (addr (const char))
    ;;    (makeAbsolutePath_Allocated null "bin"))
    ;;  (var wchars_num int (MultiByteToWideChar CP_UTF8 0 cakelispBinDirectory -1 null 0))
    ;;  (var wstrDllDirectory (addr wchar_t) (new-array wchars_num wchar_t))
    ;;  (MultiByteToWideChar CP_UTF8 0 cakelispBinDirectory -1 wstrDllDirectory wchars_num)
    ;;  (AddDllDirectory wstrDllDirectory)
    ;;  (free (type-cast cakelispBinDirectory (addr void)))
    ;;  (delete-array wstrDllDirectory))

    (set lib-handle (LoadLibraryEx absolute-path null
                                  (bit-or LOAD_LIBRARY_SEARCH_USER_DIRS
                                          LOAD_LIBRARY_SEARCH_DEFAULT_DIRS)))
    (unless lib-handle
      (fprintf stderr "DynamicLoader Error: Failed to load %s with code %d\n" absolute-path
               (GetLastError))
      (return null))))

  (return lib-handle))

(defun dynamic-library-get-symbol
    (library dynamic-library-handle
     symbol-name (addr (const char))
     &return (addr void))
  (unless library
    (fprintf stderr "DynamicLoader Error: Received empty library handle\n")
    (return null))

  (comptime-cond
   ('Unix
    ;; Clear any existing error before running dlsym
    (var error (addr char) (dlerror))
    (when error
      (fprintf stderr "DynamicLoader Error:\n%s\n" error)
      (return null))

    (var symbol (addr void) (dlsym library symbol-name))

    (set error (dlerror))
    (when error
      (fprintf stderr "DynamicLoader Error:\n%s\n" error)
      (return null))

    (return symbol))
   ('Windows
    (var procedure (addr void)
         (type-cast
          (GetProcAddress (type-cast library HINSTANCE) symbol-name) (addr void)))
    (unless procedure
      (fprintf stderr "DynamicLoader Error:\n%d\n" (GetLastError))
      (return null))
    (return procedure))
   (true
    (return null))))

(defun dynamic-library-close (handle dynamic-library-handle)
  (comptime-cond
   ('Unix
    (dlclose handle))
   ('Windows
    (FreeLibrary (type-cast handle HMODULE)))))

;;
;; Building
;;

(comptime-cond
 ;; Did this weird thing because comptime-cond doesn't have (not)
 ('No-Hot-Reload-Options) ;; Make sure to not touch environment (they only want headers)
 (true
  (comptime-cond
   ('Unix
    ;; dl for dynamic loading
    (add-library-dependency "dl" "pthread")))))
