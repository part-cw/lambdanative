#|
LambdaNative - a cross-platform Scheme framework
Copyright (c) 2009-2026, University of British Columbia
All rights reserved.

Redistribution and use in source and binary forms, with or
without modification, are permitted provided that the
following conditions are met:

* Redistributions of source code must retain the above
copyright notice, this list of conditions and the following
disclaimer.

* Redistributions in binary form must reproduce the above
copyright notice, this list of conditions and the following
disclaimer in the documentation and/or other materials
provided with the distribution.

* Neither the name of the University of British Columbia nor
the names of its contributors may be used to endorse or
promote products derived from this software without specific
prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND
CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES,
INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF
MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR
CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION)
HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR
OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
|#

;; read and write bindings for the libzip archive library

(define zip:debuglevel 0)
(define (zip:log level . x)
   (if (>= zip:debuglevel level) (apply log-system (append (list "zip: ") x))))

(c-declare  #<<end-of-c-declare

#include <stdlib.h>
#include <string.h>
#include <zip.h>

end-of-c-declare
)

(define ZIP_CHECKCONS ((c-lambda () int "___result = ZIP_CHECKCONS;")))
(define ZIP_CREATE ((c-lambda () int "___result = ZIP_CREATE;")))
(define ZIP_EXCL ((c-lambda () int "___result = ZIP_EXCL;")))
(define ZIP_TRUNCATE ((c-lambda () int "___result = ZIP_TRUNCATE;")))

(define ZIP_ER_EOF ((c-lambda () int "___result = ZIP_ER_EOF;")))
(define ZIP_ER_INTERNAL ((c-lambda () int "___result = ZIP_ER_INTERNAL;")))
(define ZIP_ER_INVAL ((c-lambda () int "___result = ZIP_ER_INVAL;")))
(define ZIP_ER_MEMORY ((c-lambda () int "___result = ZIP_ER_MEMORY;")))
(define ZIP_ER_NOZIP ((c-lambda () int "___result = ZIP_ER_NOZIP;")))
(define ZIP_ER_READ ((c-lambda () int "___result = ZIP_ER_READ;")))
(define ZIP_ER_RENAME ((c-lambda () int "___result = ZIP_ER_RENAME;")))
(define ZIP_ER_SEEK ((c-lambda () int "___result = ZIP_ER_SEEK;")))
(define ZIP_ER_TMPOPEN ((c-lambda () int "___result = ZIP_ER_TMPOPEN;")))
(define ZIP_ER_WRITE ((c-lambda () int "___result = ZIP_ER_WRITE;")))
(define ZIP_ER_ZLIB ((c-lambda () int "___result = ZIP_ER_ZLIB;")))

(define ZIP_FL_NOCASE ((c-lambda () int "___result = ZIP_FL_NOCASE;")))
(define ZIP_FL_NODIR ((c-lambda () int "___result = ZIP_FL_NODIR;")))
(define ZIP_FL_ENC_RAW ((c-lambda () int "___result = ZIP_FL_ENC_RAW;")))
(define ZIP_FL_ENC_GUESS ((c-lambda () int "___result = ZIP_FL_ENC_GUESS;")))
(define ZIP_FL_ENC_STRICT ((c-lambda () int "___result = ZIP_FL_ENC_STRICT;")))

(define ZIP_FL_COMPRESSED ((c-lambda () int "___result = ZIP_FL_COMPRESSED;")))
(define ZIP_FL_UNCHANGED ((c-lambda () int "___result = ZIP_FL_UNCHANGED;")))

;;(define ZIP_ ((c-lambda () int "___result = ZIP_;")))

(define zip-open (c-lambda (char-string int) (pointer void) "___result=zip_open(___arg1,___arg2,0);"))

(define zip-get-num-entries (c-lambda ((pointer void) int) int64 "zip_get_num_entries"))

(define zip-name-locate (c-lambda ((pointer void) char-string int) int64 "zip_name_locate")) 
(define zip-get-name (c-lambda ((pointer void) unsigned-int64 int) char-string "zip_get_name"))

(define zip-fopen (c-lambda ((pointer void) char-string int) (pointer void) "zip_fopen"))
(define zip-fopen-index (c-lambda ((pointer void) unsigned-int64 int) (pointer void) "zip_fopen_index"))

(define (zip-fread ptr u8v)
  (let ((u8len (u8vector-length u8v)))
    ((c-lambda ((pointer void) scheme-object unsigned-int64) int
       "___result=zip_fread(___arg1,___CAST(void*,___BODY_AS(___arg2,___tSUBTYPED)),___arg3);") ptr u8v u8len)))

(define zip-fclose (c-lambda ((pointer void)) int "zip_fclose"))

(define zip-close (c-lambda ((pointer void)) int "zip_close"))
(define zip-discard (c-lambda ((pointer void)) void "zip_discard"))

(define ZIP_FL_OVERWRITE ((c-lambda () int "___result = ZIP_FL_OVERWRITE;")))
(define ZIP_FL_ENC_UTF_8 ((c-lambda () int "___result = ZIP_FL_ENC_UTF_8;")))

(define zip-source-file
  (c-lambda ((pointer void) char-string int64 int64) (pointer void)
    "___result = zip_source_file((zip_t*)___arg1, ___arg2, ___arg3, ___arg4);"))

(define (zip-source-buffer zh u8v)
  (let ((u8len (u8vector-length u8v)))
    ((c-lambda ((pointer void) scheme-object unsigned-int64) (pointer void)
       "void *buf = malloc(___arg3 > 0 ? ___arg3 : 1);
        if (buf && ___arg3 > 0) memcpy(buf, ___BODY_AS(___arg2, ___tSUBTYPED), ___arg3);
        ___result = buf ? zip_source_buffer((zip_t*)___arg1, buf, ___arg3, 1) : NULL;
        if (!___result && buf) free(buf);")
     zh u8v u8len)))

(define zip-source-free
  (c-lambda ((pointer void)) void "zip_source_free((zip_source_t*)___arg1);"))

(define zip-file-add
  (c-lambda ((pointer void) char-string (pointer void) int) int64
    "___result = zip_file_add((zip_t*)___arg1, ___arg2, (zip_source_t*)___arg3, ___arg4);"))

(define zip-dir-add
  (c-lambda ((pointer void) char-string int) int64
    "___result = zip_dir_add((zip_t*)___arg1, ___arg2, ___arg3);"))

(define zip-delete
  (c-lambda ((pointer void) unsigned-int64) int
    "___result = zip_delete((zip_t*)___arg1, ___arg2);"))

(define (zip-dir zipfile)
  (let* ((zh (zip-open zipfile 0))
         (n (zip-get-num-entries zh ZIP_FL_UNCHANGED))
         (lst (let loop ((i 0)(res '()))
           (if (= i n) res (loop (fx+ i 1) (append res (list (zip-get-name zh i 
             (bitwise-ior ZIP_FL_UNCHANGED ZIP_FL_ENC_RAW)))))))))
    (zip-close zh) lst))

(define (zipentry->u8vector zipfile filename)
  (let* ((zh (zip-open zipfile 0))
         (entry (zip-name-locate zh filename ZIP_FL_ENC_RAW))
         (buffer (make-u8vector 100000))
         (fh (if (>= entry 0) (zip-fopen-index zh entry 0) #f)))
  (if fh
    (let loop ((res (u8vector)))
      (let ((n_read (zip-fread fh buffer)))
        (if (<= n_read 0) (begin (zip-fclose fh) (zip-close zh) res)
          (loop (u8vector-append res (subu8vector buffer 0 n_read)))))) #f)))

(define (zipentry->file zipfile zipfilename . dstfile)
  (let* ((dst (if (= (length dstfile) 1) (car dstfile)
           (string-append (system-directory) (system-pathseparator) zipfilename)))
         (data (zipentry->u8vector zipfile zipfilename))
         (datalen (if data (u8vector-length data) #f)))
    (if data (begin (with-output-to-file dst (lambda ()
        (write-subu8vector data 0 datalen))) #t) #f)))

(define (zip:normalize-arcname path)
  (let* ((slashed (list->string (map (lambda (c) (if (char=? c #\\) #\/ c)) (string->list path))))
         (len (string-length slashed)))
    (let loop ((i 0))
      (if (and (< i len) (char=? (string-ref slashed i) #\/))
        (loop (+ i 1))
        (substring slashed i len)))))

(define (file->zip zipfile srcfile . arcname)
  (if (not (file-exists? srcfile)) #f
    (let* ((name (zip:normalize-arcname (if (= (length arcname) 1) (car arcname) (path-strip-directory srcfile))))
           (zh (zip-open zipfile ZIP_CREATE)))
      (if (not zh) #f
        (let ((zs (zip-source-file zh srcfile 0 -1)))
          (if (not zs)
            (begin (zip-discard zh) #f)
            (let ((idx (zip-file-add zh name zs (bitwise-ior ZIP_FL_OVERWRITE ZIP_FL_ENC_UTF_8))))
              (if (< idx 0)
                (begin (zip-source-free zs) (zip-discard zh) #f)
                (= (zip-close zh) 0)))))))))

(define (u8vector->zip zipfile u8v arcname)
  (let* ((name (zip:normalize-arcname arcname))
         (zh (zip-open zipfile ZIP_CREATE)))
    (if (not zh) #f
      (let ((zs (zip-source-buffer zh u8v)))
        (if (not zs)
          (begin (zip-discard zh) #f)
          (let ((idx (zip-file-add zh name zs (bitwise-ior ZIP_FL_OVERWRITE ZIP_FL_ENC_UTF_8))))
            (if (< idx 0)
              (begin (zip-source-free zs) (zip-discard zh) #f)
              (= (zip-close zh) 0))))))))

(define (zip-list->zip zipfile filelist)
  (let ((zh (zip-open zipfile ZIP_CREATE)))
    (if (not zh) #f
      (let loop ((items filelist))
        (if (null? items)
          (= (zip-close zh) 0)
          (let* ((item (car items))
                 (src (if (pair? item) (car item) item))
                 (dst (zip:normalize-arcname (if (pair? item) (cdr item) (path-strip-directory src)))))
            (if (not (file-exists? src))
              (begin (zip-discard zh) #f)
              (let ((zs (zip-source-file zh src 0 -1)))
                (if (not zs)
                  (begin (zip-discard zh) #f)
                  (let ((idx (zip-file-add zh dst zs (bitwise-ior ZIP_FL_OVERWRITE ZIP_FL_ENC_UTF_8))))
                    (if (< idx 0)
                      (begin (zip-source-free zs) (zip-discard zh) #f)
                      (loop (cdr items)))))))))))))

(define (dir->zip zipfile srcdir . prefix)
  (if (not (file-exists? srcdir)) #f
    (let* ((base (if (and (= (length prefix) 1) (string? (car prefix)) (> (string-length (car prefix)) 0))
             (string-append (zip:normalize-arcname (car prefix)) "/")
             ""))
           (zh (zip-open zipfile ZIP_CREATE)))
      (if (not zh) #f
        (let ((ok (let walk ((curdir srcdir) (arcdir base))
          (let loop ((entries (directory-files curdir)))
            (if (null? entries) #t
              (let* ((entry (car entries))
                     (fullpath (string-append curdir (system-pathseparator) entry))
                     (arcname (zip:normalize-arcname (string-append arcdir entry))))
                (if (eq? (file-type fullpath) 'directory)
                  (begin
                    (zip-dir-add zh arcname ZIP_FL_ENC_UTF_8)
                    (if (walk fullpath (string-append arcname "/"))
                      (loop (cdr entries))
                      #f))
                  (let ((zs (zip-source-file zh fullpath 0 -1)))
                    (if (not zs) #f
                      (let ((idx (zip-file-add zh arcname zs (bitwise-ior ZIP_FL_OVERWRITE ZIP_FL_ENC_UTF_8))))
                        (if (< idx 0)
                          (begin (zip-source-free zs) #f)
                          (loop (cdr entries))
                        )))))))))))
          (if ok (= (zip-close zh) 0) (begin (zip-discard zh) #f)))))))

;; unit test
(define zip:test-archive
  '#u8(80 75 3 4 10 0 0 0 0 0 206 96 204 70 42 136 95 80 8 0 0 0 8 0 0 0 6 0 28 0
    116 101 115 116 109 101 85 84 9 0 3 179 45 123 85 179 45 123 85 117 120 11 0 1 4
    245 1 0 0 4 20 0 0 0 84 69 83 84 32 77 69 10 80 75 1 2 30 3 10 0 0 0 0 0 206 96
    204 70 42 136 95 80 8 0 0 0 8 0 0 0 6 0 24 0 0 0 0 0 1 0 0 0 164 129 0 0 0 0 116
    101 115 116 109 101 85 84 5 0 3 179 45 123 85 117 120 11 0 1 4 245 1 0 0 4 20 0 0
    0 80 75 5 6 0 0 0 0 1 0 1 0 76 0 0 0 72 0 0 0 0 0))

(unit-test "zip" "list and read entries from an archive"
  (lambda ()
    (let* ((testzip (string-append (system-directory) (system-pathseparator) "zip-unittest.zip"))
           (testfile (string-append (system-directory) (system-pathseparator) "zip-unittest.txt")))
      (if (file-exists? testzip) (delete-file testzip))
      (if (file-exists? testfile) (delete-file testfile))
      (with-output-to-file testzip
        (lambda () (write-subu8vector zip:test-archive 0 (u8vector-length zip:test-archive))))
      (let* ((entries (zip-dir testzip))
             (data (zipentry->u8vector testzip "testme"))
             (extracted (and (zipentry->file testzip "testme" testfile)
                             (file-exists? testfile)))
             (filedata (if extracted
                           (with-input-from-file testfile (lambda () (read-line)))
                           #f))
             (result (and (equal? entries '("testme"))
                          (equal? data (string->u8vector "TEST ME\n"))
                          extracted
                          (equal? filedata "TEST ME"))))
        (if (file-exists? testzip) (delete-file testzip))
        (if (file-exists? testfile) (delete-file testfile))
        result))))

(unit-test "zip-write" "create and update zip archives from files, buffers, and directories"
  (lambda ()
    (let* ((sep (system-pathseparator))
           (root (system-directory))
           (testzip (string-append root sep "zip-write-test.zip"))
           (srcdir (string-append root sep "zip-write-src"))
           (subdir (string-append srcdir sep "sub"))
           (file1 (string-append srcdir sep "hello.txt"))
           (file2 (string-append subdir sep "nested.txt")))
      (if (file-exists? testzip) (delete-file testzip))
      (if (file-exists? file2) (delete-file file2))
      (if (file-exists? subdir) (delete-directory subdir))
      (if (file-exists? file1) (delete-file file1))
      (if (file-exists? srcdir) (delete-directory srcdir))
      (create-directory srcdir)
      (create-directory subdir)
      (with-output-to-file file1 (lambda () (display "hello world")))
      (with-output-to-file file2 (lambda () (display "nested data")))
      (let* ((ok-dir (dir->zip testzip srcdir))
             (ok-buf (u8vector->zip testzip (string->u8vector "from-buf") "buf.txt"))
             (entries (zip-dir testzip))
             (d1 (zipentry->u8vector testzip "hello.txt"))
             (d2 (zipentry->u8vector testzip "sub/nested.txt"))
             (d3 (zipentry->u8vector testzip "buf.txt"))
             (result (and ok-dir ok-buf
                       (member "hello.txt" entries)
                       (member "sub/nested.txt" entries)
                       (member "buf.txt" entries)
                       (equal? d1 (string->u8vector "hello world"))
                       (equal? d2 (string->u8vector "nested data"))
                       (equal? d3 (string->u8vector "from-buf")))))
        (if (file-exists? testzip) (delete-file testzip))
        (if (file-exists? file2) (delete-file file2))
        (if (file-exists? subdir) (delete-directory subdir))
        (if (file-exists? file1) (delete-file file1))
        (if (file-exists? srcdir) (delete-directory srcdir))
        result
      )
    )
  ))

(unit-test "zip-file-and-buffer" "add and overwrite files and buffers in an archive"
  (lambda ()
    (let* ((sep (system-pathseparator))
           (root (system-directory))
           (testzip (string-append root sep "zip-fb-test.zip"))
           (srcfile (string-append root sep "zip-fb-src.txt")))
      (if (file-exists? testzip) (delete-file testzip))
      (if (file-exists? srcfile) (delete-file srcfile))
      (with-output-to-file srcfile (lambda () (display "v1")))
      (let* ((ok1 (file->zip testzip srcfile))
             (ok2 (file->zip testzip srcfile "custom/renamed.txt"))
             (ok3 (u8vector->zip testzip (string->u8vector "buf-v1") "mem.bin"))
             (ok4 (u8vector->zip testzip (string->u8vector "buf-v2") "mem.bin"))
             (entries (zip-dir testzip))
             (d1 (zipentry->u8vector testzip "zip-fb-src.txt"))
             (d2 (zipentry->u8vector testzip "custom/renamed.txt"))
             (d3 (zipentry->u8vector testzip "mem.bin"))
             (result (and ok1 ok2 ok3 ok4
                          (= (length entries) 3)
                          (equal? d1 (string->u8vector "v1"))
                          (equal? d2 (string->u8vector "v1"))
                          (equal? d3 (string->u8vector "buf-v2")))))
        (if (file-exists? testzip) (delete-file testzip))
        (if (file-exists? srcfile) (delete-file srcfile))
        result))))

(unit-test "zip-list-and-dir" "archive file lists and recursive directories"
  (lambda ()
    (let* ((sep (system-pathseparator))
           (root (system-directory))
           (listzip (string-append root sep "zip-list-test.zip"))
           (dirzip (string-append root sep "zip-dir-test.zip"))
           (srcdir (string-append root sep "zip-dir-src"))
           (subdir (string-append srcdir sep "nested"))
           (f1 (string-append srcdir sep "a.txt"))
           (f2 (string-append subdir sep "b.txt")))
      (for-each (lambda (p) (if (file-exists? p) (delete-file p))) (list listzip dirzip f2 f1))
      (if (file-exists? subdir) (delete-directory subdir))
      (if (file-exists? srcdir) (delete-directory srcdir))
      (create-directory srcdir)
      (create-directory subdir)
      (with-output-to-file f1 (lambda () (display "alpha")))
      (with-output-to-file f2 (lambda () (display "beta")))
      (let* ((ok-list (zip-list->zip listzip (list f1 (cons f2 "deep/b.txt"))))
             (ok-dir (dir->zip dirzip srcdir "pkg"))
             (r-list (and ok-list
                          (equal? (zipentry->u8vector listzip "a.txt") (string->u8vector "alpha"))
                          (equal? (zipentry->u8vector listzip "deep/b.txt") (string->u8vector "beta"))))
             (r-dir (and ok-dir
                         (equal? (zipentry->u8vector dirzip "pkg/a.txt") (string->u8vector "alpha"))
                         (equal? (zipentry->u8vector dirzip "pkg/nested/b.txt") (string->u8vector "beta")))))
        (for-each (lambda (p) (if (file-exists? p) (delete-file p))) (list listzip dirzip f2 f1))
        (if (file-exists? subdir) (delete-directory subdir))
        (if (file-exists? srcdir) (delete-directory srcdir))
        (and r-list r-dir)))))

;; eof
