#|
LambdaNative - a cross-platform Scheme framework
Copyright (c) 2009-2014, University of British Columbia
Copyright (c) 2026, Benson Muite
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

;; minimal bindings for the pq postgres database client library

(define pq:debuglevel 0)
(define (pq:log level . x)
   (if (>= pq:debuglevel level) (apply log-system (append (list "pq: ") x))))

(c-declare  #<<end-of-c-declare

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include <libpq-fe.h>


end-of-c-declare
)

(c-define-type ExecStatusType int)
(define PGRES_EMPTY_QUERY ((c-lambda () ExecStatusType "___result = PGRES_EMPTY_QUERY;")))
(define PGRES_COMMAND_OK ((c-lambda () ExecStatusType "___result = PGRES_COMMAND_OK;")))
(define PGRES_TUPLES_OK ((c-lambda () ExecStatusType "___result = PGRES_TUPLES_OK;")))
(define PGRES_COPY_OUT ((c-lambda () ExecStatusType "___result = PGRES_COPY_OUT;")))
(define PGRES_COPY_IN ((c-lambda () ExecStatusType "___result = PGRES_COPY_IN;")))
(define PGRES_BAD_RESPONSE ((c-lambda () ExecStatusType "___result = PGRES_BAD_RESPONSE;")))
(define PGRES_NONFATAL_ERROR ((c-lambda () ExecStatusType "___result = PGRES_NONFATAL_ERROR;")))
(define PGRES_FATAL_ERROR ((c-lambda () ExecStatusType "___result = PGRES_FATAL_ERROR;")))
(define PGRES_COPY_BOTH ((c-lambda () ExecStatusType "___result = PGRES_COPY_BOTH;")))
(define PGRES_SINGLE_TUPLE ((c-lambda () ExecStatusType "___result = PGRES_SINGLE_TUPLE;")))
(define PGRES_PIPELINE_SYNC ((c-lambda () ExecStatusType "___result = PGRES_PIPELINE_SYNC;")))
(define PGRES_PIPELINE_ABORTED ((c-lambda () ExecStatusType "___result = PGRES_PIPELINE_ABORTED;")))
(define PGRES_TUPLES_CHUNK ((c-lambda () ExecStatusType "___result = PGRES_TUPLES_CHUNK;")))

(c-define-type ConnStatusType int)
(define CONNECTION_OK ((c-lambda () ConnStatusType "___result = CONNECTION_OK;")))
(define CONNECTION_BAD ((c-lambda () ConnStatusType "___result = CONNECTION_BAD;")))
(define CONNECTION_STARTED ((c-lambda () ConnStatusType "___result = CONNECTION_STARTED;")))
(define CONNECTION_MADE ((c-lambda () ConnStatusType "___result = CONNECTION_MADE;")))
(define CONNECTION_AWAITING_RESPONSE ((c-lambda () ConnStatusType "___result = CONNECTION_AWAITING_RESPONSE;")))
(define CONNECTION_AUTH_OK ((c-lambda () ConnStatusType "___result = CONNECTION_AUTH_OK;")))
(define CONNECTION_SETENV ((c-lambda () ConnStatusType "___result = CONNECTION_SETENV;")))
(define CONNECTION_SSL_STARTUP ((c-lambda () ConnStatusType "___result = CONNECTION_SSL_STARTUP;")))
(define CONNECTION_NEEDED ((c-lambda () ConnStatusType "___result = CONNECTION_NEEDED;")))
(define CONNECTION_CHECK_WRITABLE ((c-lambda () ConnStatusType "___result = CONNECTION_CHECK_WRITABLE;")))
(define CONNECTION_CONSUME ((c-lambda () ConnStatusType "___result = CONNECTION_CONSUME;")))
(define CONNECTION_GSS_STARTUP ((c-lambda () ConnStatusType "___result = CONNECTION_GSS_STARTUP;")))
(define CONNECTION_CHECK_TARGET ((c-lambda () ConnStatusType "___result = CONNECTION_CHECK_TARGET;")))
(define CONNECTION_CHECK_STANDBY ((c-lambda () ConnStatusType "___result = CONNECTION_CHECK_STANDBY;")))
(define CONNECTION_ALLOCATED ((c-lambda () ConnStatusType "___result = CONNECTION_ALLOCATED;")))
(define CONNECTION_AUTHENTICATING ((c-lambda () ConnStatusType "___result = CONNECTION_AUTHENTICATING;")))

(define pq-connect (c-lambda (char-string) (pointer void) "PQconnectdb"))
(define pq-status (c-lambda ((pointer void)) int "PQstatus"))
(define pq-finish (c-lambda ((pointer void)) void "PQfinish"))
(define pq-exec (c-lambda ((pointer void) char-string) (pointer void) "PQexec"))
(define pq-host (c-lambda ((pointer void)) char-string "PQhost"))
(define pq-db (c-lambda ((pointer void)) char-string "PQdb"))
(define pq-port (c-lambda ((pointer void)) char-string "PQport"))
(define pq-clear (c-lambda ((pointer void)) void "PQclear"))
(define pq-get-value (c-lambda ((pointer void) int int) char-string "PQgetvalue"))
(define pq-result-status (c-lambda ((pointer void)) int "PQresultStatus"))
(define pq-res-status (c-lambda (int) char-string "PQresStatus"))
(define pq-error-message (c-lambda ((pointer void)) char-string "PQerrorMessage"))
(define pq-ntuples (c-lambda ((pointer void)) int "PQntuples"))
(define pq-nfields (c-lambda ((pointer void)) int "PQnfields"))
(define pq-fname (c-lambda ((pointer void) int) char-string "PQfname"))
(define pq-get-is-null (c-lambda ((pointer void) int int) bool "PQgetisnull"))


(define (pq-query conn query)
  (pq:log 1 "pq-query " query)
  (let ((result (pq-exec conn query)))
    (if (fx= (pq-result-status result) PGRES_TUPLES_OK)
      (let ((nrows (pq-ntuples result))
	    (ncols (pq-nfields result)))
	(let loop ((j 0)(out '()))
	  (if (fx= j nrows) (begin (pq-clear result) out)
            (loop (fx+ j 1)
                  (let loop2 ((i 0)(row '()))
                    (if (fx= i ncols) (append out (list row))
                      (loop2 (fx+ i 1)
                             (append row (list (pq-get-value result j i))))))))))
      #f)))

;; eof
