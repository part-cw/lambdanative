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
;; minimal code for https support
;; This does not support multiple concurrent connections

(c-declare  #<<end-of-c-declare

#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include <unistd.h>
#include <sys/types.h>

#ifndef WIN32
#include <poll.h>
#include <netdb.h>
#include <sys/socket.h>
#include <netinet/in.h>
#endif

#include <openssl/crypto.h>
#include <openssl/ssl.h>
#include <openssl/err.h>
void log_c(char *);

static   int s=0;
static   SSL *ssl=0;
static   SSL_CTX *ctx=0;
static int check_chain=0;
static char chainfile[256];

static int pqc_strict = 0;
static char custom_groups[256] = "";
static char custom_sigalgs[256] = "";

static int httpsclient_set_strict(int strict) {
  pqc_strict = strict ? 1 : 0;
  return 1;
}

static int httpsclient_set_groups(const char *groups) {
  strncpy(custom_groups, groups ? groups : "", 255);
  custom_groups[255] = '\0';
  return 1;
}

static int httpsclient_set_sigalgs(const char *sigalgs) {
  strncpy(custom_sigalgs, sigalgs ? sigalgs : "", 255);
  custom_sigalgs[255] = '\0';
  return 1;
}

#ifdef WIN32
#include <ws2tcpip.h>
#define bzero(a, b) memset(a, 0x0, b)
#define bcopy(a, b, c) memmove(b, a, c)
#endif

static int httpsclient_setchain(char *chain){
  check_chain = 1;
  strncpy (chainfile,chain,255);
  return 1;
}

static int httpsclient_verify_cb(int ok, X509_STORE_CTX *ctx){
  if (ok==0){
    const unsigned char *err= X509_verify_cert_error_string(X509_STORE_CTX_get_error(ctx));
    X509 *err_cert = X509_STORE_CTX_get_current_cert(ctx);
    X509_NAME *subj = X509_get_subject_name(err_cert);
    log_c(X509_NAME_oneline(subj,0,0));
    log_c(err);
  }
  return ok;
}

static int httpsclient_open(char *host, int port, int use_keys, char *cert, char *key, char *pwd){
  int ret,flags;
  struct addrinfo *addr;
  char portstr[6];
  sprintf(portstr,"%d",port);
  if (getaddrinfo(host, portstr, 0, &addr) != 0) {
    return 0;
  }
  if (addr == NULL) { return 0; }

  s = socket(addr->ai_family, SOCK_STREAM, 0);

  #ifndef WIN32
  struct timeval timeout;
  timeout.tv_sec  = 3;
  timeout.tv_usec = 0;
  setsockopt(s, SOL_SOCKET, SO_SNDTIMEO, &timeout, sizeof(timeout));
  #endif

  if (s < 0) { return 0; }
  if (connect(s, addr->ai_addr, (int)addr->ai_addrlen) != 0) {
    if (errno==EINTR) {
      #ifndef WIN32
      // wait for call to complete
      struct pollfd tmp;
      tmp.fd = s;
      tmp.events = POLLOUT;
      int maxretry_ct=200;
      while (maxretry_ct>0 && poll(&tmp,1,-1) == -1) {
        maxretry_ct--;
        if (errno==EINTR) continue;
        return 0;
      }
      #else
      // what are we supposed to do here?
      return 0;
      #endif
    } else { return 0; }
  }
  SSL_load_error_strings();
  OPENSSL_init_ssl(OPENSSL_INIT_LOAD_CONFIG, NULL); //replaces deprecated SSL_library_init
  ctx = SSL_CTX_new(TLS_client_method());
  if ( ctx == NULL ) { return 0; }

  int min_ver = pqc_strict ? TLS1_3_VERSION : TLS1_2_VERSION;
  const char *ciphers13 = pqc_strict ? "TLS_AES_256_GCM_SHA384"
    : "TLS_AES_256_GCM_SHA384:TLS_CHACHA20_POLY1305_SHA256:TLS_AES_128_GCM_SHA256";
  const char *groups = custom_groups[0] ? custom_groups
    : (pqc_strict ? "MLKEM1024:SecP384r1MLKEM1024"
                  : "MLKEM1024:SecP384r1MLKEM1024:X25519MLKEM768:P-384:X25519:P-256");
  const char *sigalgs = custom_sigalgs[0] ? custom_sigalgs
    : (pqc_strict ? "mldsa87:ecdsa_secp384r1_sha384:rsa_pss_rsae_sha384"
                  : "mldsa87:mldsa65:ecdsa_secp384r1_sha384:rsa_pss_rsae_sha384:"
                    "ecdsa_secp256r1_sha256:rsa_pss_rsae_sha256:rsa_pkcs1_sha384:rsa_pkcs1_sha256");

  if (!SSL_CTX_set_min_proto_version(ctx, min_ver) ||
      !SSL_CTX_set_ciphersuites(ctx, ciphers13) ||
      !SSL_CTX_set1_groups_list(ctx, groups) ||
      !SSL_CTX_set1_sigalgs_list(ctx, sigalgs)) {
    SSL_CTX_free(ctx); ctx = 0; close(s); s = 0; return 0;
  }
  if (!pqc_strict) {
    SSL_CTX_set_options(ctx, SSL_OP_NO_SSLv2 | SSL_OP_NO_SSLv3 | SSL_OP_NO_TLSv1 | SSL_OP_NO_TLSv1_1);
  }

  // If we want to use key for authentication.
  if (use_keys == 1) {
    ret = SSL_CTX_use_certificate_file(ctx, cert, SSL_FILETYPE_PEM);
    if (ret <= 0) { return 0; }
    SSL_CTX_set_default_passwd_cb_userdata(ctx,pwd);
    ret = SSL_CTX_use_PrivateKey_file(ctx, key, SSL_FILETYPE_PEM);
    if (ret <= 0) { return 0; }
  }

  // Check the certificate chain
  if (check_chain == 1) {
    SSL_CTX_set_verify(ctx, SSL_VERIFY_PEER, httpsclient_verify_cb);
    ret = SSL_CTX_load_verify_locations(ctx, chainfile, NULL);
    if (!ret) { return 0; }
  }

  // Initialize SSL structure and bind to socket descriptor
  ssl = SSL_new(ctx);
  if (ssl == NULL || SSL_set_fd(ssl, s) == 0) {
    if (ssl) SSL_free(ssl);
    SSL_CTX_free(ctx); ctx = 0; return 0;
  }
  if (check_chain == 1) {
    if (!SSL_set_tlsext_host_name(ssl, host) || !SSL_set1_host(ssl, host)) {
      SSL_free(ssl); ssl = 0; SSL_CTX_free(ctx); ctx = 0; return 0;
    }
  }

  // Perform handshake with retry logic for WANT_READ
  int retries = 0;
  while ((ret = SSL_connect(ssl)) != 1) {
   // Log negotiated TLS version and key exchange group
    const char *group_name = SSL_get0_group_name(ssl);
    if (group_name != NULL && strstr(group_name, "MLKEM") == NULL) {
      log_c("httpsclient warning: server did not negotiate PQC key exchange");
    }
    if (retries++ < 1000 && SSL_get_error(ssl, ret) == SSL_ERROR_WANT_READ) continue;
    SSL_free(ssl); ssl = 0; SSL_CTX_free(ctx); ctx = 0;
    return 0;
  }
  return 1;
}

int SSL_retryread(SSL *ssl, void *buf, int num){
  int ret;
  int retries = 0;
  while (1) {
    ret =  SSL_read(ssl,buf,num);
    if (ret<0) {
      // wait for call to complete
      if (retries++<1000&&SSL_get_error(ssl,ret)==SSL_ERROR_WANT_READ) continue;
      return (retries>=1000?-2:-1);
    } else break;
  }
  return (retries>=1000?-2:ret);
}

end-of-c-declare
)

(define (httpsclient-set-chain certchain)
  (if (file-exists? certchain)
    ((c-lambda (char-string) bool "httpsclient_setchain") certchain)
    #f
  ))

(define (httpsclient-set-strict! strict?)
  ((c-lambda (int) bool "httpsclient_set_strict") (if strict? 1 0)))

(define (httpsclient-set-groups! groups)
  ((c-lambda (char-string) bool "httpsclient_set_groups") groups))

(define (httpsclient-set-sigalgs! sigalgs)
  ((c-lambda (char-string) bool "httpsclient_set_sigalgs") sigalgs))

(define httpsclient-negotiated-group
  (c-lambda () char-string
    "const char *g = ssl ? SSL_get0_group_name(ssl) : NULL;
     ___result = (char*)(g ? g : \"\");"))

(define httpsclient-negotiated-version
  (c-lambda () char-string
    "___result = (char*)(ssl ? SSL_get_version(ssl) : \"\");"))

(define (httpsclient-open host . port)
  (if (fx= (length port) 1)
    (httpsclient-key-open host "" "" "" (car port))
    (httpsclient-key-open host "" "" "")
  ))

(define (httpsclient-key-open host certchain key password . port)
  ((c-lambda (char-string int int char-string char-string char-string) int
    "httpsclient_open")
    host (if (fx= (length port) 1) (car port) 443)
    (if (string=? key "") 0 1) certchain key password))

(define (httpsclient-send buf)
  ((c-lambda (scheme-object int) int
     "___result=SSL_write(ssl,___CAST(void*,___BODY_AS(___arg1,___tSUBTYPED)),___arg2);")
     buf (u8vector-length buf)))

(define (httpsclient-recv buf)
  (u8vector-fill! buf 0)
  ((c-lambda (scheme-object int) int
     "___result=SSL_retryread(ssl,___CAST(void*,___BODY_AS(___arg1,___tSUBTYPED)),___arg2);")
     buf (u8vector-length buf)))

(define (httpsclient-recv-reentrant buf)
  (let loop ()
    (let ((ret (httpsclient-recv buf)))
      (if (>= ret -1)  ret (begin
        (thread-sleep! 0.1)
        (loop))))))

(define httpsclient-close
  (c-lambda () void
    "if (ssl) { SSL_shutdown(ssl); SSL_free(ssl); ssl = 0; }
     if (ctx) { SSL_CTX_free(ctx); ctx = 0; }
     if (s) { close(s); s = 0; }"))

;; ------
;; simple test code - this just sends a GET command and dumps the response
(define httpsclient:testbuf (##still-copy (make-u8vector 1024)))
(define (httpsclient-test host file)
  (let ((ret (httpsclient-open host)))
    (if (> ret 0)
      (let* ((request (string-append "GET " file " HTTP/1.0\r\nHost: " host "\r\n\r\n"))
             (status  (httpsclient-send (string->u8vector request))))
        (for-each display (list "SSL BYTES SENT: " status "\n"))
        (let ((n (httpsclient-recv httpsclient:testbuf)))
          (for-each display (list "SSL BYTES RCVD: " n "\n"
            (u8vector->string httpsclient:testbuf) "\n"))
          (httpsclient-close))))))
;; ------

;; Load the embedded certificate chain and activate it
(let ((cafile (string-append (system-directory) (system-pathseparator) "cacert.pem")))
  (if (not (httpsclient-set-chain cafile))
    (log-error "httpsclient: couldn't load embedded certificate chain!")
  )
)

(unit-test "httpsclient-validation" "Verifying httpsclient accepts and rejects clients correctly"
  (lambda () (let ((goodhost (list "sha256.badssl.com" #t))
                   (pqhost (list "cloudflareresearch.com" #t))
                   (wronghost (list "wrong.host.badssl.com" #f))
                   (untrustedroot (list "untrusted-root.badssl.com" #f))
                   (strictfail (list "sha256.badssl.com" #f)))
    (define (httpsclient:test-handshake h)
      (let* ((host (car h))
             (expected (cadr h))
             (ret (httpsclient-open host)))
        (httpsclient-close)
        (eq? (= ret 1) expected)))
    (httpsclient-set-strict! #f)
    (let ((ok1 (and (httpsclient:test-handshake goodhost)
                    (httpsclient:test-handshake pqhost)
                    (httpsclient:test-handshake wronghost)
                    (httpsclient:test-handshake untrustedroot))))
      (httpsclient-set-strict! #t)
      (let ((ok2 (httpsclient:test-handshake strictfail)))
        (httpsclient-set-strict! #f)
        (and ok1 ok2))))))

;; eof
