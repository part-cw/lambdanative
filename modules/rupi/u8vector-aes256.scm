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

(c-declare #<<end-of-c-declare
#include <string.h>
#include <openssl/evp.h>
#include <openssl/rand.h>

static unsigned char rupi_aes256_keys[16][32];

static int rupi_aes256_setkey(int idx, const unsigned char *key, int len) {
  if (idx < 0 || idx >= 16 || len <= 0) return 0;
  memset(rupi_aes256_keys[idx], 0, 32);
  memcpy(rupi_aes256_keys[idx], key, len > 32 ? 32 : len);
  return 1;
}

static int rupi_aes256_encrypt(int idx, const unsigned char *in, int inlen, unsigned char *out) {
  if (idx < 0 || idx >= 16) return -1;
  unsigned char *iv = out;
  unsigned char *ct = out + 12;
  int len = 0, total = 0;

  if (RAND_bytes(iv, 12) != 1) return -1;
  EVP_CIPHER_CTX *ctx = EVP_CIPHER_CTX_new();
  if (!ctx) return -1;

  if (EVP_EncryptInit_ex(ctx, EVP_aes_256_gcm(), NULL, rupi_aes256_keys[idx], iv) != 1 ||
      EVP_EncryptUpdate(ctx, ct, &len, in, inlen) != 1) {
    EVP_CIPHER_CTX_free(ctx);
    return -1;
  }
  total = len;
  if (EVP_EncryptFinal_ex(ctx, ct + total, &len) != 1 ||
      EVP_CIPHER_CTX_ctrl(ctx, EVP_CTRL_GCM_GET_TAG, 16, ct + total + len) != 1) {
    EVP_CIPHER_CTX_free(ctx);
    return -1;
  }
  total += len;
  EVP_CIPHER_CTX_free(ctx);
  return 12 + total + 16;
}

static int rupi_aes256_decrypt(int idx, const unsigned char *in, int inlen, unsigned char *out) {
  if (idx < 0 || idx >= 16 || inlen < 28) return -1;
  const unsigned char *iv = in;
  const unsigned char *ct = in + 12;
  int ctlen = inlen - 28;
  unsigned char tag[16];
  int len = 0, total = 0;

  memcpy(tag, in + inlen - 16, 16);
  EVP_CIPHER_CTX *ctx = EVP_CIPHER_CTX_new();
  if (!ctx) return -1;

  if (EVP_DecryptInit_ex(ctx, EVP_aes_256_gcm(), NULL, rupi_aes256_keys[idx], iv) != 1 ||
      EVP_DecryptUpdate(ctx, out, &len, ct, ctlen) != 1) {
    EVP_CIPHER_CTX_free(ctx);
    return -1;
  }
  total = len;
  if (EVP_CIPHER_CTX_ctrl(ctx, EVP_CTRL_GCM_SET_TAG, 16, tag) != 1 ||
      EVP_DecryptFinal_ex(ctx, out + total, &len) != 1) {
    EVP_CIPHER_CTX_free(ctx);
    return -1;
  }
  total += len;
  EVP_CIPHER_CTX_free(ctx);
  return total;
}
end-of-c-declare
)

(define (u8vector-setkey-aes256 keyidx key)
  ((c-lambda (int scheme-object int) bool
     "___result = rupi_aes256_setkey(___arg1, ___CAST(unsigned char*,___BODY_AS(___arg2,___tSUBTYPED)), ___arg3);")
   keyidx key (u8vector-length key)))

(define (u8vector-encrypt-aes256-gcm keyidx data)
  (let* ((inlen (u8vector-length data))
         (out (make-u8vector (+ inlen 28)))
         (ret ((c-lambda (int scheme-object int scheme-object) int
                 "___result = rupi_aes256_encrypt(___arg1, ___CAST(unsigned char*,___BODY_AS(___arg2,___tSUBTYPED)), ___arg3, ___CAST(unsigned char*,___BODY_AS(___arg4,___tSUBTYPED)));")
               keyidx data inlen out)))
    (if (> ret 0) (subu8vector out 0 ret) #f)))

(define (u8vector-decrypt-aes256-gcm keyidx data)
  (let* ((inlen (u8vector-length data))
         (out (make-u8vector (max 1 (- inlen 28))))
         (ret ((c-lambda (int scheme-object int scheme-object) int
                 "___result = rupi_aes256_decrypt(___arg1, ___CAST(unsigned char*,___BODY_AS(___arg2,___tSUBTYPED)), ___arg3, ___CAST(unsigned char*,___BODY_AS(___arg4,___tSUBTYPED)));")
               keyidx data inlen out)))
    (if (>= ret 0) (subu8vector out 0 ret) #f)))

;; unit tests
;; -----------------

(unit-test "rupi-aes256-tamper" "AES-256-GCM rejects modified ciphertext"
  (lambda ()
    (let* ((key (random-u8vector 32))
           (msg (string->u8vector "authenticated payload")))
      (u8vector-setkey-aes256 1 key)
      (let ((ct (u8vector-encrypt-aes256-gcm 1 msg)))
        (u8vector-set! ct 15 (bitwise-xor (u8vector-ref ct 15) #xff))
        (eq? (u8vector-decrypt-aes256-gcm 1 ct) #f)))))

;; eof
