(load "../common")

(push-after-load
  (each ((file '#"test-file"))
    (remove-path file)))

(file-put-buf "test-file" #b'e38182e38182e38182')

(with-stream (s (open-file "test-file"))
  (mtest
    (true s) t
    (get-byte s) #xe3
    (get-byte s) #x81
    (unget-byte #x81 s) #x81
    (unget-byte #xe3 s) #xe3
    (get-char s) #\あ))

(with-stream (s (open-file "test-file"))
  (mtest
    (true s) t
    (get-byte s) #xe3
    (get-char s) #\xdc81
    (get-byte s) #x82))

(file-put-buf "test-file" #b'e38122e38182e38182')

(with-stream (s (open-file "test-file"))
  (let ((b (make-buf 256)))
    (mtest
      (true s) t
      (get-char s) #\xdce3
      (get-byte s) #x81
      (fill-buf-adjust b 0 s) 7
      b #b'22e38182e38182')))

(with-stream (s (open-file "test-file"))
  (mtest
    (true s) t
    (unget-char #\a s) #\a
    (get-byte s) :error
    (unget-byte 42 s) :error
    (get-char s) #\a
    (unget-byte 42 s) 42
    (get-byte s) 42
    (get-byte s) #xe3))

(with-stream (s (open-file "test-file"))
  (mtest
    (true s) t
    (unget-char #\a s) #\a
    (unget-byte 42 s) :error
    (get-char s) #\a
    (unget-byte 42 s) 42
    (get-byte s) 42
    (get-byte s) #xe3))

(mtest
  (unget-byte #x82) #x82
  (unget-byte #x81) #x81
  (unget-byte #xe3) #xe3
  (get-char) #\x3042)

(with-in-string-byte-stream (s "ABCD")
  (mtest
    (unget-byte 3 s) :error
    (get-char s) #\A
    (get-byte s) 66
    (get-char s) #\C
    (unget-char #\x3042 s) #\x3042
    (get-char s) #\x3042
    (unget-char #\x3042 s) #\x3042
    (get-byte s) #xe3
    (get-char s) #\xdc81
    (unget-char #\x3042 s) :error))

(with-in-string-byte-stream (s "[1][foo]")
  (mtest
    (get-json s) #(1.0)
    (get-string s) "[foo]"))

(with-in-string-byte-stream (s "[1]foo:(1 2 3)x")
  (mtest
    (get-json s) #(1.0)
    (read-until-match #/:/ s t) "foo:"
    (iread s) (1 2 3)
    (get-char s) #\x))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s 3 #\:) "abc"
    (get-string s) "d:"))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s 4 #\:) "abcd"
    (get-string s) ":"))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s 5 #\:) "abcd"
    (get-string s) ""))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s) "abcd:"
    (get-string s) ""))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s 3) "abc"
    (get-string s) "d:"))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s 4) "abcd"
    (get-string s) ":"))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s 5) "abcd:"
    (get-string s) ""))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s 6) "abcd:"
    (get-string s) ""))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s) "abcd:"
    (get-string s) ""))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s : #\:) "abcd"
    (get-string s) ""))

(with-in-string-stream (s "abcd:")
  (mtest
    (get-delimited-string s : #\a) ""
    (get-string s) "bcd:"))
