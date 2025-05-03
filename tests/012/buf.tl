(load "../common")

(vtest (uint-buf (make-buf 8 255 16)) (pred (expt 2 64)))
(test (int-buf (make-buf 8 255 16)) -1)

(mtest
  (str-buf #b'E6BC') "\xDCE6\xDCBC"
  (buf-str "\xDCE6\xDCBC") #b'E6BC'
  (str-buf #b'E6') "\xDCE6"
  (buf-str "\xDCE6") #b'E6')

(when (fboundp 'usr:buf-compress)
  (mtest
    (< (len (buf-compress (make-buf 1024))) 100) t
    (buf-compress (make-buf 1024) -2) :error
    (buf-compress (make-buf 1024) 10) :error)

  (each ((i 0..65535))
    (let* ((buf (ffi-put i (ffi uint16)))
           (zbuf (buf-compress buf)))
      (vtest (buf-decompress zbuf) buf)))

  (let ((buf (random-buf 65536)))
    (vtest (buf-decompress (buf-compress buf)) buf))

  (mtest
    (buf-decompress (make-buf 1024)) :error
    (buf-decompress (make-buf 1024 255)) :error))

(let ((buf (make-buf 16)))
  (mtest
    (prog1 buf (buf-put-buf buf 0 #b'ffff'))
    #b'ffff0000000000000000000000000000'
    (prog1 buf (buf-put-buf buf #b'00' 0))
    #b'00ff0000000000000000000000000000'
    (prog1 buf (buf-put-buf buf 14 #b'ffff'))
    #b'00ff000000000000000000000000ffff'
    (prog1 buf (buf-put-buf buf 0 (make-buf 18 #\xee)))
    #b'eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee'
    (prog1 buf (buf-put-buf buf 16 (make-buf 8 #\xdd)))
    #b'eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeedddddddddddddddd'
    (prog1 buf (buf-set-length buf 8)) 
    #b'eeeeeeeeeeeeeeee'
    (prog1 buf (buf-put-buf buf 12 (make-buf 4 #\xaa)))
    #b'eeeeeeeeeeeeeeee00000000aaaaaaaa'
    (prog1 buf (buf-set-length buf 0)) 
    #b''
    (prog1 buf (buf-put-buf buf 0 (make-buf 0)))
    #b''
    (prog1 buf (buf-put-buf buf 4 (make-buf 0 #\xcc)))
    #b'00000000'
    (prog1 buf (buf-put-buf buf 12 (make-buf 4 #\xcc)))
    #b'000000000000000000000000cccccccc'))
