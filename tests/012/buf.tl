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
    (buf-decompress (make-buf 1024 255)) :error)

  (mtest
    (str-decompress (str-compress "")) ""
    (str-decompress (str-compress "abc")) "abc"
    (str-decompress (str-compress "a\xdc00;bc\xdcff;d")) "a\xdc00;bc\xdcff;d"))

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

(mtest
  (buf-ash #b'' 0) #b''
  (buf-ash #b'ff' 0) #b'ff'
  (buf-ash #b'00' 0) #b'00'
  (buf-ash #b'abab' 0) #b'abab'
  (buf-ash #b'cdcdcd' 0) #b'cdcdcd'
  (buf-ash #b'000000' 0) #b'000000')

(mtest
  (buf-ash #b'' 1) #b''
  (buf-ash #b'' 8) #b'00'
  (buf-ash #b'' 9) #b'00'
  (buf-ash #b'' 16) #b'0000'
  (buf-ash #b'' 17) #b'0000')

(mtest
  (buf-ash #b'0000' -1) #b'0000'
  (buf-ash #b'0000' -8) #b'00'
  (buf-ash #b'0000' -9) #b'00'
  (buf-ash #b'0000' -16) #b''
  (buf-ash #b'0000' -17) #b'')

(mtest
  (buf-ash #b'0100' -1) #b'80'
  (buf-ash #b'0100' -8) #b'01'
  (buf-ash #b'0100' -9) #b''
  (buf-ash #b'0100' -16) #b''
  (buf-ash #b'0100' -17) #b'')

(defmacro mtest-ash (:form f . pairs) 
  (unless (evenp (len pairs))
    (compile-error f "even number of arguments required"))
  (let ((xpairs (append-matches (((buf-ash @x @bits) @y) (tuples 2 pairs))
                  ^((buf-ash ,y ,(- bits)) ,x))))
    ^(mtest ,*pairs ,*xpairs)))

(mtest-ash
  (buf-ash #b'01' 1) #b'02'
  (buf-ash #b'01' 2) #b'04'
  (buf-ash #b'01' 3) #b'08'
  (buf-ash #b'01' 4) #b'10'
  (buf-ash #b'01' 5) #b'20'
  (buf-ash #b'01' 6) #b'40'
  (buf-ash #b'01' 7) #b'80'
  (buf-ash #b'01' 8) #b'0100'
  (buf-ash #b'01' 9) #b'0200'
  (buf-ash #b'01' 10) #b'0400'
  (buf-ash #b'01' 11) #b'0800'
  (buf-ash #b'01' 12) #b'1000'
  (buf-ash #b'01' 13) #b'2000'
  (buf-ash #b'01' 14) #b'4000'
  (buf-ash #b'01' 15) #b'8000'
  (buf-ash #b'01' 16) #b'010000')

(mtest-ash
  (buf-ash #b'81' 1) #b'0102'
  (buf-ash #b'81' 2) #b'0204'
  (buf-ash #b'81' 3) #b'0408'
  (buf-ash #b'81' 4) #b'0810'
  (buf-ash #b'81' 5) #b'1020'
  (buf-ash #b'81' 6) #b'2040'
  (buf-ash #b'81' 7) #b'4080'
  (buf-ash #b'81' 8) #b'8100'
  (buf-ash #b'81' 9) #b'010200'
  (buf-ash #b'81' 10) #b'020400'
  (buf-ash #b'81' 11) #b'040800'
  (buf-ash #b'81' 12) #b'081000'
  (buf-ash #b'81' 13) #b'102000'
  (buf-ash #b'81' 14) #b'204000'
  (buf-ash #b'81' 15) #b'408000'
  (buf-ash #b'81' 16) #b'810000')

(mtest-ash
  (buf-ash #b'8181' 1) #b'010302'
  (buf-ash #b'8181' 2) #b'020604'
  (buf-ash #b'8181' 3) #b'040c08'
  (buf-ash #b'8181' 4) #b'081810'
  (buf-ash #b'8181' 5) #b'103020'
  (buf-ash #b'8181' 6) #b'206040'
  (buf-ash #b'8181' 7) #b'40c080'
  (buf-ash #b'8181' 8) #b'818100'
  (buf-ash #b'8181' 9) #b'01030200'
  (buf-ash #b'8181' 10) #b'02060400'
  (buf-ash #b'8181' 11) #b'040c0800'
  (buf-ash #b'8181' 12) #b'08181000'
  (buf-ash #b'8181' 13) #b'10302000'
  (buf-ash #b'8181' 14) #b'20604000'
  (buf-ash #b'8181' 15) #b'40c08000'
  (buf-ash #b'8181' 16) #b'81810000')

(mtest
  (buf-fash #b'' 0) #b''
  (buf-fash #b'' 1) #b''
  (buf-fash #b'' 7) #b''
  (buf-fash #b'' 8) #b''
  (buf-fash #b'' 15) #b''
  (buf-fash #b'' 16) #b'')

(mtest
  (buf-fash #b'' -1) #b''
  (buf-fash #b'' -7) #b''
  (buf-fash #b'' -8) #b''
  (buf-fash #b'' -15) #b''
  (buf-fash #b'' -16) #b'')

(mtest
  (buf-fash #b'81' 0) #b'81'
  (buf-fash #b'81' 1) #b'02'
  (buf-fash #b'81' 2) #b'04'
  (buf-fash #b'81' 3) #b'08'
  (buf-fash #b'81' 4) #b'10'
  (buf-fash #b'81' 5) #b'20'
  (buf-fash #b'81' 6) #b'40'
  (buf-fash #b'81' 7) #b'80'
  (buf-fash #b'81' 8) #b'00'
  (buf-fash #b'81' 9) #b'00'
  (buf-fash #b'81' 15) #b'00'
  (buf-fash #b'81' 1000) #b'00')

(mtest
  (buf-fash #b'81' -1) #b'40'
  (buf-fash #b'81' -2) #b'20'
  (buf-fash #b'81' -3) #b'10'
  (buf-fash #b'81' -4) #b'08'
  (buf-fash #b'81' -5) #b'04'
  (buf-fash #b'81' -6) #b'02'
  (buf-fash #b'81' -7) #b'01'
  (buf-fash #b'81' -8) #b'00'
  (buf-fash #b'81' -9) #b'00'
  (buf-fash #b'81' -15) #b'00'
  (buf-fash #b'81' -1000) #b'00')

(mtest
  (buf-fash #b'8811' 0) #b'8811'
  (buf-fash #b'8811' 4) #b'8110'
  (buf-fash #b'8811' 8) #b'1100'
  (buf-fash #b'8811' 12) #b'1000'
  (buf-fash #b'8811' 15) #b'8000'
  (buf-fash #b'8811' 16) #b'0000'
  (buf-fash #b'8811' 1000) #b'0000')

(mtest
  (buf-fash #b'8811' -4) #b'0881'
  (buf-fash #b'8811' -8) #b'0088'
  (buf-fash #b'8811' -12) #b'0008'
  (buf-fash #b'8811' -15) #b'0001'
  (buf-fash #b'8811' -16) #b'0000'
  (buf-fash #b'8811' -1000) #b'0000')

(mtest
  (buf-fash #b'deadcafef00d' 4) #b'eadcafef00d0'
  (buf-fash #b'deadcafef00d' -4) #b'0deadcafef00')

(mtest
  (buf-and #b'' #b'') #b''
  (buf-and #b'' #b'00') #b'00'
  (buf-and #b'' #b'11') #b'00'
  (buf-and #b'00' #b'00') #b'00'
  (buf-and #b'ff' #b'00') #b'00'
  (buf-and #b'00' #b'ff') #b'00'
  (buf-and #b'aa' #b'ff') #b'aa'
  (buf-and #b'ff' #b'aa') #b'aa'
  (buf-and #b'ff55' #b'aa') #b'0000'
  (buf-and #b'ff00' #b'00') #b'0000'
  (buf-and #b'ffff' #b'00') #b'0000'
  (buf-and #b'ff00' #b'ff') #b'0000'
  (buf-and #b'ffaa' #b'ff') #b'00aa'
  (buf-and #b'ffff' #b'aa') #b'00aa'
  (buf-and #b'ff55' #b'aa') #b'0000'
  (buf-and #b'00' #b'ff00') #b'0000'
  (buf-and #b'ff' #b'ff00') #b'0000'
  (buf-and #b'00' #b'ffff') #b'0000'
  (buf-and #b'aa' #b'ffff') #b'00aa'
  (buf-and #b'ff' #b'ffaa') #b'00aa'
  (buf-and #b'ff00ff0f' #b'1baddeadbeef') #b'0000de00be0f')

(mtest
  (buf-or #b'' #b'') #b''
  (buf-or #b'' #b'00') #b'00'
  (buf-or #b'' #b'11') #b'11'
  (buf-or #b'00' #b'00') #b'00'
  (buf-or #b'ff' #b'00') #b'ff'
  (buf-or #b'00' #b'ff') #b'ff'
  (buf-or #b'aa' #b'ff') #b'ff'
  (buf-or #b'ff' #b'aa') #b'ff'
  (buf-or #b'ff55' #b'aa') #b'ffff'
  (buf-or #b'ff00' #b'00') #b'ff00'
  (buf-or #b'ffff' #b'00') #b'ffff'
  (buf-or #b'ff00' #b'ff') #b'ffff'
  (buf-or #b'ffaa' #b'ff') #b'ffff'
  (buf-or #b'ffff' #b'aa') #b'ffff'
  (buf-or #b'ff55' #b'aa') #b'ffff'
  (buf-or #b'00' #b'ff00') #b'ff00'
  (buf-or #b'ff' #b'ff00') #b'ffff'
  (buf-or #b'00' #b'ffff') #b'ffff'
  (buf-or #b'aa' #b'ffff') #b'ffff'
  (buf-or #b'ff' #b'ffaa') #b'ffff'
  (buf-or #b'ff00ff0f' #b'1baddeadbeef') #b'1badffadffef')

(mtest
  (buf-xor #b'' #b'') #b''
  (buf-xor #b'' #b'00') #b'00'
  (buf-xor #b'' #b'11') #b'11'
  (buf-xor #b'00' #b'00') #b'00'
  (buf-xor #b'ff' #b'00') #b'ff'
  (buf-xor #b'00' #b'ff') #b'ff'
  (buf-xor #b'aa' #b'ff') #b'55'
  (buf-xor #b'ff' #b'aa') #b'55'
  (buf-xor #b'ff55' #b'aa') #b'ffff'
  (buf-xor #b'ff00' #b'00') #b'ff00'
  (buf-xor #b'ffff' #b'00') #b'ffff'
  (buf-xor #b'ff00' #b'ff') #b'ffff'
  (buf-xor #b'ffaa' #b'ff') #b'ff55'
  (buf-xor #b'ffff' #b'aa') #b'ff55'
  (buf-xor #b'ff55' #b'aa') #b'ffff'
  (buf-xor #b'00' #b'ff00') #b'ff00'
  (buf-xor #b'ff' #b'ff00') #b'ffff'
  (buf-xor #b'00' #b'ffff') #b'ffff'
  (buf-xor #b'aa' #b'ffff') #b'ff55'
  (buf-xor #b'ff' #b'ffaa') #b'ff55'
  (buf-xor #b'ff00ff0f' #b'1baddeadbeef') #b'1bad21ad41e0')

(mtest
  (buf-test #b'' #b'') nil
  (buf-test #b'' #b'00') nil
  (buf-test #b'' #b'11') nil
  (buf-test #b'00' #b'00') nil
  (buf-test #b'ff' #b'00') nil
  (buf-test #b'00' #b'ff') nil
  (buf-test #b'aa' #b'ff') t
  (buf-test #b'ff' #b'aa') t
  (buf-test #b'ff55' #b'aa') nil
  (buf-test #b'ff00' #b'00') nil
  (buf-test #b'ffff' #b'00') nil
  (buf-test #b'ff00' #b'ff') nil
  (buf-test #b'ffaa' #b'ff') t
  (buf-test #b'ffff' #b'aa') t
  (buf-test #b'ff55' #b'aa') nil
  (buf-test #b'00' #b'ff00') nil
  (buf-test #b'ff' #b'ff00') nil
  (buf-test #b'00' #b'ffff') nil
  (buf-test #b'aa' #b'ffff') t
  (buf-test #b'ff' #b'ffaa') t
  (buf-test #b'ff00ff0f' #b'1baddeadbeef') t)


(mtest
  (buf-not #b'') #b''
  (buf-not #b'00') #b'ff'
  (buf-not #b'aa') #b'55'
  (buf-not #b'aa55') #b'55aa'
  (buf-not #b'ff00ff00ff00') #b'00ff00ff00ff')

(mtest
  (buf-trunc #b'' -1) #b''
  (buf-trunc #b'' -0) #b''
  (buf-trunc #b'' -1) #b''
  (buf-trunc #b'' -1000) #b''
  (buf-trunc #b'ff' 8) #b'ff'
  (buf-trunc #b'ff' 7) #b'7f'
  (buf-trunc #b'ff' 6) #b'3f'
  (buf-trunc #b'ff' 5) #b'1f'
  (buf-trunc #b'ff' 4) #b'0f'
  (buf-trunc #b'ff' 3) #b'07'
  (buf-trunc #b'ff' 2) #b'03'
  (buf-trunc #b'ff' 1) #b'01'
  (buf-trunc #b'ff' 0) #b''
  (buf-trunc #b'ff' 9) #b'00ff'
  (buf-trunc #b'ff' 16) #b'00ff'
  (buf-trunc #b'ff' 17) #b'0000ff'
  (buf-trunc #b'aabbccdd' 24) #b'bbccdd'
  (buf-trunc #b'aabbccdd' 20) #b'0bccdd')

(mtest
  (buf-bitset #b'') ()
  (buf-bitset #b'00') ()
  (buf-bitset #b'01') (0)
  (buf-bitset #b'02') (1)
  (buf-bitset #b'04') (2)
  (buf-bitset #b'08') (3)
  (buf-bitset #b'10') (4)
  (buf-bitset #b'20') (5)
  (buf-bitset #b'40') (6)
  (buf-bitset #b'80') (7)
  (buf-bitset #b'ff') (0 1 2 3 4 5 6 7)
  (buf-bitset #b'ff00') (8 9 10 11 12 13 14 15)
  (buf-bitset #b'03ff') (0 1 2 3 4 5 6 7 8 9)
  (buf-bitset (buf-ash #b'03ff' 100)) (100 101 102 103 104 105 106 107 108 109))

(mtest
  (buf-bit #b'' -1) nil
  (buf-bit #b'ffff' -1) nil
  (mapcar (op buf-bit #b'fad5') 0..16)
  (t nil t nil t nil t t nil t nil t t t t t))

(mtest
  (buf-zero-p #b'') t
  (buf-zero-p #b'00') t
  (buf-zero-p #b'01') nil
  (buf-zero-p #b'80') nil
  (buf-zero-p #b'000000') t
  (buf-zero-p #b'000001') nil
  (buf-zero-p #b'00000000') t
  (buf-zero-p #b'00000001') nil
  (buf-zero-p #b'0000000000') t
  (buf-zero-p #b'0000000001') nil
  (buf-zero-p #b'000000000000') t
  (buf-zero-p #b'000000000001') nil
  (buf-zero-p #b'00000000000000') t
  (buf-zero-p #b'00000000000001') nil
  (buf-zero-p #b'0000000000000000') t
  (buf-zero-p #b'0000000000000001') nil
  (buf-zero-p #b'000000000000000000') t
  (buf-zero-p #b'00000000000000000001') nil
  (buf-zero-p #b'00000000000000000000') t
  (buf-zero-p #b'000000000000000001') nil)

(mtest
  (buf-count-ones #b'') 0
  (buf-count-ones #b'00') 0
  (buf-count-ones #b'80') 1
  (buf-count-ones #b'40') 1
  (buf-count-ones #b'20') 1
  (buf-count-ones #b'10') 1
  (buf-count-ones #b'08') 1
  (buf-count-ones #b'04') 1
  (buf-count-ones #b'02') 1
  (buf-count-ones #b'01') 1
  (buf-count-ones #b'c0') 2
  (buf-count-ones #b'60') 2
  (buf-count-ones #b'30') 2
  (buf-count-ones #b'18') 2
  (buf-count-ones #b'0c') 2
  (buf-count-ones #b'06') 2
  (buf-count-ones #b'03') 2
  (buf-count-ones #b'aa') 4
  (buf-count-ones #b'55') 4
  (buf-count-ones #b'ff') 8
  (buf-count-ones #b'0000') 0
  (buf-count-ones #b'0080') 1
  (buf-count-ones #b'0040') 1
  (buf-count-ones #b'0020') 1
  (buf-count-ones #b'0010') 1
  (buf-count-ones #b'0008') 1
  (buf-count-ones #b'0004') 1
  (buf-count-ones #b'0002') 1
  (buf-count-ones #b'0001') 1
  (buf-count-ones #b'00c0') 2
  (buf-count-ones #b'0060') 2
  (buf-count-ones #b'0030') 2
  (buf-count-ones #b'0018') 2
  (buf-count-ones #b'000c') 2
  (buf-count-ones #b'0006') 2
  (buf-count-ones #b'0003') 2
  (buf-count-ones #b'00aa') 4
  (buf-count-ones #b'0055') 4
  (buf-count-ones #b'00ff') 8
  (buf-count-ones #b'0000') 0
  (buf-count-ones #b'ffff0080') 17
  (buf-count-ones #b'ffff0040') 17
  (buf-count-ones #b'ffff0020') 17
  (buf-count-ones #b'ffff0010') 17
  (buf-count-ones #b'ffff0008') 17
  (buf-count-ones #b'ffff0004') 17
  (buf-count-ones #b'ffff0002') 17
  (buf-count-ones #b'ffff0001') 17
  (buf-count-ones #b'ffff00c0') 18
  (buf-count-ones #b'ffff0060') 18
  (buf-count-ones #b'ffff0030') 18
  (buf-count-ones #b'ffff0018') 18
  (buf-count-ones #b'ffff000c') 18
  (buf-count-ones #b'ffff0006') 18
  (buf-count-ones #b'ffff0003') 18
  (buf-count-ones #b'ffff00aa') 20
  (buf-count-ones #b'ffff0055') 20
  (buf-count-ones #b'ffff00ff') 24
  (buf-count-ones #b'aaffff0080') 21
  (buf-count-ones #b'aaffff0040') 21
  (buf-count-ones #b'aaffff0020') 21
  (buf-count-ones #b'aaffff0010') 21
  (buf-count-ones #b'aaffff0008') 21
  (buf-count-ones #b'aaffff0004') 21
  (buf-count-ones #b'aaffff0002') 21
  (buf-count-ones #b'aaffff0001') 21
  (buf-count-ones #b'aaffff00c0') 22
  (buf-count-ones #b'aaffff0060') 22
  (buf-count-ones #b'aaffff0030') 22
  (buf-count-ones #b'aaffff0018') 22
  (buf-count-ones #b'aaffff000c') 22
  (buf-count-ones #b'aaffff0006') 22
  (buf-count-ones #b'aaffff0003') 22
  (buf-count-ones #b'aaffff00aa') 24
  (buf-count-ones #b'aaffff0055') 24
  (buf-count-ones #b'aaffff00ff') 28
  (buf-count-ones #b'5555aaaaffff0080') 33
  (buf-count-ones #b'5555aaaaffff0040') 33
  (buf-count-ones #b'5555aaaaffff0020') 33
  (buf-count-ones #b'5555aaaaffff0010') 33
  (buf-count-ones #b'5555aaaaffff0008') 33
  (buf-count-ones #b'5555aaaaffff0004') 33
  (buf-count-ones #b'5555aaaaffff0002') 33
  (buf-count-ones #b'5555aaaaffff0001') 33
  (buf-count-ones #b'5555aaaaffff00c0') 34
  (buf-count-ones #b'5555aaaaffff0060') 34
  (buf-count-ones #b'5555aaaaffff0030') 34
  (buf-count-ones #b'5555aaaaffff0018') 34
  (buf-count-ones #b'5555aaaaffff000c') 34
  (buf-count-ones #b'5555aaaaffff0006') 34
  (buf-count-ones #b'5555aaaaffff0003') 34
  (buf-count-ones #b'5555aaaaffff00aa') 36
  (buf-count-ones #b'5555aaaaffff0055') 36
  (buf-count-ones #b'5555aaaaffff00ff') 40
  (buf-count-ones #b'fe5555aaaaffff0080') 40
  (buf-count-ones #b'fe5555aaaaffff0040') 40
  (buf-count-ones #b'fe5555aaaaffff0020') 40
  (buf-count-ones #b'fe5555aaaaffff0010') 40
  (buf-count-ones #b'fe5555aaaaffff0008') 40
  (buf-count-ones #b'fe5555aaaaffff0004') 40
  (buf-count-ones #b'fe5555aaaaffff0002') 40
  (buf-count-ones #b'fe5555aaaaffff0001') 40
  (buf-count-ones #b'fe5555aaaaffff00c0') 41
  (buf-count-ones #b'fe5555aaaaffff0060') 41
  (buf-count-ones #b'fe5555aaaaffff0030') 41
  (buf-count-ones #b'fe5555aaaaffff0018') 41
  (buf-count-ones #b'fe5555aaaaffff000c') 41
  (buf-count-ones #b'fe5555aaaaffff0006') 41
  (buf-count-ones #b'fe5555aaaaffff0003') 41
  (buf-count-ones #b'fe5555aaaaffff00aa') 43
  (buf-count-ones #b'fe5555aaaaffff0055') 43
  (buf-count-ones #b'fe5555aaaaffff00ff') 47)

(each-prod ((i 0..128))
  (mvtest
    (buf-count-ones (buf-ash #b'01' i)) 1
    (buf-count-ones (buf-ash #b'03' i)) 2
    (buf-count-ones (buf-ash #b'05' i)) 2
    (buf-count-ones (buf-ash #b'09' i)) 2
    (buf-count-ones (buf-ash #b'11' i)) 2
    (buf-count-ones (buf-ash #b'07' i)) 3
    (buf-count-ones (buf-ash #b'0B' i)) 3
    (buf-count-ones (buf-ash #b'0D' i)) 3
    (buf-count-ones (buf-ash #b'0F' i)) 4
    (buf-count-ones (buf-ash #b'1B' i)) 4
    (buf-count-ones (buf-ash #b'1B' i)) 4
    (buf-count-ones (buf-ash #b'17' i)) 4
    (buf-count-ones (buf-ash #b'1F' i)) 5
    (buf-count-ones (buf-ash #b'2F' i)) 5
    (buf-count-ones (buf-ash #b'37' i)) 5
    (buf-count-ones (buf-ash #b'3D' i)) 5
    (buf-count-ones (buf-ash #b'3F' i)) 6
    (buf-count-ones (buf-ash #b'5F' i)) 6
    (buf-count-ones (buf-ash #b'6F' i)) 6
    (buf-count-ones (buf-ash #b'77' i)) 6
    (buf-count-ones (buf-ash #b'7B' i)) 6
    (buf-count-ones (buf-ash #b'7D' i)) 6
    (buf-count-ones (buf-ash #b'7f' i)) 7))

(mtest
  (buf-binary-width #b'') 0
  (buf-binary-width #b'01') 1
  (buf-binary-width #b'02') 2
  (buf-binary-width #b'04') 3
  (buf-binary-width #b'08') 4
  (buf-binary-width #b'10') 5
  (buf-binary-width #b'20') 6
  (buf-binary-width #b'40') 7
  (buf-binary-width #b'80') 8
  (buf-binary-width #b'03') 2
  (buf-binary-width #b'05') 3
  (buf-binary-width #b'06') 3
  (buf-binary-width #b'07') 3
  (buf-binary-width #b'09') 4
  (buf-binary-width #b'0F') 4
  (buf-binary-width #b'30') 6
  (buf-binary-width #b'40') 7
  (buf-binary-width #b'50') 7
  (buf-binary-width #b'60') 7
  (buf-binary-width #b'80') 8
  (buf-binary-width #b'C0') 8
  (buf-binary-width #b'E0') 8
  (buf-binary-width #b'F0') 8
  (buf-binary-width #b'F8') 8
  (buf-binary-width #b'FC') 8
  (buf-binary-width #b'FE') 8
  (buf-binary-width #b'FF') 8
  (buf-binary-width #b'0000') 0
  (buf-binary-width #b'AAAA') 16
  (buf-binary-width #b'00000000') 0
  (buf-binary-width #b'AAAAAAAA') 32
  (buf-binary-width #b'80000000') 32
  (buf-binary-width #b'7fffffff') 31
  (buf-binary-width #b'01ffffff') 25
  (buf-binary-width #b'0000000000') 0
  (buf-binary-width #b'AAAAAAAA00') 40
  (buf-binary-width #b'8000000000') 40
  (buf-binary-width #b'7fffffff00') 39
  (buf-binary-width #b'01ffffff00') 33
  (buf-binary-width #b'0000000000000000') 0
  (buf-binary-width #b'AAAAAAAAAAAAAAAA') 64
  (buf-binary-width #b'8000000000000000') 64
  (buf-binary-width #b'7fffffffffffffff') 63
  (buf-binary-width #b'01ffffffffffffff') 57
  (buf-binary-width #b'000000000000000000') 0
  (buf-binary-width #b'AAAAAAAAAAAAAAAA00') 72
  (buf-binary-width #b'800000000000000000') 72
  (buf-binary-width #b'7fffffffffffffff00') 71
  (buf-binary-width #b'01ffffffffffffff00') 65)

(each ((i 0..256))
  (mvtest
    (buf-binary-width (buf-ash #b'01' i)) (succ i)
    (width (uint-buf (buf-ash #b'01' i))) (succ i)))

(mtest
  (buf-xor-pattern #b'' 0) #b''
  (buf-xor-pattern #b'00000000000000' #xcafe13) #b'13cafe13cafe13'
  (buf-xor-pattern #b'00000000000000' #x-cafe13) #b'cafe13cafe13ca'
  (buf-xor-pattern #b'aa5500' 255) #b'55aaff'
  (buf-xor-pattern #b'ff550000ff' #b'ff00') #b'ffaa00ffff'
  (buf-xor-pattern #b'0000000000000000 00000000000000' #x1122334455667788)
  #b'2233445566778811 22334455667788'
  (buf-xor-pattern #b'0000000000000000 00000000000000' #x-1122334455667788)
  #b'1122334455667788 11223344556677')

(mtest
  (make-buf 1 #b'deadbeef') #b'ef'
  (make-buf 2 #b'deadbeef') #b'beef'
  (make-buf 3 #b'deadbeef') #b'adbeef'
  (make-buf 4 #b'deadbeef') #b'deadbeef'
  (make-buf 5 #b'deadbeef') #b'efdeadbeef')

(mtest
  (make-buf 1 #xdeadbeef) #b'ef'
  (make-buf 2 #xdeadbeef) #b'beef'
  (make-buf 3 #xdeadbeef) #b'adbeef'
  (make-buf 4 #xdeadbeef) #b'deadbeef'
  (make-buf 5 #xdeadbeef) #b'efdeadbeef')

(mtest
  (make-buf 1 #x-deadbeef) #b'de'
  (make-buf 2 #x-deadbeef) #b'dead'
  (make-buf 3 #x-deadbeef) #b'deadbe'
  (make-buf 4 #x-deadbeef) #b'deadbeef'
  (make-buf 5 #x-deadbeef) #b'deadbeefde')

(let ((b (make-buf 0)))
  (mtest
    (buf-set-length b 3 #xff) 0 b #b'ffffff'
    (buf-set-length b 9 #xdeadbeef) 3 b #b'ffffffbeefdeadbeef'
    (buf-set-length b 1) 9 b #b'ff'
    (buf-set-length b 2 #xdeadbeef) 1 b #b'ffef'
    (buf-set-length b 3 #xdeadbeef) 2 b #b'ffefef'
    (buf-set-length b 4 #x-deadbeef) 3 b #b'ffefefef'
    (buf-set-length b 7 #x-deadbeef) 4 b #b'ffefefefdeadbe'))

(test (make-buf 16 #b'') #b'00000000000000000000000000000000')
