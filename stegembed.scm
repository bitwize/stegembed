(use-modules (srfi srfi-9))
(use-modules (scheme base))
(use-modules (ice-9 binary-ports))
(define-record-type image
  (really-make-image width height bits)
  image?
  (width image-width)
  (height image-height)
  (bits image-bits))

(define (rgb-data-size w h) (* 3 w h))
(define (image-data-size img) (u8vector-length (image-bits img)))

(define (make-image width height)
  (really-make-image width height (make-u8vector (rgb-data-size width height) 0)))

(define (image-pixel-ref img x y)
  (if (or (< x 0) (>= x (image-width img))) (throw 'out-of-bounds)
      (if (or (< y 0) (>= y (image-height img))) (throw 'out-of-bounds)
	  (let* ((bits (image-bits img))
		 (idx (* 3 (+ (* y (image-width img)) x))))
	    (bytevector
	     (bytevector-u8-ref bits idx)
	     (bytevector-u8-ref bits (+ idx 1))
	     (bytevector-u8-ref bits (+ idx 2)))))))

(define (image-pixel-ref-index img i)
  (let* ((idx (* i 3)))
    (if (or (< idx 0) (>= idx (image-data-size img))) (throw 'out-of-bounds)
	(let* ((bits (image-bits img)))
	  (bytevector
	   (bytevector-u8-ref bits idx)
	   (bytevector-u8-ref bits (+ idx 1))
	   (bytevector-u8-ref bits (+ idx 2)))))))

(define (image-pixel-set! img x y pxl)
  (if (or (< x 0) (>= x (image-width img))) (throw 'out-of-bounds)
      (if (or (< y 0) (>= y (image-height img))) (throw 'out-of-bounds)
	  (let* ((bits (image-bits img))
		 (idx (* 3 (+ (* y (image-width img)) x))))
	     (bytevector-u8-set! bits idx (bytevector-u8-ref pxl 0))
	     (bytevector-u8-set! bits (+ idx 1) (bytevector-u8-ref pxl 1))
	     (bytevector-u8-set! bits (+ idx 2) (bytevector-u8-ref pxl 2))))))

(define (image-pixel-set!-index img i pxl)
  (let* ((idx (* i 3)))
    (if (or (< idx 0) (>= idx (image-data-size img))) (throw 'out-of-bounds)
      (let* ((bits (image-bits img)))
	     (bytevector-u8-set! bits idx (bytevector-u8-ref pxl 0))
	     (bytevector-u8-set! bits (+ idx 1) (bytevector-u8-ref pxl 1))
	     (bytevector-u8-set! bits (+ idx 2) (bytevector-u8-ref pxl 2))))))

(define (read-chars-until port pred)
  (let loop
      ((out '())
       (c (peek-char port)))
    (cond
     ((eof-object? c) (list->string (reverse! out)))
     ((pred c) (list->string (reverse! out)))
     (else
      (read-char port)
      (loop (cons c out)
	    (peek-char port))))))

(define (read-until-whitespace port)
  (read-chars-until port char-whitespace?))

(define (read-whitespace port)
  (read-chars-until port (lambda (c) (not (char-whitespace? c)))))

(define (read-ppm-header port)
  (define (hassert! proc)
    (if (not (proc)) (throw 'invalid-ppm-format)))
  (let* ((a #f) (b #f) (c #f) (d #f))
    (set! a (read-until-whitespace port))
    (read-whitespace port)
    (set! b (read-until-whitespace port))
    (read-whitespace port)
    (set! c (read-until-whitespace port))
    (read-whitespace port)
    (set! d (read-until-whitespace port))
    (read-whitespace port)
    (hassert! (lambda () (string=? a "P6")))
    (hassert! (lambda () (string=? d "255")))
    (cons (string->number b)
	  (string->number c))))

(define (ppm->image port)
  (let* ((fmt (read-ppm-header port))
	 (len (rgb-data-size (car fmt) (cdr fmt)))
	 (img (make-image (car fmt) (cdr fmt))))
    (read-bytevector! (image-bits img) port 0 len)
    img))

(define (image->ppm img port)
  (let* ((len (image-data-size img)))
    (display "P6" port)
    (newline port)
    (display (image-width img) port)
    (display " " port)
    (display (image-height img) port)
    (display " " port)
    (display 255 port)
    (newline port)
    (write-bytevector (image-bits img) port)))


(define (steg-encode-in-pixel byte pxl)
  (let* ((rlb (logand (ash byte -5) 7))
	 (glb (logand (ash byte -2) 7))
	 (blb (logand byte 3)))
    (bytevector
     (logior (logand (bytevector-u8-ref pxl 0) #xf8) rlb)
     (logior (logand (bytevector-u8-ref pxl 1) #xf8) glb)
     (logior (logand (bytevector-u8-ref pxl 2) #xfc) blb))))

(define (steg-decode-from-pixel pxl)
  (let* ((rlb (logand (bytevector-u8-ref pxl 0) #x7))
	 (glb (logand (bytevector-u8-ref pxl 1) #x7))
	 (blb (logand (bytevector-u8-ref pxl 2) #x3)))
    (logior (ash rlb 5) (ash glb 2) blb)))

(define (u32->bytevector u32)
  (bytevector
   (logand (ash u32 -24) #xff)
   (logand (ash u32 -16) #xff)
   (logand (ash u32 -8) #xff)
   (logand u32 #xff)))

(define (bytevector->u32 bv)
  (logior
   (ash (bytevector-u8-ref bv 0) 24)
   (ash (bytevector-u8-ref bv 1) 16)
   (ash (bytevector-u8-ref bv 2) 8)
   (bytevector-u8-ref bv 3)))

(define (steg-embed img msg)
  (let* ((w (image-width img))
	 (h (image-height img))
	 (new-img (make-image (image-width img) (image-height img)))
	 (msg-len (bytevector-length msg))
	 (msg-len-bv (u32->bytevector msg-len))
	 (total-len (+ msg-len 4)))
     (if (< (image-data-size img) (* total-len 3))
	(throw 'data-wont-fit))
    (let loop ((i 0))
      (cond
       ((>= i (bytevector-length msg-len-bv)))
       (else
	(image-pixel-set!-index
	 new-img i
	 (steg-encode-in-pixel
	  (bytevector-u8-ref msg-len-bv i)
	  (image-pixel-ref-index img i)))
	(loop (+ i 1)))))
    (let loop ((i 0)
	       (i2 (bytevector-length msg-len-bv)))
      (cond
       ((>= (* i2 3) (image-data-size img)))
       (else
	(image-pixel-set!-index
	 new-img i2
	 (if (>= i (bytevector-length msg))
	     (image-pixel-ref-index img i2)
	     (steg-encode-in-pixel
	      (bytevector-u8-ref msg i)
	      (image-pixel-ref-index img i2))))
	(loop (+ i 1) (+ i2 1)))))
    new-img))

(define (steg-extract img)
  (define (steg-extract-length img)
    (if (< (image-data-size img) 12)
	(throw 'data-wont-fit)
	(bytevector->u32
	 (bytevector
	  (steg-decode-from-pixel
	   (image-pixel-ref-index img 0))
	  (steg-decode-from-pixel
	   (image-pixel-ref-index img 1))
	  (steg-decode-from-pixel
	   (image-pixel-ref-index img 2))
	  (steg-decode-from-pixel
	   (image-pixel-ref-index img 3))))))
	   
  (let* ((w (image-width img))
	 (h (image-height img))
	 (msg-len (steg-extract-length img))
	 (total-len (+ msg-len 4))
	 (new-bv (make-bytevector msg-len 0)))
    (let loop ((i 0)
	       (i2 4))
      (cond ((>= i msg-len) new-bv)
	    ((>= (* i 3) (image-data-size img)) new-bv)
	    (else
	     (bytevector-u8-set! new-bv i (steg-decode-from-pixel (image-pixel-ref-index img i2)))
	     (loop (+ i 1) (+ i2 1)))))
    new-bv))

(define (read-file port)
  (let* ((bv (get-bytevector-all port)))
    (if (eof-object? bv) (bytevector) bv)))

(define (main)
  (define (run-decode fn)
    (catch 'invalid-ppm-format
	   (lambda ()
	     (catch 'data-wont-fit
		    (lambda ()
		      (call-with-input-file fn
			(lambda (port)
			  (write-bytevector
			   (steg-extract
			    (ppm->image port))))))
		    (lambda x
		      (display "image too small to hide steganographic data\n" (current-error-port))
		      (exit #f))))
	   (lambda x
	     (display "invalid image format\n" (current-error-port))
	     (exit #f))))
  (define (run-encode fn1 fn2 data)
    (catch 'invalid-ppm-format
	   (lambda ()
	     (catch 'data-wont-fit
		    (lambda ()
		      (call-with-input-file fn1
			(lambda (inp)
			  (call-with-output-file fn2
			    (lambda (outp)
			      (image->ppm
			       (steg-embed
				(ppm->image inp)
				data)
			       outp))))))
		    (lambda x
		      (display "image too small to hold embedded data\n" (current-error-port))
		      (exit #f))))
	   (lambda x
	     (display "invalid image format\n" (current-error-port))
	     (exit #f))))
  (define (usage)
    (display
     (string-append
      "usage:\n"
      "to encode:\n"
      "\tguile -s stegembed.scm [infile] [outfile]\n"
      "to decode:\n"
      "\tguile -s stegembed.scm -d [infile]\n")))
  (let* ((args (program-arguments)))
    (if (or
	 (null? (cdr args))
	 (null? (cddr args)))
	(usage)
	(if (string=? (cadr args) "-d")
	    (run-decode (caddr args))
	    (run-encode (cadr args) (caddr args) (read-file (current-input-port)))))))

(main)
