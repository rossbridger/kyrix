;; Run from the repository root:
;;   scheme --libdirs src --script src/test/test-x86-64-instructions.ss
(import (chezscheme)
	(nanopass)
	(compiler helpers)
	(compiler ir)
	(compiler expose-x86-64-instructions)
	(compiler generate-x86-64))

(define-parser parse-L28 L28)
(define-parser parse-L29 L29)

(define failures 0)

(define (fail name fmt . args)
  (set! failures (+ failures 1))
  (printf "FAIL ~a: ~?\n" name fmt args))

(define (lower src)
  (unparse-L29 (expose-x86-64-instructions (parse-L28 src)) #t))

(define (check-lower name src expected)
  (let ([out (guard (e [#t e]) (lower src))])
    (unless (equal? out expected)
      (fail name "expected ~s\n  got ~s" expected out))))

(define (rejects? thunk)
  (guard (e [#t #t]) (thunk) #f))

(define (check-rejected-L29 name src)
  (unless (rejects? (lambda () (parse-L29 src)))
    (fail name "L29 parser accepted ~s" src)))

(define (check-rejected-lowering name src)
  (unless (rejects? (lambda () (lower src)))
    (fail name "lowering accepted ~s" src)))

(define (check-asm name src expected-lines)
  (let* ([asm (with-output-to-string
		(lambda ()
		  (generate-x86-64 (expose-x86-64-instructions (parse-L28 src)))))]
	 [lines (let loop ([cs (string->list asm)] [cur '()] [acc '()])
		  (cond
		   [(null? cs) (reverse acc)]
		   [(char=? (car cs) #\newline)
		    (loop (cdr cs) '() (cons (list->string (reverse cur)) acc))]
		   [else (loop (cdr cs) (cons (car cs) cur) acc)]))]
	 [body (let drop ([ls lines])
		 (if (string=? (car ls) "    leaq _scheme_exit(%rip), %r15")
		     (let take ([ls (cdr ls)])
		       (if (string=? (car ls) "_scheme_exit:")
			   '()
			   (cons (car ls) (take (cdr ls)))))
		     (drop (cdr ls))))])
    (unless (equal? body expected-lines)
      (fail name "expected ~s\n  got ~s" expected-lines body))))

;; Lowering L28 statements to instructions.
(check-lower "move"
  '(code (set! rax 5) (set! rax 9999999999) (set! (disp rbp 8) rax)
	 (set! rax (disp rbp rcx)))
  '(code (movq 5 rax) (movq 9999999999 rax) (movq rax (disp rbp 8))
	 (movq (index rbp rcx) rax)))

(check-lower "binops"
  '(code (set! rax (+ rax 3)) (set! (disp rbp 8) (- (disp rbp 8) rax))
	 (set! rax (* rax (disp rbp 16))) (set! rax (sra rax 3))
	 (set! rax (logand rax 7)) (set! rax (logor rax rcx)))
  '(code (addq 3 rax) (subq rax (disp rbp 8)) (imulq (disp rbp 16) rax)
	 (sarq 3 rax) (andq 7 rax) (orq rcx rax)))

(check-lower "labels and jumps"
  '(code (set! r8 f$1) f$1 (if (< rax 3) (jump c$2))
	 (if (not (= rax (disp rbp 0))) (jump c$2)) (jump f$1) (jump r15)
	 (jump (disp rbp 8)))
  '(code (leaq (rip f$1) r8) f$1 (cmpq 3 rax) (jl c$2)
	 (cmpq (disp rbp 0) rax) (jne c$2) (jmp f$1) (jmp r15)
	 (jmp (disp rbp 8))))

(check-lower "negated relops"
  '(code (if (not (< rax 1)) (jump a$1)) (if (not (<= rax 1)) (jump a$1))
	 (if (not (> rax 1)) (jump a$1)) (if (not (>= rax 1)) (jump a$1)))
  '(code (cmpq 1 rax) (jge a$1) (cmpq 1 rax) (jg a$1)
	 (cmpq 1 rax) (jle a$1) (cmpq 1 rax) (jl a$1)))

;; Operand constraints that L29 enforces.
(check-rejected-lowering "imm64 arithmetic operand" '(code (set! rax (+ rax 9999999999))))
(check-rejected-lowering "imulq memory destination" '(code (set! (disp rbp 8) (* (disp rbp 8) rax))))
(check-rejected-lowering "shift count out of range" '(code (set! rax (sra rax 64))))
(check-rejected-lowering "binop not in two-address form" '(code (set! rax (+ rcx 1))))
(check-rejected-L29 "immediate destination" '(code (movq rax 5)))
(check-rejected-L29 "leaq register source" '(code (leaq rax rbx)))
(check-rejected-L29 "jcc register target" '(code (je rax)))
(check-rejected-L29 "disp out of int32 range" '(code (movq (disp rbp 9999999999) rax)))
(when (rejects? (lambda () (parse-L29 '(code (pushq rbx) (popq rbx) (ret)))))
  (fail "push/pop/ret" "L29 parser rejected push/pop/ret"))

;; Printing L29 as AT&T assembly.
(check-asm "assembly"
  '(code (set! rax 5) (set! (disp rbp 8) rax) (set! rax (disp rbp rcx))
	 (set! rax (+ rax 3)) (set! r8 f$1) f$1 (if (< rax 3) (jump c$2))
	 (if (not (= rax 0)) (jump c$2)) (jump f$1) (jump r15)
	 (jump (disp rbp 8)))
  '("    movq $5, %rax"
    "    movq %rax, 8(%rbp)"
    "    movq (%rbp,%rcx), %rax"
    "    addq $3, %rax"
    "    leaq L1(%rip), %r8"
    "L1:"
    "    cmpq $3, %rax"
    "    jl L2"
    "    cmpq $0, %rax"
    "    jne L2"
    "    jmp L1"
    "    jmp *%r15"
    "    jmp *8(%rbp)"))

(if (zero? failures)
    (printf "All x86-64 instruction tests passed.\n")
    (begin (printf "~a failure(s)\n" failures) (exit 1)))
