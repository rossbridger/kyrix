(library (compiler generate-x86-64)
  (export generate-x86-64)
  (import (chezscheme)
	  (nanopass)
	  (compiler helpers)
	  (compiler ir))

  (define-pass generate-x86-64 : L29 (x) -> * ()
    (definitions
      (define-syntax emit-program
	(syntax-rules ()
	  [(_ code code* ...)
	   (begin
	     (emit ".globl _scheme_entry")
	     (emit-label "_scheme_entry")
	     (emit 'pushq 'rbx)
	     (emit 'pushq 'rbp)
	     (emit 'pushq 'r12)
	     (emit 'pushq 'r13)
	     (emit 'pushq 'r14)
	     (emit 'pushq 'r15)
	     (emit 'movq 'rdi 'rbp)
	     (emit 'leaq "_scheme_exit(%rip)" 'r15)
	     code code* ...
	     (emit-label "_scheme_exit")
	     (emit 'popq 'r15)
	     (emit 'popq 'r14)
	     (emit 'popq 'r13)
	     (emit 'popq 'r12)
	     (emit 'popq 'rbp)
	     (emit 'popq 'rbx)
	     (emit 'ret))])))
    (Memory : Memory (x) -> * (str)
	    [(disp ,r ,n) (format "~s(%~s)" n r)]
	    [(index ,r1 ,r2) (format "(%~s,%~s)" r1 r2)]
	    [(rip ,l) (format "~a(%rip)" (label->x86-64-label l))])
    (Operand : Operand (x) -> * (rand)
	     [,mem (Memory mem)]
	     [else x])
    (RegMem : RegMem (x) -> * (rand)
	    [,mem (Memory mem)]
	    [else x])
    (MoveSource : MoveSource (x) -> * (rand)
		[,mem (Memory mem)]
		[else x])
    (JumpTarget : JumpTarget (x) -> * (str)
		[,l (label->x86-64-label l)]
		[,r (format "*%~s" r)]
		[,mem (format "*~a" (Memory mem))])
    (Instruction : Instruction (x) -> * ()
		 [,l (emit-label l)]
		 [(movq ,msrc ,rm) (emit 'movq (MoveSource msrc) (RegMem rm))]
		 [(leaq ,mem ,r) (emit 'leaq (Memory mem) r)]
		 [(,binop ,opnd ,rm) (emit binop (Operand opnd) (RegMem rm))]
		 [(imulq ,opnd ,r) (emit 'imulq (Operand opnd) r)]
		 [(sarq ,k ,rm) (emit 'sarq k (RegMem rm))]
		 [(cmpq ,opnd ,rm) (emit 'cmpq (Operand opnd) (RegMem rm))]
		 [(jmp ,target) (emit 'jmp (JumpTarget target))]
		 [(,jcc ,l) (emit jcc (label->x86-64-label l))]
		 [(pushq ,opnd) (emit 'pushq (Operand opnd))]
		 [(popq ,rm) (emit 'popq (RegMem rm))]
		 [(ret) (emit 'ret)])
    (Program : Program (x) -> * ()
	     [(code ,instr* ...)
	      (emit-program (for-each Instruction instr*))])))
