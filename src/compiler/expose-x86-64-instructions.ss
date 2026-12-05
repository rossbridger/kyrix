(library (compiler expose-x86-64-instructions)
  (export expose-x86-64-instructions)
  (import (chezscheme)
	  (nanopass)
	  (compiler helpers)
	  (compiler ir))

  (define-pass expose-x86-64-instructions : L28 (x) -> L29 ()
    (definitions
      (define binop->inst
	(lambda (binop)
	  (case binop
	    [(+) 'addq]
	    [(-) 'subq]
	    [(logand) 'andq]
	    [(logor) 'orq]
	    [else (error who "unexpected binop ~s" binop)])))
      (define relop->jcc
	(lambda (relop)
	  (case relop
	    [(=) 'je]
	    [(<) 'jl]
	    [(<=) 'jle]
	    [(>) 'jg]
	    [(>=) 'jge]
	    [else (error who "unexpected relop ~s" relop)])))
      (define negate-jcc
	(lambda (jcc)
	  (case jcc
	    [(je) 'jne]
	    [(jl) 'jge]
	    [(jle) 'jg]
	    [(jg) 'jle]
	    [(jge) 'jl]
	    [else (error who "unexpected jcc ~s" jcc)]))))
    (Memory : Memory (x) -> Memory ()
	    [(disp ,r ,offset)
	     (if (register? offset)
		 `(index ,r ,offset)
		 `(disp ,r ,offset))])
    (Location : Location (x) -> RegMem ())
    (Triv : Triv (x) -> MoveSource ()
	  [,l `(rip ,l)])
    (Statement : Statement (x) -> * (instr*)
	       [,l (list l)]
	       [(set! ,loc (,binop ,triv1 ,[Triv : triv2 -> opnd2]))
		(unless (equal? (unparse-L28 loc) (unparse-L28 triv1))
		  (error who "binop destination ~s differs from first operand" x))
		(let ([rm (Location loc)])
		  (list (case binop
			[(*) (in-context Instruction `(imulq ,opnd2 ,rm))]
			[(sra) (in-context Instruction `(sarq ,opnd2 ,rm))]
			[else (in-context Instruction
			        `(,(binop->inst binop) ,opnd2 ,rm))])))]
	       [(set! ,[Location : loc -> rm] ,l)
		(list (in-context Instruction `(leaq (rip ,l) ,rm)))]
	       [(set! ,[Location : loc -> rm] ,[Triv : triv -> msrc])
		(list (in-context Instruction `(movq ,msrc ,rm)))]
	       [(if (,relop ,[Triv : triv1 -> opnd1] ,[Triv : triv2 -> opnd2]) (jump ,l))
		(list (in-context Instruction `(cmpq ,opnd2 ,opnd1))
		      (in-context Instruction `(,(relop->jcc relop) ,l)))]
	       [(if (not (,relop ,[Triv : triv1 -> opnd1] ,[Triv : triv2 -> opnd2])) (jump ,l))
		(list (in-context Instruction `(cmpq ,opnd2 ,opnd1))
		      (in-context Instruction
		        `(,(negate-jcc (relop->jcc relop)) ,l)))]
	       [(jump ,l) (list (in-context Instruction `(jmp ,l)))]
	       [(jump ,[Triv : triv -> msrc]) (list (in-context Instruction `(jmp ,msrc)))]
	       [else (error who "unexpected statement ~s" x)])
    (Program : Program (x) -> Program ()
	     [(code ,stmt* ...)
	      `(code ,(apply append (map Statement stmt*)) ...)])))
