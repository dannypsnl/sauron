#lang racket

(provide latex-complete
         sauron-names
         symbol-groups
         subscripts
         superscripts)
(require mrlib/tex-table)

(define shorthand
  #hash(("\\" . "\\")
        ;;; logic
        ("forall" . "∀")
        ("all" . "∀")
        ("ex" . "∃")
        ("nex" . "∄")
        ("!=" . "≠")
        ("neq" . "≠")
        ("==" . "≡")
        ("equiv" . "≡")
        ("~=" . "≌")
        ("cong" . "≌")
        ("land" . "∧")
        ("lor" . "∨")
        ("neg" . "¬")
        ("top" . "⊤")
        ("bot" . "⊥")
        ("|-" . "⊢")
        ("n|-" . "⊬")
        ("-|" . "⊣")
        ("qed" . "∎")
        ;;; set
        ("0" . "∅")
        ("in" . "∈")
        ("nin" . "∉")
        ("cap" . "∩")
        ("intersect" . "∩")
        ("cup" . "∪")
        ("union" . "∪")
        ;;; arrow
        ("->" . "→")
        ("to" . "→")
        ("=>" . "⇒")
        (">>" . "≫")
        ("<-" . "←")
        ("<=" . "⇐")
        ("<->" . "↔")
        ("<=>" . "⇔")
        ("m>" . "↦")
        ("-->" . "⟶")
        ("u>" . "↑")
        ("U>" . "⇑")
        ("d>" . "↓")
        ("D>" . "⇓")
        ;;; greek
        ("ga" . "α")
        ("alpha" . "α")
        ("gb" . "β")
        ("beta" . "β")
        ("gd" . "δ")
        ("Gd" . "Δ")
        ("ge" . "ε")
        ("gg" . "γ")
        ("Gg" . "Γ")
        ("Gamma" . "Γ")
        ("gh" . "η")
        ("gi" . "ι")
        ("gk" . "κ")
        ("gl" . "λ")
        ("lam" . "λ")
        ("lambda" . "λ")
        ("Gl" . "Λ")
        ("gm" . "μ")
        ("gn" . "ν")
        ("go" . "ω")
        ("Go" . "Ω")
        ("gp" . "π")
        ("pi" . "π")
        ("Gp" . "Π")
        ("Pi" . "Π")
        ("gr" . "ρ")
        ("gs" . "σ")
        ("Gs" . "Σ")
        ("Sigma" . "Σ")
        ("gt" . "τ")
        ("gv" . "υ")
        ("Gv" . "Υ")
        ("gw" . "ϕ")
        ("Gw" . "Φ")
        ("gx" . "χ")
        ("gy" . "ψ")
        ("Gy" . "Ψ")
        ("gz" . "ζ")
        ("zeta" . "ζ")
        ;;; arith
        ("times" . "×")
        ("div" . "÷")
        ;;; misc
        (":" . "∶")
        ("::" . "∷")))

(define greek-letters
  '(("alpha" "α" "Α") ("beta" "β" "Β") ("gamma" "γ" "Γ") ("delta" "δ" "Δ")
                      ("epsilon" "ε" "Ε") ("zeta" "ζ" "Ζ") ("eta" "η" "Η") ("theta" "θ" "Θ")
                      ("iota" "ι" "Ι") ("kappa" "κ" "Κ") ("lambda" "λ" "Λ") ("mu" "μ" "Μ")
                      ("nu" "ν" "Ν") ("xi" "ξ" "Ξ") ("omicron" "ο" "Ο") ("pi" "π" "Π")
                      ("rho" "ρ" "Ρ") ("sigma" "σ" "Σ") ("tau" "τ" "Τ") ("upsilon" "υ" "Υ")
                      ("phi" "ϕ" "Φ") ("chi" "χ" "Χ") ("psi" "ψ" "Ψ") ("omega" "ω" "Ω")))
(define greek
  (for*/hash ([letter (in-list greek-letters)]
              [upper? '(#f #t)])
    (define name (car letter))
    (if upper?
        (values (string-append (string (char-upcase (string-ref name 0))) (substring name 1))
                (caddr letter))
        (values name (cadr letter)))))

(define arrows
  #hash(("right" . "→") ("left" . "←") ("up" . "↑") ("down" . "↓")
        ("<--" . "⟵") ("<-->" . "⟷")
        ("==>" . "⟹") ("<==" . "⟸") ("<==>" . "⟺")
        ("ud>" . "↕") ("UD>" . "⇕")
        ("ne>" . "↗") ("nw>" . "↖") ("se>" . "↘") ("sw>" . "↙")
        ("|->" . "↦") ("<-|" . "↤") ("|-->" . "⟼") ("|=>" . "⤇")
        ("->>" . "↠") ("<<-" . "↞") (">->" . "↣") ("<-<" . "↢")
        ("c->" . "↪") ("<-c" . "↩") ("hookrightarrow" . "↪") ("hookleftarrow" . "↩")
        ("~>" . "↝") ("<~" . "↜") ("<~>" . "↭") ("~~>" . "⇝")
        ("-/>" . "↛") ("</-" . "↚") ("<-/>" . "↮")
        ("=/>" . "⇏") ("</=" . "⇍") ("<=/>" . "⇎")
        ("-o" . "⊸") ("implies" . "⇒") ("iff" . "⇔") ("lightning" . "↯")))

(define relations
  #hash(("=" . "≡") ("!==" . "≢") ("nequiv" . "≢")
        ("=<" . "≤") ("le" . "≤") (">=" . "≥")
        ("!<" . "≮") ("!>" . "≯") ("!=<" . "≰") ("!>=" . "≱")
        ("<<" . "≪") ("<<<" . "⋘") (">>>" . "⋙")
        ("~" . "∼") ("!~" . "≁") ("~-" . "≃") ("=~" . "≅") ("iso" . "≅")
        ("~~" . "≈") ("!~~" . "≉")
        (":=" . "≔") ("=:" . "≕") ("=?" . "≟") ("?=" . "≟") ("^=" . "≙") ("=." . "≐")
        ("defeq" . "≝")))

(define logic
  #hash(("and" . "∧") ("&&" . "∧") ("or" . "∨") ("||" . "∨") ("not" . "¬")
        ("xor" . "⊻") ("nand" . "⊼") ("nor" . "⊽")
        ("nexists" . "∄") ("_|_" . "⊥")
        ("turnstile" . "⊢") ("|=" . "⊨") ("n|=" . "⊭") ("||-" . "⊩") ("|||-" . "⊪")
        ("therefore" . "∴") ("because" . "∵")))

(define sets
  #hash(("empty" . "∅") ("!in" . "∉")
        ("sub" . "⊂") ("sub=" . "⊆") ("!sub" . "⊄") ("!sub=" . "⊈")
        ("sup" . "⊃") ("sup=" . "⊇") ("!sup" . "⊅") ("!sup=" . "⊉")
        ("setminus" . "∖") ("complement" . "∁") ("powerset" . "℘") ("u+" . "⊎")
        ("nat" . "ℕ") ("integer" . "ℤ") ("rational" . "ℚ") ("real" . "ℝ") ("complex" . "ℂ")
        ("NN" . "ℕ") ("ZZ" . "ℤ") ("QQ" . "ℚ") ("RR" . "ℝ") ("CC" . "ℂ")))

(define operators
  #hash(("o" . "∘") ("compose" . "∘") ("." . "·") ("dot" . "·") ("*" . "∗") ("x" . "×")
        ("+-" . "±") ("-+" . "∓") (".-" . "∸")
        ("o+" . "⊕") ("o-" . "⊖") ("ox" . "⊗") ("o/" . "⊘") ("o." . "⊙") ("o*" . "⊛") ("o=" . "⊜")
        ("<|" . "◁") ("|>" . "▷")
        ("product" . "∏") ("coproduct" . "∐") ("integral" . "∫") ("infinity" . "∞")
        ("cbrt" . "∛")))

(define delimiters-and-marks
  #hash(("<|>" . "⋄") ("lfloor" . "⌊") ("rfloor" . "⌋") ("lceil" . "⌈") ("rceil" . "⌉")
        ("llbracket" . "⟦") ("rrbracket" . "⟧")
        ("ulcorner" . "⌜") ("urcorner" . "⌝") ("llcorner" . "⌞") ("lrcorner" . "⌟")
        ("..." . "…") ("ellipsis" . "…") ("dprime" . "″") ("tprime" . "‴")
        ("check" . "✓") ("cross" . "✗") ("box" . "□") ("blacksquare" . "■")
        ("section" . "§") ("paragraph" . "¶") ("degree" . "°")
        ("ell" . "ℓ") ("hbar" . "ℏ") ("beth" . "ℶ")))

(define (scripts mark plain scripted)
  (for/hash ([from (in-string plain)] [to (in-string scripted)])
    (values (string-append mark (string from)) (string to))))
(define subscripts
  (scripts "_" "0123456789+-=aehijklmnoprstuvx" "₀₁₂₃₄₅₆₇₈₉₊₋₌ₐₑₕᵢⱼₖₗₘₙₒₚᵣₛₜᵤᵥₓ"))
(define superscripts
  (scripts "^" "0123456789+-abcdefghijklmnoprstuvwxyz" "⁰¹²³⁴⁵⁶⁷⁸⁹⁺⁻ᵃᵇᶜᵈᵉᶠᵍʰⁱʲᵏˡᵐⁿᵒᵖʳˢᵗᵘᵛʷˣʸᶻ"))

(define tex
  (for/hash ([entry (in-list tex-shortcut-table)]
             #:unless (string=? (car entry) "newpage"))
    (values (car entry) (cadr entry))))

(define (merge . tables)
  (for*/fold ([merged (hash)]) ([table (in-list tables)] [(name symbol) (in-hash table)])
    (hash-set merged name symbol)))

(define sauron-tables
  (list greek arrows relations logic sets operators delimiters-and-marks shorthand))
(define sauron-names (apply merge sauron-tables))
(define latex-complete
  (merge tex subscripts superscripts sauron-names))

(define symbol-groups
  (list (cons "Greek letters" greek)
        (cons "Arrows" arrows)
        (cons "Relations" relations)
        (cons "Logic" logic)
        (cons "Sets" sets)
        (cons "Operators" operators)
        (cons "Delimiters and marks" delimiters-and-marks)))

(module+ test
  (require rackunit)

  (for ([names (list "alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu"
                     "Alpha Beta Gamma Delta Epsilon Zeta Eta Theta Iota Kappa Lambda Mu"
                     "nu xi omicron pi rho sigma tau upsilon phi chi psi omega"
                     "Nu Xi Omicron Pi Rho Sigma Tau Upsilon Phi Chi Psi Omega"
                     "-> => <- <-> <=> |-> ->> ~> := != >= |= x_1 x^2")]
        [symbols (list "α β γ δ ε ζ η θ ι κ λ μ"
                       "Α Β Γ Δ Ε Ζ Η Θ Ι Κ Λ Μ"
                       "ν ξ ο π ρ σ τ υ ϕ χ ψ ω"
                       "Ν Ξ Ο Π Ρ Σ Τ Υ Φ Χ Ψ Ω"
                       "→ ⇒ ← ↔ ⇔ ↦ ↠ ↝ ≔ ≠ ≥ ⊨ x₁ x²")])
    (define (words text) (regexp-split #rx" " text))
    (for ([name (words names)] [symbol (words symbols)])
      (define script (regexp-match #rx"^x([_^].)$" name))
      (check-equal? (if script
                        (string-append "x" (hash-ref latex-complete (cadr script)))
                        (hash-ref latex-complete name))
                    symbol)))

  (test-case "a name means one symbol in sauron's own tables"
    (for* ([table sauron-tables] [(name symbol) table])
      (check-equal? symbol (hash-ref sauron-names name) name)))

  (test-case "every entry is one visible character"
    (for ([(name symbol) latex-complete])
      (check-true (and (= 1 (string-length symbol)) (char-graphic? (string-ref symbol 0))) name))))
