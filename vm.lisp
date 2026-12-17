;;;; =====================================================================
;;;;  vm.lisp — ÉTAPE 1 : la mémoire et les registres
;;;; =====================================================================

;;; ---------------------------------------------------------------------
;;; 1. Le plan mémoire (celui du cours, agrandi pour avoir de la place)
;;; ---------------------------------------------------------------------
;;;    0            jamais utilisée (sert à détecter les erreurs)
;;;    1  – 20      zone système
;;;    21 – 999     variables globales puis tas
;;;    1000 – 4999  pile (BP = 1000, elle monte)
;;;    5000 – ...   code
(defconstant +taille-memoire+ 10000)
(defconstant +debut-pile+     1000)   ; BP
(defconstant +fin-pile+       4999)   ; au-delà : débordement de pile
(defconstant +debut-code+     5000)

;;; ---------------------------------------------------------------------
;;; 2. La mémoire : un tableau
;;; ---------------------------------------------------------------------
(defvar *memoire* (make-array +taille-memoire+ :initial-element 0))

(defun lire-mem (adresse)
  (verifier-adresse adresse)
  (aref *memoire* adresse))

(defun ecrire-mem (adresse valeur)
  (verifier-adresse adresse)
  (setf (aref *memoire* adresse) valeur))

(defun verifier-adresse (adresse)
  (unless (and (integerp adresse) (< 0 adresse +taille-memoire+))
    (error "Adresse mémoire invalide : ~a" adresse)))

;;; ---------------------------------------------------------------------
;;; 3. Les registres : une table de hachage  nom -> valeur
;;;    R0 R1 R2 : calcul      SP : sommet de pile      FP : cadre
;;;    PC : prochaine instruction      BP : base de la pile
;;;    DPP DE DPG : drapeaux de CMP (plus petit, égal, plus grand)
;;; ---------------------------------------------------------------------
(defvar *registres* (make-hash-table))

(defparameter *noms-registres* '(R0 R1 R2 SP FP PC BP DPP DE DPG))

(defun registre-p (x)
  (member x *noms-registres*))

(defun lire-reg (nom)
  (unless (registre-p nom) (error "Registre inconnu : ~a" nom))
  (gethash nom *registres*))

(defun ecrire-reg (nom valeur)
  (unless (registre-p nom) (error "Registre inconnu : ~a" nom))
  (setf (gethash nom *registres*) valeur))

;;; ---------------------------------------------------------------------
;;; 4. Remettre la machine à zéro
;;; ---------------------------------------------------------------------
(defun initialiser-vm ()
  (fill *memoire* 0)
  (clrhash *globales*)
  (dolist (r *noms-registres*) (ecrire-reg r 0))
  (ecrire-reg 'BP +debut-pile+)        ; base de la pile
  (ecrire-reg 'SP (1- +debut-pile+))   ; pile vide : SP juste sous la 1re case
  (ecrire-reg 'FP (1- +debut-pile+))
  (ecrire-reg 'PC +debut-code+)
  'ok)

;;; ---------------------------------------------------------------------
;;; 5. Afficher l'état (indispensable pour déboguer)
;;; ---------------------------------------------------------------------
(defun afficher-registres ()
  (dolist (r *noms-registres*)
    (format t "~4a = ~a~%" r (lire-reg r))))

(defun afficher-pile ()
  (format t "--- pile (du sommet vers le bas) ---~%")
  (loop for a from (lire-reg 'SP) downto +debut-pile+
        do (format t "~5d : ~a~a~a~%" a (lire-mem a)
                   (if (= a (lire-reg 'SP)) "   <- SP" "")
                   (if (= a (lire-reg 'FP)) "   <- FP" ""))))

;;;; =====================================================================
;;;;  ÉTAPE 2 : les opérandes
;;;;  Un opérande, c'est ce qu'il y a après le nom d'une instruction.
;;;;  Dans (MOVE (:CONST 5) R0), il y a 2 opérandes : (:CONST 5) et R0.
;;;;
;;;;    Dans le cours     Dans notre ASM        Signification
;;;;    #5                (:CONST 5)            la valeur 5
;;;;    R0                R0                    le contenu du registre R0
;;;;    -1(FP)            (:FP -1)              la case mémoire FP - 1
;;;;    4(R1)             (:IND R1 4)           la case mémoire R1 + 4
;;;;    (R1)              (:IND R1 0)           la case mémoire R1
;;;;    500               500                   la case mémoire 500
;;;; =====================================================================

(defvar *globales* (make-hash-table))

(defun globale-p (op) (and (consp op) (eq (car op) :GLOBAL)))

(defun lire-globale (nom)
  (multiple-value-bind (v trouvee) (gethash nom *globales*)
    (if trouvee v (error "Variable inconnue : ~a" nom))))

(defun constante-p (op) (and (consp op) (eq (car op) :CONST)))

;;; Adresse mémoire désignée par un opérande (pour LOAD, STORE...)
(defun adresse (op)
  (cond ((integerp op) op)                                    ; 500
        ((and (consp op) (eq (car op) :FP))                   ; (:FP -1)
         (+ (lire-reg 'FP) (second op)))
        ((and (consp op) (eq (car op) :IND))                  ; (:IND R1 4)
         (+ (lire-reg (second op)) (third op)))
        (t (error "Cet opérande ne désigne pas une case mémoire : ~a" op))))

;;; VALEUR d'un opérande source : on lit ce qu'il désigne
(defun valeur (op)
  (cond ((constante-p op) (second op))      ; (:CONST 5)  -> 5
        ((registre-p op)  (lire-reg op))    ; R0          -> contenu de R0
        ((globale-p op)   (lire-globale (second op)))
        (t (lire-mem (adresse op)))))       ; (:FP -1)... -> contenu de la case

;;; ÉCRIRE dans un opérande destination
(defun ecrire-dest (op v)
  (cond ((constante-p op) (error "On ne peut pas écrire dans une constante : ~a" op))
        ((registre-p op)  (ecrire-reg op v))
        ((globale-p op)   (setf (gethash (second op) *globales*) v))
        (t (ecrire-mem (adresse op) v))))

;;;; =====================================================================
;;;;  ÉTAPE 3 : exécuter UNE instruction de calcul
;;;;  Convention du cours :  (OP src dest)  signifie  dest <- dest OP src
;;;;     (MOVE src dest)   dest <- src
;;;;     (ADD  src dest)   dest <- dest + src
;;;;     (SUB  src dest)   dest <- dest - src
;;;;     (MULT src dest)   dest <- dest * src
;;;;     (DIV  src dest)   dest <- dest / src   (division entière)
;;;;     (INCR dest)       dest <- dest + 1
;;;;     (DECR dest)       dest <- dest - 1
;;;;     (NOP)             ne fait rien
;;;; =====================================================================

(defun executer-instruction (instr)
  (let ((op   (first instr))     ; le nom de l'instruction : MOVE, ADD...
        (arg1 (second instr))    ; 1er opérande
        (arg2 (third instr)))    ; 2e opérande
    (case op
      (MOVE (ecrire-dest arg2 (valeur arg1)))
      (ADD  (ecrire-dest arg2 (+ (valeur arg2) (valeur arg1))))
      (SUB  (ecrire-dest arg2 (- (valeur arg2) (valeur arg1))))
      (MULT (ecrire-dest arg2 (* (valeur arg2) (valeur arg1))))
      (DIV  (if (zerop (valeur arg1))
                (error "Division par zéro : ~a" instr)
                (ecrire-dest arg2 (truncate (valeur arg2) (valeur arg1)))))
      (INCR (ecrire-dest arg1 (+ (valeur arg1) 1)))
      (DECR (ecrire-dest arg1 (- (valeur arg1) 1)))
      ;; --- étape 4 : la pile et la mémoire ---
      (PUSH  (empiler (valeur arg1)))
      (POP   (ecrire-dest arg1 (depiler)))
      (LOAD  (ecrire-dest arg2 (lire-mem (adresse arg1))))   ; (LOAD adr reg)
      (STORE (ecrire-mem (adresse arg2) (valeur arg1)))      ; (STORE reg adr)
      (CMP  (comparer (valeur arg1) (valeur arg2)))
      (JMP  (sauter arg1))
      (JEQ  (when (drapeau 'DE) (sauter arg1)))
      (JNE  (unless (drapeau 'DE) (sauter arg1)))
      (JL   (when (drapeau 'DPP) (sauter arg1)))
      (JG   (when (drapeau 'DPG) (sauter arg1)))
      (JLE  (unless (drapeau 'DPG) (sauter arg1)))
      (JGE  (unless (drapeau 'DPP) (sauter arg1)))
      (JSR  (empiler (lire-reg 'PC))
            (sauter arg1))
      (RTN  (ecrire-reg 'PC (depiler)))
      (PRIM (executer-primitive arg1 arg2))
      (NOP  nil)
      (t    (error "Instruction inconnue : ~a" instr)))))

;;;; =====================================================================
;;;;  ÉTAPE 4 : la pile
;;;;  La pile MONTE (de 1000 vers 4999).
;;;;  SP pointe sur la DERNIÈRE valeur empilée (999 = pile vide).
;;;;
;;;;     PUSH : SP monte d'une case, PUIS on écrit dans la case SP
;;;;     POP  : on lit la case SP, PUIS SP descend d'une case
;;;;
;;;;  Instructions ajoutées dans executer-instruction :
;;;;     (PUSH src)        empile la valeur de src
;;;;     (POP dest)        dépile dans dest
;;;;     (LOAD adr reg)    reg <- la case mémoire adr      ex. (LOAD (:FP -1) R0)
;;;;     (STORE reg adr)   la case mémoire adr <- reg      ex. (STORE R0 (:FP 4))
;;;; =====================================================================

(defun empiler (v)
  (let ((nouveau-sp (+ (lire-reg 'SP) 1)))
    (when (> nouveau-sp +fin-pile+)
      (error "Débordement de pile (trop de PUSH ou récursion infinie)"))
    (ecrire-reg 'SP nouveau-sp)
    (ecrire-mem nouveau-sp v)))

(defun depiler ()
  (let ((sp (lire-reg 'SP)))
    (when (< sp +debut-pile+)
      (error "Pile vide : POP impossible"))
    (ecrire-reg 'SP (- sp 1))
    (lire-mem sp)))

;;;; =====================================================================
;;;;  ÉTAPES 5 et 6 : les sauts et la boucle d'exécution
;;;; =====================================================================

(defun comparer (a b)
  (if (and (realp a) (realp b))
      (progn (ecrire-reg 'DPP (if (< a b) 1 0))
             (ecrire-reg 'DE  (if (= a b) 1 0))
             (ecrire-reg 'DPG (if (> a b) 1 0)))
      (progn (ecrire-reg 'DPP 0)
             (ecrire-reg 'DE  (if (eql a b) 1 0))
             (ecrire-reg 'DPG 0))))

(defun drapeau (nom)
  (= (lire-reg nom) 1))

(defun sauter (cible)
  (ecrire-reg 'PC (if (integerp cible) cible (valeur cible))))

(defun executer (debut &optional (max-instructions 10000000))
  (ecrire-reg 'PC debut)
  (loop repeat max-instructions
        do (let ((pc (lire-reg 'PC)))
             (unless (<= +debut-code+ pc (1- +taille-memoire+))
               (error "PC hors de la zone de code : ~a" pc))
             (let ((instr (lire-mem pc)))
               (unless (consp instr)
                 (error "Pas d'instruction à l'adresse ~a" pc))
               (when (eq (first instr) 'HALT)
                 (return-from executer (lire-reg 'R0)))
               (ecrire-reg 'PC (1+ pc))
               (executer-instruction instr))))
  (error "Trop d'instructions exécutées : boucle infinie ?"))

;;;; =====================================================================
;;;;  ÉTAPE 7 : les primitives
;;;;  (PRIM f n) : dépile n arguments, appelle la fonction Lisp f,
;;;;               met le résultat dans R0
;;;; =====================================================================

(defun executer-primitive (f n)
  (let ((args nil))
    (dotimes (i n) (push (depiler) args))
    (ecrire-reg 'R0 (apply (symbol-function f) args))))

;;; Les boîtes : une variable capturée par une fermeture vit dans une boîte
(defun %boite (v) (list v))
(defun %boite-valeur (b) (car b))
(defun %boite-modifier (b v) (setf (car b) v))

;;; Une fermeture : (:FERMETURE adresse-du-code boite1 boite2 ...)
(defun %creer-fermeture (code &rest boites) (list* :fermeture code boites))
(defun %fermeture-code (f) (second f))
(defun %fermeture-boite (f i) (nth (+ i 2) f))
(defun %fermeture-valeur (f i) (car (%fermeture-boite f i)))
(defun %fermeture-modifier (f i v) (setf (car (%fermeture-boite f i)) v))

(defun %modifier-car (c v) (setf (car c) v))
(defun %modifier-cdr (c v) (setf (cdr c) v))
(defun %modifier-gethash (k h v) (setf (gethash k h) v))