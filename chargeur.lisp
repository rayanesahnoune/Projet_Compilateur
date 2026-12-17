(defvar *prochaine-adresse* +debut-code+)
(defvar *etiquettes* (make-hash-table))

(defparameter *instructions-saut* '(JMP JSR JEQ JNE JL JG JLE JGE))

(defun reinitialiser-chargeur ()
  (setf *prochaine-adresse* +debut-code+)
  (clrhash *etiquettes*)
  'ok)

(defun etiquette-p (instr)
  (eq (first instr) 'LABEL))

(defun passe-1 (code)
  (let ((adr *prochaine-adresse*))
    (dolist (instr code)
      (if (etiquette-p instr)
          (let ((nom (second instr)))
            (when (gethash nom *etiquettes*)
              (error "Étiquette définie deux fois : ~a" nom))
            (setf (gethash nom *etiquettes*) adr))
          (incf adr)))))

(defun adresse-etiquette (nom)
  (multiple-value-bind (adr trouvee) (gethash nom *etiquettes*)
    (if trouvee adr (error "Étiquette inconnue : ~a" nom))))

(defun resoudre-operande (op)
  (if (and (consp op) (eq (car op) :LABEL))
      (list :CONST (adresse-etiquette (second op)))
      op))

(defun resoudre (instr)
  (resoudre-saut (cons (first instr) (mapcar #'resoudre-operande (rest instr)))))

(defun resoudre-saut (instr)
  (let ((cible (second instr)))
    (if (and (member (first instr) *instructions-saut*)
             (symbolp cible)
             (not (registre-p cible)))
        (list (first instr) (adresse-etiquette cible))
        instr)))

(defun passe-2 (code)
  (dolist (instr code)
    (unless (etiquette-p instr)
      (ecrire-mem *prochaine-adresse* (resoudre instr))
      (incf *prochaine-adresse*))))

(defun charger-code (code)
  (let ((debut *prochaine-adresse*)
        (code  (append code '((HALT)))))
    (passe-1 code)
    (passe-2 code)
    debut))

(defun lire-fichier-asm (nom-fichier)
  (with-open-file (f nom-fichier :direction :input)
    (loop for instr = (read f nil nil)
          while instr
          collect instr)))

(defun charger-fichier (nom-fichier)
  (charger-code (lire-fichier-asm nom-fichier)))

(defun afficher-code (&optional (debut +debut-code+) (fin *prochaine-adresse*))
  (loop for a from debut below fin
        do (format t "~5d : ~a~%" a (lire-mem a))))

(defun afficher-etiquettes ()
  (maphash (lambda (nom adr) (format t "~a -> ~a~%" nom adr)) *etiquettes*))