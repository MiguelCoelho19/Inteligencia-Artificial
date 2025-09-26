(defun alfabeta (estado tempo-limite profMax computador oponente &optional (depth 0) (maximizingPlayer T) (alfa -100000) (beta 100000))
  "Algoritmo minimax com cortes alfabeta, recebe o estado para ser analisado, o tempo limite em milisegundos, a profundidade maxima, o valor que representa o computador e o valor que representa o seu oponente"
  (cond
      ((not (< (get-internal-real-time) tempo-limite)) 0)
      ((solucaop estado) (incrementar-avaliados)(avaliacao estado computador))
      ((= depth profMax) (incrementar-cortes 'depth)(incrementar-avaliados)(avaliacao estado computador))
      (T (let ((sucessores (cond ((equal maximizingPlayer T) (ordenar-nos 'max (sucessores estado computador) computador))
                                 (T (ordenar-nos 'min (sucessores estado oponente) computador))))
               (fun (cond ((equal maximizingPlayer T) 'max)(T 'min)))
               (value (cond ((equal maximizingPlayer T) -100000)(T 100000))))
            (for-each fun estado sucessores tempo-limite profMax computador oponente depth maximizingPlayer alfa beta value)
          )
       )
   )
)

(defun for-each (fun estado sucessores tempo-limite profMax computador oponente depth maximizingPlayer alfa beta value)
  "Funcao auxiliar do alfabeta, recebe a funcao de comparacao (max ou min), o estado para ser analisado, lista de sucessores, o tempo limite em milisegundos, a profundidade maxima, o valor que representa o computador, o valor que representa o seu oponente, profundidade atual, valor boleano (T se for o computador a jogar), valor alfa, valor beta e o melhor valor (segundo a funcao de comparacao)"
  (cond 
    ((not (< (get-internal-real-time) tempo-limite)) (cond ((= depth 0) (criar-default "variaveis.dat"))) 0)
    ((null sucessores) value)
    ((and (equal fun 'max) (not (< alfa beta))) (incrementar-cortes 'alfa) value)
    ((and (equal fun 'min) (not (< alfa beta))) (incrementar-cortes 'beta) value)
    (T (let* ((alfabeta (cond((pontuacoes-diferentes estado (car sucessores))
                                     (alfabeta (car sucessores) tempo-limite profMax computador oponente (+ depth 1) maximizingPlayer alfa beta))
                             (T 
                                     (alfabeta (car sucessores) tempo-limite profMax computador oponente (+ depth 1) (not maximizingPlayer) alfa beta))
                         ))
              (newValue (funcall fun value alfabeta)))
           (cond
             ((and (< value alfabeta) (= depth 0)) (guardar-avaliacao alfabeta)(guardar-estado (car sucessores)))
            )
           (cond
              ((equal maximizingPlayer T) (for-each fun estado (cdr sucessores) tempo-limite profMax computador oponente depth maximizingPlayer (max alfa newValue) beta newValue))
              (T (for-each fun estado (cdr sucessores) tempo-limite profMax computador oponente depth maximizingPlayer alfa (min beta newValue) newValue))
            )
        )
     )
  )
)

(defun ordenar-nos(fun sucessores computador)
  "Ordena os nos sucessores decrecentemente se for max ou crecentemente se for min"
  (cond
   ((equal fun 'max)(sort sucessores '> :key #'(lambda (sucessor)(avaliacao sucessor computador))))
   (T (sort sucessores '< :key #'(lambda (sucessor)(avaliacao sucessor computador))))
   )
)