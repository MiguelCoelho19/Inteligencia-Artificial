(defun bfs(no funObj funSuss operadores &optional abertos fechados)
  "Algoritmo de Procura de Largura Primeiro (BFS) Recebe: no inicial, funcao objetivo, funcao gerar sucessores e lista de operadores"
   (cond
       ((and(null abertos)(null fechados)) (bfs no funObj funSuss operadores (list no) fechados))
       ((null abertos)NIL)
       ((funcall funObj (car abertos)) (list (car abertos) (length abertos) (length fechados)))
       (T 
           (let ((next-nos (no-unicos (funcall funSuss (car abertos) operadores 'bfs) abertos fechados)))
             (bfs no funObj funSuss operadores (abertos-bfs (cdr abertos) next-nos) (append fechados (list (car abertos))))
           )
        )
    )
)

(defun dfs(no funObj funSuss operadores maxProf &optional abertos fechados)
  "Algoritmo de Procura de Profundidade Primeiro (DFS) Recebe: no inicial, funcao objetivo, funcao gerar sucessores, lista de operadores e a profundidade maxima"
   (cond
       ((and(null abertos)(null fechados)) (dfs no funObj funSuss operadores maxProf (list no) fechados))
       ((null abertos)NIL)
       (T
          (let ((next-nos  (no-unicos (funcall funSuss (car abertos) operadores 'dfs nil maxProf) abertos fechados)))
              (cond 
                   ((no-obj next-nos funObj) (list (no-obj next-nos funObj) (length abertos) (length fechados)))
                   (T (dfs no funObj funSuss operadores maxProf (abertos-dfs (cdr abertos) next-nos) (append fechados (list (car abertos)))))
               )
          )
        )
    )
)

(defun a* (no funObj funSuss funHen operadores &optional abertos fechados)
  "Algoritmo de Procura do Melhor Primeiro (A*) Recebe: no inicial, funcao objetivo, funcao gerar sucessores, a heuristica e a lista de operadores"
    (cond
       ((and(null abertos)(null fechados)) (a* no funObj funSuss funHen operadores (list no) fechados))
       ((null abertos) NIL)
       ((funcall funObj (car abertos)) (list (car abertos) (length abertos) (length fechados)))
       (T
          (let ((next-nos (no-unicos (funcall funSuss (car abertos) operadores 'a* funHen) abertos fechados)))
            (a* no funObj funSuss funHen operadores (abertos-a* (cdr abertos) next-nos) (append fechados (list (car abertos))))
          )
        )
    )
)

;;funcoes auxiliares
(defun no-obj (list funObj)
  "Verifica se um dos nos e o no objetivo, se sim devolve o no, se nao devolve NIL"
  (cond
      ((null list) NIL)
      ((funcall funObj (car list)) (car list))
      (T (no-obj (cdr list) funObj))
   )
)

(defun no-existep(no list)
  "Verifica se existe um no na lista igual ao no recebido"
    (cond
         ((null list) NIL)
         ((equal (no-estado no) (no-estado (car list))) T)
         (T (no-existep no (cdr list)))
     )
)

(defun no-unicos (sucessores abertos fechados)
  "Devolve apenas nos sucessores que sejam diferentes aos nos em abertos e fechados"
   (cond
       ((null sucessores) NIL)
       ((and (not (no-existep (car sucessores) abertos)) (not(no-existep (car sucessores) fechados)))
         (cons (car sucessores) (no-unicos (cdr sucessores) abertos fechados)))
       (T (no-unicos (cdr sucessores) abertos fechados))
   )
)

(defun abertos-bfs (abertos sucessores)
 "Ordena abertos para o algoritmo bfs"
  (cond
     ((null abertos)sucessores)
     (T (append abertos sucessores))
   )
)

(defun abertos-dfs (abertos sucessores)
 "Ordena abertos para o algoritmo dfs"
   (cond
     ((null abertos)sucessores)
     (T (append sucessores abertos))
   )
)

(defun abertos-a* (abertos sucessores)
 "Ordena abertos para o algoritmo a*"
   (ordenar-nos (append abertos sucessores))
)

(defun ordenar-nos(list)
  "Usa o f dos nos para ordenar a lista de nos crecentemente"
  (sort list #'< :key #'(lambda (no)(no-f no)))
)