(defun criar-no (tabuleiro x &optional (g 0) (h 0) (pai nil))
"Define um no tabuleiro, numero de quadrados objetivo, profundidade, heuristica e pai"
   (list tabuleiro x g h pai)
)

(defun get-arcos-horizontais (tabuleiro)
  "Retorna a lista dos arcos horizontais de um tabuleiro"
  (first tabuleiro)
)

(defun get-arcos-verticais (tabuleiro)
  "Retorna a lista dos arcos verticiais de um tabuleiro."
  (second tabuleiro)
)

(defun coordenadas-posiveis-h (tabuleiro &optional (n 1) (m 1))
  "Devolve todas as coordenadas possiveis de uma linha horizontal num tabuleiro."
  (let ((horizontais (get-arcos-horizontais tabuleiro)) (verticais (get-arcos-verticais tabuleiro)))    
    (cond
        ((< (length horizontais) n) NIL)
        ((< (length verticais) (+ m 1)) (coordenadas-posiveis-h tabuleiro (+ n 1) 1))
        (T (cons (list n m) (coordenadas-posiveis-h tabuleiro n (+ m 1))))
     )
  )
)

(defun coordenadas-posiveis-v (tabuleiro &optional (n 1) (m 1))
  "Devolve todas as coordenadas possiveis de uma linha vertical num tabuleiro"
  (let ((horizontais (get-arcos-horizontais tabuleiro)) (verticais (get-arcos-verticais tabuleiro)))
    (cond
        ((< (length verticais) n) NIL)
        ((< (length horizontais) (+ m 1)) (coordenadas-posiveis-v tabuleiro (+ n 1) 1))
        (T (cons (list n m) (coordenadas-posiveis-v tabuleiro n (+ m 1))))
     )
  )
)

(defun coordenadas-posiveis (tabuleiro func)
  "Devolve todas as coordenadas possiveis de uma linha num tabuleiro"
  (cond
     ((equal func 'arco-horizontal)(coordenadas-posiveis-h tabuleiro))
     ((equal func 'arco-vertical)(coordenadas-posiveis-v tabuleiro))
   )
)

(defun get-arco-na-posicao (n m list)
  "Funcao que retorna o arco que se encontra numa posicao da lista de arcos horizontais ou verticais. Se devolver 0 quer dizer que nao esta nenhum arco colocado e se devolver 1 quer dizer que existe arco colocado"
  (nth (- m 1) (nth (- n 1) list))
)

(defun substituir (id list &optional (x 1))
  "Funcao que recebe um indice, uma lista e valor x e devera substituir o elemento nessa posicao pelo valor x, que deve ser definido com o valor de default a 1."
  (cond
      ((or (< (length list) id) (< id 1) (null list)) NIL)
      ((= id 1) (cons x (cdr list)))
      (T (cons (car list) (substituir (- id 1) (cdr list) x)))
   )
)

(defun set-arco-na-posicao (n m list &optional (x 1))
  "Insere um arco (representado pelo valor 1) numa lista que representa o conjunto de arcos horizontais ou verticais de um tabuleiro. A posicao do arco sera indicada atraves de dois indices recebidos por parametro, em que o primeiro indica a posicao da lista de arcos e o segundo a qual o arco dentro dessa lista."
  (cond
      ((or (< (length list) n) (< n 1) (null list)) NIL)
      ((= n 1) (cons (substituir m (car list) x) (cdr list)))
      (T (cons (car list) (set-arco-na-posicao (- n 1) m (cdr list) x)))
   )
)

(defun arco-horizontal (n m tabuleiro &optional (x 1))
 "Funcao que recebe dois indices e o tabuleiro e coloca um arco horizontal nessa posicao. A Funcao devera retornar NIL caso ja exista um arco colocado nessa posicao ou caso a posicao indicada seja fora dos limites do tabuleiro"
  (let ((horizontais (get-arcos-horizontais tabuleiro)) (verticais (get-arcos-verticais tabuleiro)))    
    (cond
        ((or (< (length horizontais) n) (< (length (car horizontais)) m)
             (= 1 (get-arco-na-posicao n m horizontais))) NIL)
        (T (list (set-arco-na-posicao n m horizontais x) verticais))
     )
  )
)

(defun arco-vertical (n m tabuleiro &optional (x 1))
  "Funcao que recebe dois indices e o tabuleiro e coloca um arco vertical nessa posicao. A Funcao devera retornar NIL caso ja exista um arco colocado nessa posicao ou caso a posicao indicada seja fora dos limites do tabuleiro"
  (let ((horizontais (get-arcos-horizontais tabuleiro)) (verticais (get-arcos-verticais tabuleiro)))    
    (cond
        ((or (< (length verticais) n) (< (length (car verticais)) m)
             (= 1 (get-arco-na-posicao n m verticais))) NIL)
        (T (list horizontais (set-arco-na-posicao n m verticais x)))
     )
  )
)

(defun operadores ()
 "Cria uma lista com todos os operadores do problema dots and boxes."
 (list 'arco-horizontal 'arco-vertical)
)

(defun get-quadrado (n m horizontais verticais)
  "Recebe as coordenadas do ponto e devolve T se esse ponto for o quanto-superior-esquerdo de um quadrado."
  (and (= 1 (get-arco-na-posicao n m horizontais))
       (= 1 (get-arco-na-posicao (+ 1 n) m horizontais))
       (= 1 (get-arco-na-posicao m n verticais))
       (= 1 (get-arco-na-posicao (+ 1 m) n verticais)))
)

(defun n-quadrados (tabuleiro &optional (n 1) (m 1))
  "Devolve a quantidade de quadrados presentes no tabuleiro."
  (let ((horizontais (get-arcos-horizontais tabuleiro)) (verticais (get-arcos-verticais tabuleiro)))    
    (cond
        ((<= (length horizontais) n) 0)
        ((<= (length verticais) m) (n-quadrados tabuleiro (+ n 1) 1))
        ((get-quadrado n m horizontais verticais) (+ 1 (n-quadrados tabuleiro n (+ m 1))))
        (T (n-quadrados tabuleiro n (+ m 1)))
     )
  )
)

(defun no-estado (no)
  "Devolve o tabuleiro"
  (first no)
)

(defun no-objetivo (no)
  "Devolve o numero de quadrados objetivo"
  (second no)
)

(defun get-profundidade (no)
  "Devolve a profundidade"
  (third no)
)

(defun get-heuristica (no)
  "Devolve o heuristica"
  (fourth no)
)

(defun get-pai (no)
  "Devolve o no pai"
  (fifth no)
)

(defun no-solucao (no)
  "Devolve T se o numero de quadrados no tabuleiro for igual ao numero pedido"
  (<= (no-objetivo no) (n-quadrados (no-estado no)))
)

(defun heuristica-enunciado (tabuleiro x)
  "Recebe o tabuleiro e o numero de quadrados objetivo e devolve uma heuristica segundo o enunciado"
  (- x (n-quadrados tabuleiro))
)

(defun heuristica-nova (tabuleiro x)
  "Recebe o tabuleiro e o numero de quadrados objetivo e devolve uma heuristica"
  (let ((arcos-tabuleiro (n-arcos tabuleiro)))
    (+ (arcos-em-falta arcos-tabuleiro x) (arcos-nao-utilizados arcos-tabuleiro tabuleiro) (diferenca-h-v tabuleiro))
  )
)

(defun quadrados-para-arcos(n &optional (a 4) (i 1) (u 0) (s 1) (v 1))
  "Recebe um numero de quadrados e devolve quantos arcos sao necessarios para desenhar esses quadrados"
  (cond
   ((= n 0) 0)
   ((= i n) a)
   ((= v 3)(quadrados-para-arcos n a i u (+ s 1) 1))
   ((= i (+ u s)) (quadrados-para-arcos n (+ 3 a) (+ 1 i) i s (+ v 1)))
   (T (quadrados-para-arcos n (+ 2 a) (+ 1 i) u s v))
   )
)

(defun n-arcos-list (list)
  "Quantidade de arcos horizontais/verticais presentes no tabuleiro"
  (cond
   ((null list) 0)
   (T (+ (apply '+ (car list)) (n-arcos-list (cdr list))))
   )
)

(defun n-arcos (tabuleiro)
  "Quantidade de arcos presentes no tabuleiro"
  (+ (n-arcos-list (get-arcos-horizontais tabuleiro)) (n-arcos-list (get-arcos-verticais tabuleiro)))
)

(defun arcos-em-falta (arcos-tabuleiro x)
  "Quantidade de arcos que faltam para fechar a quantidade objetivo de quadrados"
  (let ((resultado (- (quadrados-para-arcos x) arcos-tabuleiro)))
    (cond
       ((< 0 resultado) resultado)
       (T 0)
    )
  )
)

(defun arcos-nao-utilizados (arcos-tabuleiro tabuleiro)
  "Quantidade de arcos desnecessarios para fechar a quantidade atual de quadrados"
  (- arcos-tabuleiro (quadrados-para-arcos (n-quadrados tabuleiro)))
)

(defun diferenca-h-v (tabuleiro)
  "Diferenca entre a quantidade de arcos verticais e horizontais"
  (abs (- (n-arcos-list (get-arcos-horizontais tabuleiro)) (n-arcos-list (get-arcos-verticais tabuleiro))))
)

(defun no-f (no)
  "Devolve f do no"
  (+ (get-profundidade no)(get-heuristica no))
)

(defun novo-sucessor(no func n m &optional funHeu)
  "Devolve um no sucessor do no recebido"
  (cond
       ((null (funcall func n m (no-estado no))) NIL)
       ((null funHeu)(criar-no (funcall func n m (no-estado no)) (no-objetivo no) (+ 1 (get-profundidade no)) 0 no))
       (T (criar-no (funcall func n m (no-estado no)) (no-objetivo no) (+ 1 (get-profundidade no)) (funcall funHeu (funcall func n m (no-estado no)) (no-objetivo no))  no))
   )
)

(defun sucessores(no funcs alg &optional funHeu maxProf)
  "Devolve todos os nos sucessores do no recebido"
  (cond
     ((and (equal alg 'dfs)(= (get-profundidade no) maxProf)) NIL)
     (T (remove nil (fix-sucessores (mapcar
                         (lambda (fun) (mapcar 
                                          (lambda (coordenada) (novo-sucessor no fun (first coordenada)(second coordenada) funHeu))
                                          (coordenadas-posiveis (no-estado no) fun)))
                         funcs))))
   )
)

(defun fix-sucessores (list)
  (append (first list) (second list))
)