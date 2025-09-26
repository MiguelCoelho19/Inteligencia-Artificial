(defun tabuleiro-inicial()
  "Devolve o tabuleiro inicial"
  '(
      (
          (0 0 0 0 0 0)
          (0 0 0 0 0 0)
          (0 0 0 0 0 0)
          (0 0 0 0 0 0)
          (0 0 0 0 0 0)
          (0 0 0 0 0 0)
       )
      (
          (0 0 0 0 0)
          (0 0 0 0 0)
          (0 0 0 0 0)
          (0 0 0 0 0)
          (0 0 0 0 0)
          (0 0 0 0 0)
          (0 0 0 0 0)
       )
  )
)

(defun criar-estado(tabuleiro j1 j2)
  "Define um estado, devolvendo uma lista com o tabuleiro e uma lista com a quantidade de quadrados feitos pelo o jogador1 e o jogador2."
  (list tabuleiro (list j1 j2))
)

(defun criar-estado-inicial()
  (criar-estado (tabuleiro-inicial) 0 0)
)

(defun get-tabuleiro(estado)
  (first estado)
)

(defun get-arcos-horizontais (tabuleiro)
  "Retorna a lista dos arcos horizontais de um tabuleiro"
  (first tabuleiro)
)

(defun get-arcos-verticais (tabuleiro)
  "Retorna a lista dos arcos verticiais de um tabuleiro."
  (second tabuleiro)
)

(defun get-pontuacoes(estado)
  (second estado)
)

(defun get-pontuacao-j1(estado)
  (first (get-pontuacoes estado))
)

(defun get-pontuacao-j2(estado)
  (second (get-pontuacoes estado))
)

(defun operadores ()
 "Cria uma lista com todos os operadores do problema dots and boxes."
 (list 'arco-horizontal 'arco-vertical)
)

(defun substituir (id list v)
  "Funcao que recebe um indice, uma lista e valor v e devera substituir o elemento nessa posicao pelo valor v."
  (cond
      ((or (< (length list) id) (< id 1) (null list)) NIL)
      ((= id 1) (cons v (cdr list)))
      (T (cons (car list) (substituir (- id 1) (cdr list) v)))
   )
)

(defun get-arco-na-posicao (n m list)
  "Funcao que retorna o arco que se encontra numa posicao da lista de arcos horizontais ou verticais. Se devolver 0 quer dizer que nao esta nenhum arco colocado e se devolver 1 quer dizer que existe arco colocado"
  (nth (- m 1) (nth (- n 1) list))
)

(defun set-arco-na-posicao (n m list v)
  "Insere um arco numa lista que representa o conjunto de arcos horizontais ou verticais de um tabuleiro. A posicao do arco sera indicada atraves de dois indices recebidos por parametro, em que o primeiro indica a posicao da lista de arcos e o segundo a qual o arco dentro dessa lista."
  (cond
      ((or (< (length list) n) (< (length (car list)) m) (< n 1) (< m 1) (null list)) NIL)
      ((= n 1) (cons (substituir m (car list) v) (cdr list)))
      (T (cons (car list) (set-arco-na-posicao (- n 1) m (cdr list) v)))
   )
)

(defun arco-horizontal (n m tabuleiro v)
 "Funcao que recebe dois indices e o tabuleiro e coloca um arco horizontal nessa posicao. A Funcao devera retornar NIL caso ja exista um arco colocado nessa posicao ou caso a posicao indicada seja fora dos limites do tabuleiro"
  (let ((horizontais (get-arcos-horizontais tabuleiro)) (verticais (get-arcos-verticais tabuleiro)))    
    (cond
        ((or (< (length horizontais) n) (< (length (car horizontais)) m)
             (not (= 0 (get-arco-na-posicao n m horizontais)))) NIL)
        (T (list (set-arco-na-posicao n m horizontais v) verticais))
     )
  )
)

(defun arco-vertical (n m tabuleiro v)
  "Funcao que recebe dois indices e o tabuleiro e coloca um arco vertical nessa posicao. A Funcao devera retornar NIL caso ja exista um arco colocado nessa posicao ou caso a posicao indicada seja fora dos limites do tabuleiro"
  (let ((horizontais (get-arcos-horizontais tabuleiro)) (verticais (get-arcos-verticais tabuleiro)))    
    (cond
        ((or (< (length verticais) n) (< (length (car verticais)) m)
             (not (= 0 (get-arco-na-posicao n m verticais)))) NIL)
        (T (list horizontais (set-arco-na-posicao n m verticais v)))
     )
  )
)

(defun pontuacoes-diferentes(estado sucessor)
  "Devolve T se houve alguma alteracao nas pontuacoes"
  (not(equal (get-pontuacoes estado) (get-pontuacoes sucessor)))
)

(defun solucaop(estado)
  "Devolve T se for possivel continuar o jogo"
  (= (+ (get-pontuacao-j1 estado) (get-pontuacao-j2 estado)) 30)
)

(defun avaliacao (estado computador)
  "Recebe um estado e o u«numero de jogador do computador e devolve uma avaliacao desse estado"
  (+ (* (cond
            ((= computador 1) (- (get-pontuacao-j1 estado) (get-pontuacao-j2 estado)))
            (T (- (get-pontuacao-j2 estado) (get-pontuacao-j1 estado)))
         ) 10)
     (n-quadrados-incompletos (get-tabuleiro estado))
   )
)

(defun n-quadrados-incompletos (tabuleiro &optional (n 1) (m 1))
  "Devolve a quantidade de quadrados incompletos (com 2 arcos) presentes no tabuleiro."
  (let ((horizontais (get-arcos-horizontais tabuleiro)) (verticais (get-arcos-verticais tabuleiro)))    
    (cond
        ((<= (length horizontais) n) 0)
        ((<= (length verticais) m) (n-quadrados-incompletos tabuleiro (+ n 1) 1))
        ((get-quadrado-incompletos n m horizontais verticais) (+ 1 (n-quadrados-incompletos tabuleiro n (+ m 1))))
        (T (n-quadrados-incompletos tabuleiro n (+ m 1)))
     )
  )
)

(defun get-quadrado-incompletos (n m horizontais verticais)
  "Recebe as coordenadas do ponto e devolve T se esse ponto for o quanto-superior-esquerdo de um quadrado incompleto(com 2 arcos)."
  (let ((h-cima (not (= 0 (get-arco-na-posicao n m horizontais))))
        (h-baixo (not (= 0 (get-arco-na-posicao (+ 1 n) m horizontais))))
        (v-esquerda (not (= 0 (get-arco-na-posicao m n verticais))))
        (v-direita (not (= 0 (get-arco-na-posicao (+ 1 m) n verticais))))
        )
      (exatamente-2 h-cima h-baixo v-esquerda v-direita)
   )
)

(defun exatamente-2(v1 v2 v3 v4 &optional (n 0))
  (cond
   ((equal v1 T) (exatamente-2 NIL v2 v3 v4 (+ 1 n)))
   ((equal v2 T) (exatamente-2 v1 NIL v3 v4 (+ 1 n)))
   ((equal v3 T) (exatamente-2 v1 v2 NIL v4 (+ 1 n)))
   ((equal v4 T) (exatamente-2 v1 v2 v3 NIL (+ 1 n)))
   ((= n 2) T)
   (T NIL)
   )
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

(defun get-quadrado (n m horizontais verticais)
  "Recebe as coordenadas do ponto e devolve T se esse ponto for o quanto-superior-esquerdo de um quadrado."
  (and (not (= 0 (get-arco-na-posicao n m horizontais)))
       (not (= 0 (get-arco-na-posicao (+ 1 n) m horizontais)))
       (not (= 0 (get-arco-na-posicao m n verticais)))
       (not (= 0 (get-arco-na-posicao (+ 1 m) n verticais))))
)

(defun novo-sucessor (estado fun n m v)
  "Devolve um sucessor do estado recebido"
  (let* ((oldTabuleiro (get-tabuleiro estado))(newTabuleiro (funcall fun n m oldTabuleiro v)))
    (cond
        ((null newTabuleiro) NIL)
        ((= (n-quadrados oldTabuleiro)(n-quadrados newTabuleiro)) (criar-estado newTabuleiro (get-pontuacao-j1 estado) (get-pontuacao-j2 estado)))
        ((= v 1) (criar-estado newTabuleiro (- (n-quadrados newTabuleiro) (get-pontuacao-j2 estado)) (get-pontuacao-j2 estado)))
        (T (criar-estado newTabuleiro (get-pontuacao-j1 estado) (- (n-quadrados newTabuleiro) (get-pontuacao-j1 estado))))
     )
   )
)

(defun sucessores (estado v)
  "Devolve todos os sucessores do estado recebido"
  (let ((sucessores 
         (remove nil (fix-sucessores (mapcar
                         (lambda (fun) (mapcar 
                                          (lambda (coordenada) (novo-sucessor estado fun (first coordenada)(second coordenada) v))
                                          (coordenadas-posiveis (get-tabuleiro estado) fun)))
                         (operadores))))))
  (incrementar-expandidos)
  (incrementar-gerados (length sucessores))
  sucessores)
)

(defun fix-sucessores (list)
  (append (first list) (second list))
)

(defun jogada-realizada(oldEstado newEstado)
  "Devolve o operador e as coordenadas usadas para obter o novo estado"
  (let ((oldHorizontais (get-arcos-horizontais (get-tabuleiro oldEstado)))
        (newHorizontais (get-arcos-horizontais (get-tabuleiro newEstado)))
        (oldVerticais (get-arcos-verticais (get-tabuleiro oldEstado)))
        (newVerticais (get-arcos-verticais (get-tabuleiro newEstado)))
        )
      (cond
        ((equal oldEstado newEstado) NIL) 
        ((not (equal oldHorizontais newHorizontais)) (cons 'arco-horizontal (coordenada-diferente oldHorizontais newHorizontais)))
        (T (cons 'arco-verticais (coordenada-diferente oldVerticais newVerticais)))
       )
   )
)

(defun coordenada-diferente(oldList newList &optional (id 1))
  "Recebe duas lista diferentes de horizontais ou verticais e devolve a primeira coordenada diferente"
  (cond
      ((null oldList) NIL)
      ((equal (car oldList)(car newList)) (coordenada-diferente (cdr oldList)(cdr newList) (+ id 1)))
      ((numberp (car oldList)) id)
      (T (list id (coordenada-diferente (car oldList)(car newList))))
   )
)

(defun jogadas-restantes(tabuleiro)
  (+ (n-possiveis tabuleiro (coordenadas-posiveis tabuleiro 'arco-horizontal) 'arco-horizontal)
     (n-possiveis tabuleiro (coordenadas-posiveis tabuleiro 'arco-vertical) 'arco-vertical))
)

(defun n-possiveis(tabuleiro coordenadas fun)
 (let ((coordenada (car coordenadas)))
   (cond
      ((null coordenadas) 0)
      ((null (funcall fun (first coordenada) (second coordenada) tabuleiro 1)) (n-possiveis tabuleiro (cdr coordenadas) fun))
      (T (+ 1 (n-possiveis tabuleiro (cdr coordenadas) fun)))
      )
   )
)