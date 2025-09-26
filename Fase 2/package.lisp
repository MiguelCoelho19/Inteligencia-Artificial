(make-package :p201901898-201901309)
(in-package p201901898-201901309)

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

(defun start()
  "Inicia um jogo"
  (let ((tipo-de-jogo (get-tipo-de-jogo))
        (tempo (get-tempo))
        )
      (cond 
          ((= tipo-de-jogo 1) (imprimir-estado (criar-estado-inicial))(ronda 1 2 tempo tipo-de-jogo))
          (T (let ((primeiro-jogador (get-primeiro-jogador))) 
                 (imprimir-estado (criar-estado-inicial))
                 (cond 
                    ((= primeiro-jogador 1) (ronda 2 1 tempo tipo-de-jogo))
                    (T (ronda 1 2 tempo tipo-de-jogo))
                  )
               )
           )
       )
    )
)

(defun ronda (computador humano tempo tipo-de-jogo &optional (estado (criar-estado-inicial)) (n-ronda 1))
  "Funcao que representa uma ronda do jogo. Recebe o valor que representa o computador, o valor que representa o utilizador ou o outro computador, o tempo(segundos) que o computador tem para jogar e o tipo de jogo(1=CvsC, 2=HvsC)"
  (cond 
       ((solucaop estado) (game-over estado computador humano tipo-de-jogo))
       ((= n-ronda 3) (ronda computador humano tempo tipo-de-jogo estado 1))
       (T (let ((newEstado (cond 
                              ((= n-ronda computador) (format t "Computador esta a pensar~%")(jogada-computador estado tempo computador humano))
                              (T (jogada-humano estado humano))
                          ))
                )(cond ((= n-ronda computador)(write-log estado newEstado)(criar-default "variaveis.dat")) (T (imprimir-estado newEstado)))
              (cond 
                  ((pontuacoes-diferentes estado newEstado) (ronda computador humano tempo tipo-de-jogo newEstado n-ronda))
                  ((= tipo-de-jogo 2) (ronda computador humano tempo tipo-de-jogo newEstado (+ n-ronda 1)))
                  (T (ronda humano computador tempo tipo-de-jogo newEstado (+ n-ronda 1)))
               )
          )
       )
   )
)

(defun game-over (estado computador humano tipo-de-jogo)
  "Apresenta se resultado do jogo"
  (let ((resultado (cond ((> (get-pontuacao-j1 estado) (get-pontuacao-j2 estado)) 1)
                         ((= (get-pontuacao-j1 estado) (get-pontuacao-j2 estado)) 0)
                         (T 2))))
     (cond
         ((= resultado 0) (format t "Empate...zzzz~%"))
         ((equal tipo-de-jogo 1) (format t "O computador ~d ganhou~%" resultado))
         ((equal resultado humano)(format t "Vitoria!!!~%"))
         ((equal resultado computador) (format t "Perdeu...~%"))
      )     
   )  
)

(defun jogar(estado tempo)
  "Devolve a jogada feita e o novo estado feito pelo computador(o computador e o jogador1)"
  (let ((newEstado (jogada-computador estado (/ tempo 1000) 1 2)))
    (list (jogada-realizada estado newEstado) newEstado)
    )
)

(defun jogada-computador(estado tempo computador oponente)
  "Devolve um novo estado feito pelo computador"
  (aumentar-profundidade estado (+ (get-internal-real-time) (* tempo 1000)) computador oponente)
  (back-up "copia.dat" "variaveis.dat")
  (criar-default "copia.dat")
  (incrementar-cortes '0)
  (get-estado)
)

(defun aumentar-profundidade(estado tempo-limite computador oponente &optional (depth 1))
  "Corre o algoritmo alfabeta consecutivamente aumentando a profundidade maxima, escreve o ultimo resultado completo numa copia"
  (cond
     ((and (< (get-internal-real-time) tempo-limite) (<= depth (jogadas-restantes (get-tabuleiro estado))))
         (guardar-tempo-inicial)
         (alfabeta estado tempo-limite depth computador oponente)
         (guardar-tempo-final)
         (guardar-depth depth)
         (cond ((not(null (get-estado)))(back-up "variaveis.dat" "copia.dat")))
         (aumentar-profundidade estado tempo-limite computador oponente (+ depth 1))
        )
     )
)

(defun jogada-humano(estado v)
  "Devolve um novo estado apos a jogada do utilizador"
  (let* ((jogada (get-jogada))
         (fun (first jogada))
         (n (first (second jogada)))
         (m (second (second jogada)))
         (novoEstado (novo-sucessor estado fun n m v)))
      (cond
       ((null novoEstado) (format t "Ja existe um arco nessa posicao~%") (jogada-humano estado v))
       (T novoEstado)
       )
   )
)

(defun imprimir-estado(estado)
  "Imprime o estado"
  (format t "~%")
  (imprimir-tabuleiro (get-tabuleiro estado))
  (format t "~%Pontuacao do jogador 1: ~d~%Pontuacao do jogador 2: ~d~%" (get-pontuacao-j1 estado) (get-pontuacao-j2 estado))
)

(defun imprimir-tabuleiro(tabuleiro &optional (v T) (i 0))
  "Imprime o tabuleiro"
  (let ((horizontais (get-arcos-horizontais tabuleiro))
        (verticais (get-arcos-verticais tabuleiro)))
    (cond
      ((null horizontais) NIL)
      ((null v) (imprimir-linha-vertical verticais i) (imprimir-tabuleiro (list  horizontais verticais) T (+ i 1)))
      (T (imprimir-linha-horizontal (car horizontais)) (imprimir-tabuleiro (list (cdr horizontais) verticais) NIL i))
     )
  )
)

(defun imprimir-linha-vertical(verticais i)
  "Imprime uma linha vertical"
  (mapcar (lambda (list) (cond ((= (nth i list) 0) (format t "    "))
                               (T (format t "~d   " (nth i list))))) 
          verticais)
  (format t "~%")
)

(defun imprimir-linha-horizontal(linha)
  "Imprime uma linha horizontal"
  (cond
    ((null linha)(format t "+~%" (car linha)))
    (T (cond ((= (car linha) 0) (format t "+   "))
             (T (format t "+ ~d " (car linha)))) (imprimir-linha-horizontal (cdr linha)))
   )
)

(defun get-primeiro-jogador()
  "Pergunta quem deve jogar primeiro"
  (format t "Quem joga primeiro? 1->humano, 2->computador~%")
  (let ((resultado (read-from-string (read-line) nil)))
      (cond
       ((or (not (numberp resultado))(< resultado 1)(> resultado 2)) (format t "Essa opcao nao existe~%") (get-primeiro-jogador))
       (T resultado)
       )
    )
)

(defun get-tempo()
  "Pergunta quanto tempo o computador pode utilizar para fazer a sua jogada em segundos"
  (format t "Quanto tempo (em segundos) deve o computador ter para fazer a sua jogada? entre 1 e 20~%")
  (let ((resultado (read-from-string (read-line) nil)))
      (cond
       ((or (not (numberp resultado))(< resultado 1)(> resultado 20)) (format t "Opcao invalida~%") (get-tempo))
       (T resultado)
       )
    )
)

(defun get-tipo-de-jogo()
  "Pergunta se o jogo deve ser: Computador vs Computador ou Humano vs Computador"
  (format t "Que tipo de jogo quer? 1->Computador vs Computador, 2->Humano vs Computador~%")
  (let ((resultado (read-from-string (read-line) nil)))
      (cond
       ((or (not (numberp resultado))(< resultado 1)(> resultado 2)) (format t "Essa opcao nao existe~%") (get-tipo-de-jogo))
       (T resultado)
       )
    )
)

(defun get-jogada()
  "Pergunta que jogada o utilizador entende fazer"
  (let* ((fun (get-fun))
         (n (get-n fun))
         (m (get-m fun)))
      (list fun (list n m))
    )
)

(defun get-fun()
  "Pergunta qual acao o utilizador entende fazer"
  (format t "Que tipo de arco quer desenhar? 1->horizontal, 2->vertical~%")
  (let ((resultado (read-from-string (read-line) nil)))
      (cond
       ((or (not (numberp resultado))(< resultado 1)(> resultado 2)) (format t "Essa opcao nao existe~%") (get-fun))
       (T (cond ((= resultado 1) 'arco-horizontal)(T 'arco-vertical)))
       )
    )
)

(defun get-n(fun)
  "Pergunta o numero da linha para colocar o arco ao utilizador"
  (format t "Escreva o numero da linha~%")
  (let* ((resultado (read-from-string (read-line) nil))
         (extremo-superior (cond ((equal fun 'arco-horizontal) 6)
                                 (T 7)))
         )
      (cond
       ((or (not (numberp resultado))(< resultado 1)(> resultado extremo-superior)) (format t "Essa linha nao existe~%") (get-n fun))
       (T resultado)
       )
    )
)

(defun get-m(fun)
  "Pergunta a posicao do arco nessa linha ao utilizador"
  (format t "Escreva a posicao do arco nessa linha~%")
  (let* ((resultado (read-from-string (read-line) nil))
         (extremo-superior (cond ((equal fun 'arco-horizontal) 6)
                                 (T 5)))
         )
      (cond
       ((or (not (numberp resultado))(< resultado 1)(> resultado extremo-superior)) (format t "Essa posicao nao existe~%") (get-m fun))
       (T resultado)
       )
    )
)

(defun write-log (oldEstado newEstado)
  "Escreve as estatisticas no ecra e no ficheiro log.dat"
  (let((jogada (jogada-realizada oldEstado newEstado))
       (tempo (get-tempo-utilizado))
       (avaliacao (get-avaliacao))
       (depth (get-depth))
       (expandidos (get-n-expandidos))
       (gerados (get-n-gerados))
       (avaliados (get-n-avaliados))
       (cortes-a (first (get-n-cortes)))
       (cortes-b (second (get-n-cortes)))
       (cortes-d (third (get-n-cortes)))
       )
    (with-open-file (output "log.dat" :direction :output :if-exists :append :if-does-not-exist :create)
      (imprimir-estado newEstado)
      (format t "~%Jogada Realizada: ~d~%Tempo utilizado: ~,4fs~%Avaliacao: ~d~%Profundidade: ~d~%Numero de nos gerados: ~d~%Numero de nos avaliados: ~d~%Numero de nos expandidos: ~d~%Numero de cortes alfa: ~d~%Numero de cortes beta: ~d~%Numero de cortes por profundidade: ~d~%~%~%" 
              jogada tempo avaliacao depth gerados avaliados expandidos cortes-a cortes-b cortes-d)
      (format output "~%Estado: ~d~%Jogada Realizada: ~d~%Tempo utilizado: ~,4fs~%Avaliacao: ~d~%Profundidade: ~d~%Numero de nos gerados: ~d~%Numero de nos avaliados: ~d~%Numero de nos expandidos: ~d~%Numero de cortes alfa: ~d~%Numero de cortes beta: ~d~%Numero de cortes por profundidade: ~d~%~%" 
              newEstado jogada tempo avaliacao depth gerados avaliados expandidos cortes-a cortes-b cortes-d)
     )
  )
)

(defun get-estado()(get-from-file 0))
(defun get-tempo-utilizado() (/ (- (second (get-from-file 1)) (first (get-from-file 1))) 1000))
(defun get-avaliacao()(get-from-file 2))
(defun get-depth()(get-from-file 3))
(defun get-n-gerados()(get-from-file 4))
(defun get-n-avaliados()(get-from-file 5))
(defun get-n-expandidos()(get-from-file 6))
(defun get-n-cortes()(get-from-file 7))

(defun get-from-file(n) (cond ((not (null (get-line-from-file n))) (read-from-string(get-line-from-file n)))(T NIL)))

(defun guardar-estado(estado)(update-line estado 0))
(defun guardar-tempo-inicial() (update-line (list (get-internal-real-time) 0) 1))
(defun guardar-tempo-final() (update-line (list (first (get-from-file 1)) (get-internal-real-time)) 1))
(defun guardar-avaliacao(avaliacao)(update-line avaliacao 2))
(defun guardar-depth(depth)(update-line depth 3))
(defun incrementar-gerados(n)(update-line (cond ((not (null (get-n-gerados)))(+ n (get-n-gerados)))(T n)) 4))
(defun incrementar-avaliados()(update-line (cond ((not (null (get-n-avaliados)))(+ 1 (get-n-avaliados)))(T 1)) 5))
(defun incrementar-expandidos()(update-line (cond ((not (null (get-n-expandidos)))(+ 1 (get-n-expandidos)))(T 1)) 6))
(defun incrementar-cortes(tipo)
  (let ((cortes-a (cond ((not (null (first (get-n-cortes))))(first (get-n-cortes)))(T 0)))
       (cortes-b (cond ((not (null (second (get-n-cortes))))(second (get-n-cortes)))(T 0)))
       (cortes-d (cond ((not (null (third (get-n-cortes))))(third (get-n-cortes)))(T 0))))
     (cond
      ((equal 'alfa tipo)(update-line (list (+ 1 cortes-a) cortes-b cortes-d) 7))
      ((equal 'beta tipo)(update-line (list cortes-a (+ 1 cortes-b) cortes-d) 7))
      ((equal 'depth tipo)(update-line (list cortes-a cortes-b (+ 1 cortes-d)) 7))
      (T(update-line (list cortes-a cortes-b cortes-d) 7))   
      )
   )
)

(defun get-file(file)
  "Devolve uma lista com cada linha do ficheiro"
  (cond ((not (probe-file file)) (criar-default file) (get-file file)))
  (with-open-file (stream file)
    (loop for line = (read-line stream nil)
          while line
          collect line)
   )
)

(defun criar-default(file) 
  "Cria o ficheiro variaveis vazio ou limpa esse ficheiro se ja existir"
  (with-open-file (output file :direction :output :if-exists :supersede :if-does-not-exist :create) (format output ""))
)

(defun get-line-from-file (n)
  "Devolve a linha n do ficheiro variaveis"
  (nth n (get-file "variaveis.dat"))
)

(defun update-line(content n)
  "Atualiza a linha n do ficheiro variaveis"
  (let ((file (get-file "variaveis.dat")))
    (with-open-file (output "variaveis.dat" :direction :output :if-exists :supersede :if-does-not-exist :create)
      (write-file output file content n)
    )
   )  
)

(defun write-file (output file content n &optional (line 0))
  "Funcao auxiliar da funcao update-line"
  (cond
   ((and (>= line (length file)) (> line n)) NIL)
   ((= n line)(format output "~d~%" content) (write-file output file content n (+ line 1)))
   (T (format output "~d~%" (nth line file)) (write-file output file content n (+ line 1)))
   )
)

(defun back-up(origin destination)
  (let ((file (get-file origin)))
       (with-open-file (output destination :direction :output :if-exists :supersede :if-does-not-exist :create)
           (write-copia output file)
         )
    )
)

(defun write-copia(output file)
  (cond ((not (null file))(format output "~d~%" (car file))(write-copia output (cdr file))))
)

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