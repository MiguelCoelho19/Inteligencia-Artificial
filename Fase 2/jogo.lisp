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