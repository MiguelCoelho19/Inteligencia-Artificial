(defun start ()
  "Funcao que deve chamar para iniciar o programa"
  (let* ((no (get-no))
         (alg (get-alg))
         (depth (cond ((eq 2 alg) (get-depth))
                      (T 2)))
         (startTime (get-internal-real-time))
         (solution (cond ((eq 2 alg) (dfs no 'no-solucao 'sucessores (operadores) depth))
                         ((eq 3 alg) (a* no 'no-solucao 'sucessores 'heuristica-enunciado (operadores)))
                         ((eq 4 alg) (a* no 'no-solucao 'sucessores 'heuristica-nova (operadores)))
                         (T (bfs no 'no-solucao 'sucessores (operadores)))))
         (runTime (/ (- (get-internal-real-time) startTime) 1000)))
    (format t "Fim do algorithmo... ~%")
    (write-to-file "resultados.dat" solution runtime)
    ;(write-to-screen solution runtime) ;;se quiser que escreva o resultado no ecran
    )
  "Program ending...")

;;funcoes de leitura de ecran e ficheiros
(defun get-file (pathname)
  "Recebe o nome de um ficheiro e devolve uma lista com a informacao ao ficheiro"
  (with-open-file (stream pathname)
    (loop for line = (read-line stream nil)
          while line
          collect line)))

(defun no-from-file (&optional (pathname "problemas.dat") (n 0))
  "Cria um no apartir da informacao do ficheiro"
  (let* ((lista-no (cond ((probe-file pathname) (get-file pathname))
                         (T (get-file "problemas.dat"))))
         (no-info (cond ((and (> n 0) (not (null (nth n lista-no)))) (read-from-string (nth n lista-no)))
                        (T (read-from-string (nth 0 lista-no))))))
    (criar-no (car no-info) (cadr no-info))))

(defun get-no ()
  "Le um numero e devolve o no inicial do problema"
  (format t "Escolha qual dos problemas do enunciado quer resolver: numero - letra~%")
  (format t "1 - a (default) ~%2 - b ~%3 - c ~%4 - d ~%5 - e ~%6 - f ~%")
  (let ((input (read-from-string (read-line) nil)))
    (cond ((numberp input) (no-from-file "problemas.dat" (- input 1)))
          (T (no-from-file "problemas.dat" 0)))))

(defun get-depth ()
  "Le um numero >=1 para a profundidade"
  (format t "Escolha a profundidade: (default) = 2 ~%")
  (let ((input (read-from-string (read-line) nil)))
    (cond ((and (numberp input) (> input 0)) input)
          (T 2))))

(defun get-alg ()
  "Le um numero para decidir o algoritmo a ser usado"
  (format t "Escolha qual o algoritmo que quer usar: numero - algoritmo~%")
  (format t "1 - bfs (default) ~%2 - dfs ~%3 - a* professor ~%4 - a* alunos ~%")
  (read-from-string (read-line) nil))

;;funcoes de escrita
(defun write-to-screen (no runTime)
  "Para escrever o resultado no ecran"
  (format t "No solucao: ~d ~%Tempo de execucao: ~,4fs ~%Nº de nos abertos, fechados e total: ~d = ~d ~%Profundidade: ~d ~%Penetrancia: ~,4f ~%Fator de ramificacao media: ~,4f ~% ~%" (car no) runTime (cdr no) (total-nos no) (profun no) (pen no) (branch no)))
    
(defun write-to-file (pathname no runTime)
  "Para escrever o resultado num ficheiro"
  (with-open-file (output pathname :direction :output :if-exists :append :if-does-not-exist :create)
    (format t "A tentar escrever no ficheiro... ~%")
    (format output "No solucao: ~d ~%Tempo de execucao: ~,4fs ~%Nº de nos abertos, fechados e total: ~d = ~d ~%Profundidade: ~d ~%Penetrancia: ~,4f ~%Fator de ramificacao media: ~,4f ~% ~%" (car no) runTime (cdr no) (total-nos no) (profun no) (pen no) (branch no))
    (format t "Escrita feita com sucesso ~%")))

;;funcoes de calculo e auxiliares
(defun profun (no)
  "Recebe um no e devolve a profundidade"
  (caddar no))

(defun total-nos (no)
  "Recebe um no e devolve o numero total de nos gerados"
  (apply '+ (cdr no)))

(defun pen (no)
  "Recebe um no e faz o calculo da penetrancia"
  (/ (profun no) (total-nos no)))

(defun branch (no)
  "Recebe um no e calcula o fator de ramificacao media"
  (expt (total-nos no) (/ 1 (profun no))))
