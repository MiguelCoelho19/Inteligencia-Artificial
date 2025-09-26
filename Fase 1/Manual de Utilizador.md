# Manual de Utilizador - Projeto IA - Fase 1

Trabalho realizado por:

* André Paiva, 201901898
* Miguel Coelho, 201901309

## Introdução

O Programa serve para encontrar resultados ótimos no jogo de Dot & Boxes, o objetivo é fazer a quantidade de quadrados pedidos com o número mínimo de jogadas.

## Instalação e utilização

É necessário ter uma maneira de compilar e correr ficheiros de common LISP (ex: LispWorks), para instalar e configurar basta carregar e compilar puzzle.lisp procura.lisp e projeto.lisp. Além disso, também é necessário ter o ficheiro problemas.dat no Desktop.

Após compilar os 3 ficheiros necessários basta chamar e função (start) e seguir os inputs pedidos.

## Input/Output

O programa precisa do ficheiro problemas.dat que contem os estados iniciais do problema, necessitará também dos inputs do utilizador que servem para escolher: o problema, o algoritmo e a profundidade, o programa escreve o output no ficheiro resultados.dat, se este não existir, é criado automaticamente.

No ficheiro problemas.dat os problemas estão definidos com o seguinte formato:

* (((x)(y)) z) → em que x e y são n listas de linhas que representam as ligações(arcos) entre pontos e z que representa o número de quadrados pretendidos para a solução do problema.
* Cada problema está representado numa linha diferente

## Exemplo de aplicação

Sequencia de comandos para sucesso:

1. (start)
2. Numero entre 1 e a quantidade de problemas presentes no ficheiro problemas.dat
3. Numero entre 1 e 4
4. Caso for inserido 2 no comando 3, um número maior que 0

Sequencia de comandos que podem dar exceção ou erros:

1. (start)
2. No caso do número inserido não pertencer ao intervalo, é escolhido o problema nº1 por defeito.
3. No caso do número inserido não pertencer ao intervalo, é escolhido o algoritmo 1 por defeito.
4. No caso do número inserido não pertencer ao intervalo, é inserido 2 por defeito.
