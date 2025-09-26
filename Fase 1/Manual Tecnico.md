# Manual de Técnico - Projeto IA - Fase 1

Trabalho realizado por:

* André Paiva, 201901898
* Miguel Coelho, 201901309

## Arquitetura do sistema

Existem 3 módulos procura.lisp, puzzle.lisp, projeto.lisp.

1. procura.lisp contem o código relacionado aos algoritmos de procura.
2. puzzle.lisp contem o código relacionado as funções necessárias para o funcionamento do puzzle a ser resolvido.
3. projeto.lisp contem o código relacionado a leitura e escrita de inputs e outputs, trata de toda a interação com o utilizado.

## Entidades e a sua implementação

Entidades:

Nó, tem o seguinte formato: (t x g h p)

* t representa o tabuleiro
* x representa o número de quadrados pretendidos para a solução do problema
* g representa a profundidade
* h representa a heurística
* p representa o nó pai

A heurística foi implementada de duas maneiras:

Heurística do enunciado → o(x) - c(x)

1. o(x) é a quantidade de quadrados objetivo do tabuleiro x
2. c(x) é a quantidade atual de quadrados do tabuleiro x

Heurística nova → f(x) + u(x) + d(x)

1. f(x) → o(x) - n(x) se for positivo senão 0
2. u(x) → n(x) - i(x)
3. d(x) é a diferença entre a quantidade de arcos horizontais e verticais
4. o(x) é a quantidade minima de arcos necessários para desenhar a quantidade de quadrados pretendidos
5. n(x) é a quantidade de arcos presentes no tabuleiro
6. i(x) é a quantidade minima de arcos necessários para desenhar a quantidade de quadrados atual no tabuleiro

## Algoritmos e a sua implementação

Devido a limitações de memória do LispWorks Personal Edition, nem todos os algoritmos conseguiram resolver todos os problemas, a seguir está uma tabela a indicar os algoritmos que conseguiram resolver quais problemas.

|Problemas|BFS|DFS|A* (heurística do enunciado)|A* (heurística nova)|
|:-:|:-:|:-:|:-:|:-:|
|Problema a|x|x|x|x|
|Problema b|x|x|x|x|
|Problema c||x|x|x|
|Problema d||||x|
|Problema e|||x|x|
|Problema f|||||

Devido aos resultados serem extensos, estes podem ser visualizados no ficheiro resultados.dat para melhor visualização, neste ficheiro é possível saber: O nó solução, tempo de execução, nº de nós na lista de fechados, nº de nós na lista de abertos, nº de nós gerados, profundidade, penetrância e fator de ramificação media.

Devido ao facto que a heurística nova não ser admissível, perdemos a garantia que o algoritmo devolva a solução ótima, mas esta heurística demonstrou conseguir reduzir o tempo de execução e a quantidade de nós gerados drasticamente.

## Limitações técnicas e ideias para desenvolvimento futuro

Nos requisitos não implementados temos apenas os algoritmos bónus.

Dado a falta de tempo o código não está tão otimizado quanto possível, sendo possível fazer várias alterações que podem aumentar drasticamente performance.

LispWorks Personal Edition tem uma capacidade de memória heap reduzida, num desenvolvimento futuro poderíamos usar algum método de memorização para evitar esta limitação
