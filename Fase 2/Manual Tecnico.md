# Manual Técnico - Projeto IA - Fase 2

Trabalho realizado por:

* André Paiva, 201901898
* Miguel Coelho, 201901309

## Algoritmo Implementado

O algoritmo implementado foi o algoritmo minimax com cortes alfabeta que tem o objetivo determinar a melhor ação a tomar a partir de certo estado. Devido ao facto de que a implementaçao deste algoritmo ser extenso o codigo, comentarios e funçoes auxiliares podem ser encontrados nos módulos listados a seguir que acompanham este manual.

## Arquitetura do sistema

Existem 3 módulos algoritmo.lisp, jogo.lisp, puzzle.lisp.

1. **algoritmo.lisp** que contém a implementação do algoritmo minimax com cortes alfabeta e as suas funções auxiliares
2. **jogo.lisp** que contém o código encarregue de escrever e ler ficheiros, iteragir com utilizador e escrever na consola
3. **puzzle.lisp** que contém a implementação do jogo "Dots and Boxes"

## Tipos abstratos de dados

Estados/Nós, que tem o seguinte formato: (t (j1 j2))

* t representa o tabuleiro
* j1 representa os pontos do jogador 1
* j2 representa os pontos do jogador 2

## Limitações técnicas e Opções Técnicas

Visto que nos é pedido para não usar instruções de atribuição, optamos por usar ficheiros. Mas devido ao facto de termos de atualizar estes ficheiros constantemente, isto abranda bastante a execuçao do algoritmo. O que leva o programa correr o algoritmo com uma profundidade maxima pequena.

### Ficheiros criados pelo programa

1. "log.dat" que compila as estatisticas de cada jogada feita pelo computador.
2. "variaveis.dat" que serve para guardar estatisticas e o estado resultante do algoritmo.
3. "copia.dat" que serve como copia de _segurança_ do ficheiro "variaveis.dat" no caso do programa for interrompido.

### Implementação do tempo limite

Para determinar a profundidade maxima que o algoritmo minimax deve ter atraves do tempo limite, decidimos que seria melhor que o programa determine isso automaticamente.

Para o fazer, o programa:

1. Se não ultrapassou o tempo limite e n (por defeito n=1) não for maior que a quantidade de jogadas posiveis
    1. Corre o algoritmo minimax com profundidade maxima n (por defeito n=1)
        * No caso de ultrapassar o tempo limite, enterronpe o algoritmo e invalida o ficheiro "variaveis.dat"
    2. Guarda a informação do ficheiro "variaveis.dat" no ficheiro "copia.dat" se "variaveis.dat" for valido.
    3. Volta para o passo 1 mas agora n = n+1
2. Senão recopera a informação presente no ficheiro "copia.dat" para o ficheiro "variaveis.dat"

**Nota 1**: estatisticas presentes no ficheiro "variaveis.dat" reiniciam na execuçao do passo 1, ou seja variaveis relacionadas com tempo referem à iteraçao atual.

**Nota 2**: o tempo limite pode ser entre 1 e 20 segundos e o programa consegue correr o algoritmo com profundidade maxima igual a 1 em qualquer altura do jogo sem ser interrompido mesmo com o tempo limite minimo, ou seja não exite o risco de o programa chegar ao passo 2 com o ficheiro "copia.dat" vazio.

### Implementação da avaliação

A avaliação de um estado foi implementado da seguinte maneira:

Avaliação → 10 * d(x) + i(x)

* d(x) é a diferença entre as pontuações dos jogadores no tabuleiro x, este valor é positivo se o jogador em questão estiver a ganhar senão é negativo
* i(x) é a quantidade de quadrados com exatamente 2 arcos
