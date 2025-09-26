# Manual de Utilizador - Projeto IA - Fase 2

Trabalho realizado por:

* André Paiva, 201901898
* Miguel Coelho, 201901309

## Introdução

O Programa é a implementação do jogo Dots and Boxes, que pode ser jogado no formato de jogador vs computador ou computador vs computador, utilizando o algoritmo minimax com cortes alfabeta para determinar as jogadas feitas pelo computador, tendo como objetivo calcular a melhor jogada possivel feita pelo computador.

## Instalação e utilização

É necessário ter uma maneira de compilar e correr ficheiros de common LISP (ex: LispWorks), para instalar e configurar basta carregar e compilar algoritmo.lisp, jogo.lisp e puzzle.lisp.

Após compilar os 3 ficheiros necessários basta chamar e função (start) e seguir os inputs pedidos.

## Input/Output

O programa não precisa de nenhum ficheiro inicialmente, mas ira criar três ficheiros que são: "variaveis.dat", "copia.dat" e "log.dat".

O ficheiro "variaveis.dat" ira guardar estatisticas e o estado resultante do algoritmo, esta informaçao será atualizada na durante a execuçao do algoritmo e quando esta informação for final será movida para o ficheiro "log.dat", a informação disponivel é:

1. Estado resultante do algoritmo
2. O tempo inicial e final
3. Avaliaçao do estado
4. Profundidade maxima usado para calcular o estado
5. Quantidade de nos gerados
6. Quantidade de nos avaliados
7. Quantidade de nos expandidos
8. Quantidade de cortes: alpha, beta, e cortes por profundidade

**Nota**: as variaveis relacionadas com tempo referem à iteraçao atual, para mais informaçao refere ao "Manual Tecnico" ao capitulo "Implementação do tempo limite".

O ficheiro "log.dat" ira acumular a informaçao recebida do ficheiro "variaveis.dat" sempre que uma jogada é feita e esta informaçao é mais apresentavel

O ficheiro "copia.dat" serve como copia de _segurança_ do ficheiro "variaveis.dat" no caso do programa for interrompido.

## Exemplo de aplicação

Sequencia de comandos para inicio do programa, computador vs computador:

1. (start)
2. Escreva 1 para jogar computador contra computador
3. Escreva um valor entre 1 e 20 para decidir o tempo maximo de jogada do computardor, em segundos
4. Esperar que o jogo termine

Sequencia de comandos para inicio do programa, jogador vs computador:

1. (start)
2. Escreva 2 para jogar jogador contra computador
3. Escreva um valor entre 1 e 20 para decidir o tempo maximo de jogada do computador, em segundos
4. Escreva 1 para jogar primeiro ou 2 o computador jogar primeiro
5. Vá para o passo 9 se decidio o computador jogar primeiro
6. Escreva 1 para colocar um arco horizontal ou 2 para colocar um arco vertical
7. Escreva um valor entre 1 e 6 para uma linha caso seja um arco horizontal, ou um valor entre 1 e 7 para uma coluna caso seja um arco vertical
8. Escreva um valor entre 1 e 6 para a posição do arco na linha, no caso de arco horizontal, ou um valor entre 1 e 5 para a posiçao do arco na coluna, no caso de arco vertical
9. Espere que o computador jogue
10. Voltar para o passo 6.
