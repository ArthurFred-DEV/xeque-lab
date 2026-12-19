# XequeLab

[**Resolver um final no navegador**](https://arthurfred-dev.github.io/xeque-lab/) · [Motor de busca](src/Chess.elm) · [Testes](tests/ChessTest.elm)

Uma dama, dois reis e uma pergunta. Existe um primeiro lance que garanta o mate mesmo que o adversário escolha a melhor defesa? O XequeLab calcula a resposta em Elm, direto no navegador. Os 11 estudos guardam somente a posição inicial. Cada solução é calculada ao abrir o desafio.

> **English** · A functional chess endgame trainer in Elm. Explore every defense to a forced mate in one or two moves. Includes a FEN reader, an immutable move generator and 11 independently checked studies. No remote engine or account required.

[![Tabuleiro e coleção de finais](docs/xeque.png)](https://arthurfred-dev.github.io/xeque-lab/)

## Um exemplo para investigar

Escolha o estudo **07**. As brancas precisam encontrar um mate em dois.

1. Selecione o rei de d5 e avance para e6.
2. Teste a defesa e8–f8. A dama chega a f7 e dá mate.
3. Mude a defesa para e8–d8. Desta vez a dama pode terminar tanto em b8 como em d7.

O botão **Analisar FEN** também aceita posições próprias. Para testar um mate com as pretas, cole `4K3/8/3k4/8/8/1q6/8/8 b - - 0 1`.

## Como a busca demonstra o mate

- Uma posição contém a lista imutável de peças e o lado a jogar. O gerador separa ataques geométricos de lances legais. Ele simula cada candidato e descarta os que deixam o próprio rei em xeque.
- A primeira etapa procura todos os mates imediatos. Se não houver, o algoritmo considera cada lance inicial e todas as respostas legais. Basta uma defesa sem continuação de mate para descartar a hipótese.
- Uma solução retém todas as defesas e seus respectivos mates. O motor diferencia mate de afogamento. A interface permite explorar os ramos sem refazer a posição inicial.
- A busca percorre até três meios-lances. Com fator de ramificação médio `b`, há até `O(b³)` linhas candidatas antes do custo de gerar lances e testar xeque. O limite de seis peças mantém a busca síncrona pequena.

## Executar e testar

Na raiz do repositório, com Node.js 22, npm e um servidor HTTP estático disponível,

```sh
npm install --no-save elm@0.19.1-6 elm-test@0.19.1-revision16
npx elm-test
npx elm make src/Main.elm --optimize --output=web/elm.js
npx serve web
```

A suíte verifica os lances-chave e a quantidade de lances legais de cada estudo, todas as respostas e os mates finais. Também testa posições inválidas, cravadas, afogamento e as pretas jogando. O GitHub Actions executa esses testes antes de publicar.

## Escopo

A análise aceita até seis peças, incluindo um rei por cor, sem peões, roque ou en passant. O leitor valida a estrutura e restrições básicas da posição, sem reconstruir o histórico da partida. A análise tática desconsidera empate por repetição e contagem de lances. Uma posição sem solução no horizonte ainda pode ter um mate mais longo. O progresso vale para a aba aberta.

O tabuleiro combina uma moldura de nogueira em CSS e [veios de madeira em SVG](web/wood.svg). As [peças](web/pieces.svg) e o [cavalo do logotipo](web/knight.svg) foram desenhados para o projeto. As fontes DM Sans e Fraunces estão em [web/fonts](web/fonts) sob a SIL Open Font License 1.1.
