{-|
Módulo      : Tarefa3
Descrição   : Mecânica do Jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>

Este módulo implementa a mecânica principal do jogo, incluindo:
* Comportamento dos portais (geração de inimigos)
* Comportamento das torres (ataque aos inimigos)
* Movimento dos inimigos e efeitos dos projéteis
* Gestão do estado do jogo

Principais funcionalidades:
1. Atualização do estado do jogo a cada intervalo de tempo
2. Gestão de ondas de inimigos através dos portais
3. Sistema de combate das torres
4. Movimento e efeitos nos inimigos
5. Gestão de vida da base e créditos
-}

module Tarefa3 where

import LI12425
import Auxiliar
import Tarefa2(atingeInimigo)
import Data.List 

-- | Atualiza o estado do jogo após um intervalo de tempo
-- Aplica sequencialmente as atualizações de:
-- 1. Portais (spawn de inimigos)
-- 2. Torres (ataques)
-- 3. Inimigos (movimento e efeitos)
-- 4. Remoção de inimigos mortos
-- 5. Remoção de inimigos que atingiram a base
atualizaJogo :: Tempo -> Jogo -> Jogo
atualizaJogo t jogo = foldr (.) id [
    atualizaPortais t,
    atualizaTorres t,
    atualizaInimigos t,
    removeInimigosZeroVida,
    removeInimigosNaBase
    ] jogo

-- | Atualiza os portais e gera novos inimigos
-- Processa cada portal individualmente e recolhe os novos inimigos gerados
atualizaPortais :: Tempo -> Jogo -> Jogo
atualizaPortais t jogo = jogo {
    portaisJogo = novosPortais,
    inimigosJogo = inimigosJogo jogo ++ concat novosInimigos
}
  where
    (novosPortais, novosInimigos) = unzip $ map (ativaInimigosPortal t) (portaisJogo jogo)

-- | Atualiza um portal específico e retorna os novos inimigos gerados
-- Gere as ondas de inimigos e o seu tempo de spawn
ativaInimigosPortal :: Tempo -> Portal -> (Portal, [Inimigo])
ativaInimigosPortal t portal = (portalAtualizado, novosInimigos)
  where
    ondasAtualizadas = atualizaOndas t (ondasPortal portal)
    portalAtualizado = portal { ondasPortal = fst ondasAtualizadas }
    novosInimigos = snd ondasAtualizadas

-- | Atualiza a lista de ondas de um portal
atualizaOndas :: Tempo -> [Onda] -> ([Onda], [Inimigo])
atualizaOndas _ [] = ([], [])
atualizaOndas t (onda:ondas)
    | entradaOnda onda > 0 =
        let novaOnda = onda { entradaOnda = entradaOnda onda - t }
            (restoOndas, restoInimigos) = atualizaOndas t ondas
        in (novaOnda : restoOndas, restoInimigos)
    | tempoOnda onda < cicloOnda onda =
        let novaOnda = onda { tempoOnda = tempoOnda onda + t }
            (restoOndas, restoInimigos) = atualizaOndas t ondas
        in (novaOnda : restoOndas, restoInimigos)
    | otherwise =
        let (novaOnda, novosInimigos) = atualizaOnda t onda
            (restoOndas, restoInimigos) = atualizaOndas t ondas
        in if null (inimigosOnda onda)
           then (restoOndas, restoInimigos)
           else (novaOnda : restoOndas, novosInimigos ++ restoInimigos)

-- | Atualiza uma onda e retorna novos inimigos se for o momento
atualizaOnda :: Tempo -> Onda -> (Onda, [Inimigo])
atualizaOnda t onda
    | null (inimigosOnda onda) = (onda, [])
    | tempoOnda onda + t >= cicloOnda onda =
        (onda { 
            inimigosOnda = tail (inimigosOnda onda),
            tempoOnda = 0
        }, [head (inimigosOnda onda)])
    | otherwise =
        (onda { tempoOnda = tempoOnda onda + t }, [])

-- | Atualiza as torres e retorna os inimigos atualizados
atualizaTorres :: Tempo -> Jogo -> Jogo
atualizaTorres t jogo = jogo {
    torresJogo = map (\torre -> fst $ atualizaTorre t torre (inimigosJogo jogo)) (torresJogo jogo),
    inimigosJogo = foldl' (\inims torre -> snd $ atualizaTorre t torre inims) (inimigosJogo jogo) (torresJogo jogo)
}

-- | Atualiza uma torre e retorna os inimigos atualizados
atualizaTorre :: Tempo -> Torre -> [Inimigo] -> (Torre, [Inimigo])
atualizaTorre t torre inimigos
    | tempoTorre torre <= 0 = 
        let inimigosAlcance = take (rajadaTorre torre) $ filter (estaNoAlcance torre) inimigos
            inimigosAtualizados = map (\i -> 
                if any (estaoSobrepostas (posicaoInimigo i) . posicaoInimigo) inimigosAlcance
                then atingeInimigo torre i
                else i) inimigos
            novaTorre = torre { tempoTorre = cicloTorre torre }
        in (novaTorre, inimigosAtualizados)
    | otherwise = 
        (torre { tempoTorre = tempoTorre torre - t }, inimigos)

-- | Atualiza os inimigos (movimento e efeitos)
atualizaInimigos :: Tempo -> Jogo -> Jogo
atualizaInimigos t jogo = jogo {
    inimigosJogo = map (\i -> atualizaInimigo t i (mapaJogo jogo)) (inimigosJogo jogo)
}

     

-- | Remove inimigos que atingiram a base e aplica dano
-- Processa:
-- 1. Identifica inimigos na posição da base
-- 2. Remove estes inimigos do jogo
-- 3. Aplica o dano total à vida da base
removeInimigosNaBase :: Jogo -> Jogo
removeInimigosNaBase jogo = jogo {
    inimigosJogo = inimigosRestantes,
    baseJogo = novaBase
}
  where
    (inimigosNaBase, inimigosRestantes) = partition (estaNaBase (baseJogo jogo)) (inimigosJogo jogo)
    danoTotal = sum $ map ataqueInimigo inimigosNaBase
    novaBase = (baseJogo jogo) { vidaBase = vidaBase (baseJogo jogo) - danoTotal }

-- | Remove inimigos mortos e adiciona seus créditos à base
-- Processa:
-- 1. Filtra inimigos com vida <= 0
-- 2. Soma os créditos dos inimigos mortos
-- 3. Atualiza os créditos da base
removeInimigosZeroVida :: Jogo -> Jogo
removeInimigosZeroVida jogo = jogo {
    inimigosJogo = inimigosVivos,
    baseJogo = novaBase
}
  where
    (inimigosMortos, inimigosVivos) = partition (\i -> vidaInimigo i <= 0) (inimigosJogo jogo)
    butimTotal = sum $ map butimInimigo inimigosMortos
    novaBase = (baseJogo jogo) { creditosBase = creditosBase (baseJogo jogo) + butimTotal }

-- | Atualiza um inimigo individual
atualizaInimigo :: Tempo -> Inimigo -> Mapa -> Inimigo
atualizaInimigo t inimigo mapa = 
    let velocidadeEfetiva = calculaVelocidadeEfetiva inimigo
        (novaPos, novaDirecao) = encontraCaminho (posicaoInimigo inimigo) (direcaoInimigo inimigo) (t * velocidadeEfetiva) mapa
        novosProjeteisAtivos = atualizaProjeteis t (projeteisInimigo inimigo)
        danoFogo = sum [t | p <- projeteisInimigo inimigo, tipoProjetil p == Fogo]
    in inimigo {
        posicaoInimigo = novaPos,
        direcaoInimigo = novaDirecao,
        vidaInimigo = vidaInimigo inimigo - danoFogo,
        projeteisInimigo = novosProjeteisAtivos
    }

-- | Encontra o melhor caminho para a base a partir de uma posição 
encontraCaminho :: Posicao -> Direcao -> Float -> Mapa -> (Posicao, Direcao)
encontraCaminho pos dir dist mapa =
    let possiveisDirecoes = [dir, giraDireita dir, giraEsquerda dir, giraContrario dir]
        tentativas = map (tentaMovimento pos dist) possiveisDirecoes
        validas = filter (validaMovimento mapa) tentativas
    in case validas of 
        [] -> (pos, dir)  -- Se bloqueado, mantém posição
        xs -> escolheMelhorMovimento mapa pos (11.5, 4.5) xs
  where
    tentaMovimento :: Posicao -> Float -> Direcao -> (Posicao, Direcao)
    tentaMovimento (x, y) d dir' = case dir' of
        Norte -> ((x, y - d), dir')
        Sul -> ((x, y + d), dir')
        Este -> ((x + d, y), dir')
        Oeste -> ((x - d, y), dir')

    validaMovimento :: Mapa -> (Posicao, Direcao) -> Bool
    validaMovimento m (p, _) = estaSobreTerreno p m Terra

    escolheMelhorMovimento :: Mapa -> Posicao -> Posicao -> [(Posicao, Direcao)] -> (Posicao, Direcao)
    escolheMelhorMovimento _ pAtual pBase movimentos =  -- Escolhe o movimento com menor custo
        let scores = [(avaliaMovimento pAtual p pBase d, (p,d)) | (p,d) <- movimentos]
            melhorMov = snd $ head $ sortBy (\(s1,_) (s2,_) -> compare s1 s2) scores
        in melhorMov

    avaliaMovimento :: Posicao -> Posicao -> Posicao -> Direcao -> Float
    avaliaMovimento (xa,ya) (x,y) (xb,yb) d =
        let distBase = sqrt ((xb-x)^(2::Int) + (yb-y)^(2::Int))  -- Distância até a base
            distAtual = sqrt ((x-xa)^(2::Int) + (y-ya)^(2::Int))  -- Distância do movimento
            dirPenalty = case d of                   -- Penalidade por mudança de direção
                _ | d == dir -> 0
                _ | d == giraContrario dir -> 2
                _ -> 1
        in distBase + (dirPenalty * distAtual)
-- | Gira 180 graus (direção oposta)
giraContrario :: Direcao -> Direcao
giraContrario Norte = Sul
giraContrario Sul = Norte
giraContrario Este = Oeste
giraContrario Oeste = Este

-- | Gira 90 graus à direita
giraDireita :: Direcao -> Direcao
giraDireita Norte = Este
giraDireita Este = Sul
giraDireita Sul = Oeste
giraDireita Oeste = Norte

-- | Gira 90 graus à esquerda
giraEsquerda :: Direcao -> Direcao
giraEsquerda Norte = Oeste
giraEsquerda Oeste = Sul
giraEsquerda Sul = Este
giraEsquerda Este = Norte

-- | Atualiza a duração dos projéteis ativos
atualizaProjeteis :: Tempo -> [Projetil] -> [Projetil]
atualizaProjeteis t = filter projetilAtivo . map (atualizaDuracao t)
  where
    atualizaDuracao :: Tempo -> Projetil -> Projetil
    atualizaDuracao tempo p = case duracaoProjetil p of
        Infinita -> p
        Finita d -> p { duracaoProjetil = Finita (d - tempo) }
    
    projetilAtivo :: Projetil -> Bool
    projetilAtivo p = case duracaoProjetil p of
        Infinita -> True
        Finita d -> d > 0
   
--distancia manhhatan
-- | Calcula a velocidade efetiva do inimigo considerando efeitos ativos
-- * Gelo: Velocidade = 0
-- * Resina: Velocidade reduzida em 50%
-- * Normal: Velocidade base do inimigo
calculaVelocidadeEfetiva :: Inimigo -> Float
calculaVelocidadeEfetiva inimigo = 
    let baseVelocidade = velocidadeInimigo inimigo
        temGelo = any (\p -> tipoProjetil p == Gelo) (projeteisInimigo inimigo)
        temResina = any (\p -> tipoProjetil p == Resina) (projeteisInimigo inimigo)
    in if temGelo 
       then 0.0
       else if temResina
            then baseVelocidade * 0.5
            else baseVelocidade

-- | Calcula nova posição baseada na direção
calculaNovaPos :: Posicao -> Direcao -> Float -> Mapa -> Posicao
calculaNovaPos (x, y) dir dist mapa =
    let (dx, dy) = case dir of
            Norte -> (0, -dist)
            Sul   -> (0, dist)
            Oeste -> (-dist, 0)
            Este  -> (dist, 0)
        novaPosicao = (x + dx, y + dy)
    in if estaSobreTerreno novaPosicao mapa Terra
       then novaPosicao
       else (x, y)

-- | Verifica se um inimigo está no alcance de uma torre
estaNoAlcance :: Torre -> Inimigo -> Bool
estaNoAlcance torre inimigo = 
    distancia (posicaoTorre torre) (posicaoInimigo inimigo) <= alcanceTorre torre

-- | Verifica se um inimigo está na base
estaNaBase :: Base -> Inimigo -> Bool
estaNaBase base inimigo = 
    estaoSobrepostas (posicaoInimigo inimigo) (posicaoBase base)