{-|
Módulo      : Tarefa1
Descrição   : Invariantes do Jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>

Este módulo implementa as verificações de invariantes do jogo, incluindo:
* Validação de portais e suas ondas
* Validação de inimigos e seus estados
* Validação de torres e suas propriedades
* Validação da base e seus recursos
* Verificação de sobreposições e caminhos

Principais funcionalidades:
1. Verificação de posicionamento de entidades
2. Validação de propriedades numéricas
3. Verificação de caminhos válidos
4. Deteção de sobreposições
-}

module Tarefa1 where

import LI12425
import Data.List (nub)

-- | Função principal que verifica todos os invariantes do jogo
-- Combina as validações de:
-- * Portais
-- * Inimigos
-- * Torres
-- * Base
validaJogo :: Jogo -> Bool
validaJogo jogo = and [
    validaPortais jogo,
    validaInimigos jogo,
    validaTorres jogo,
    validaBase jogo
    ]

-- | Validação completa dos portais
-- Verifica:
-- * Existência mínima
-- * Posicionamento correto
-- * Conectividade com base
-- * Ausência de sobreposições
-- * Limites de ondas ativas
validaPortais :: Jogo -> Bool
validaPortais jogo = and [
    not (null (portaisJogo jogo)),  -- (a) Pelo menos um portal
    all (\p -> estaSobreTerreno (posicaoPortal p) (mapaJogo jogo) Terra) (portaisJogo jogo),  -- (b) Sobre terra
    existeCaminhoParaBase jogo,  -- (c) Caminho para a base
    not (existemPortaisSobrepostos (portaisJogo jogo)),  -- (d) Sem sobreposição
    all validaOndasPortal (portaisJogo jogo)  -- (e) Máximo de uma onda ativa
    ]

-- | Validação das ondas
validaOndasPortal :: Portal -> Bool
validaOndasPortal portal = 
    let ondasAtivas = filter (\o -> entradaOnda o <= 0) (ondasPortal portal)
    in length ondasAtivas <= 1

-- | Validações dos inimigos
validaInimigos :: Jogo -> Bool
validaInimigos jogo = and [
    validaInimigosPortais (portaisJogo jogo),  -- (a) Estado inicial
    all (\i -> estaSobreTerreno (posicaoInimigo i) (mapaJogo jogo) Terra) (inimigosJogo jogo),  -- (b) Sobre terra
    not (any (\i -> any (estaoSobrepostas (posicaoInimigo i) . posicaoTorre) (torresJogo jogo)) (inimigosJogo jogo)),  -- (c) Sem sobreposição com torres
    all (\i -> velocidadeInimigo i > 0) (inimigosJogo jogo ++ concatMap (concatMap inimigosOnda . ondasPortal) (portaisJogo jogo)),  -- (d) Velocidade positiva
    all validaProjeteisInimigo (inimigosJogo jogo)  -- (e) Regras dos projéteis
    ]

-- | Validação dos inimigos dos portais
validaInimigosPortais :: [Portal] -> Bool
validaInimigosPortais portais = all validaInimigosPortal portais
  where
    validaInimigosPortal portal = all (\onda -> all (validaInimigoPortal portal) (inimigosOnda onda)) (ondasPortal portal)
    validaInimigoPortal portal inimigo = 
        posicaoInimigo inimigo == posicaoPortal portal &&
        vidaInimigo inimigo > 0 &&
        null (projeteisInimigo inimigo)

-- | Validação dos projéteis dos inimigos
validaProjeteisInimigo :: Inimigo -> Bool
validaProjeteisInimigo inimigo = 
    let projs = projeteisInimigo inimigo
        tipos = map tipoProjetil projs
    in length tipos == length (nub tipos) &&  -- Sem duplicados
       not (any (\t -> elem Fogo tipos && (t == Resina || t == Gelo)) tipos)  -- Sem combinações inválidas

-- | Validações das torres
validaTorres :: Jogo -> Bool
validaTorres jogo = and [
    all (\t -> estaSobreTerreno (posicaoTorre t) (mapaJogo jogo) Relva) (torresJogo jogo),  -- (a) Sobre relva
    all validaPropriedadesTorre (torresJogo jogo),  -- (b,c,d) Propriedades das torres
    not (existemTorresSobrepostas (torresJogo jogo))  -- (e) Sem sobreposição
    ]

-- | Validação das propriedades das torres
validaPropriedadesTorre :: Torre -> Bool
validaPropriedadesTorre torre = and [
    alcanceTorre torre > 0,
    rajadaTorre torre > 0,
    case cicloTorre torre of
        0 -> False
        _ -> True
    ]

-- | Verifica se existe um caminho entre os portais e a base
existeCaminhoParaBase :: Jogo -> Bool
existeCaminhoParaBase jogo = 
    any (\portal -> existeCaminho (mapaJogo jogo) (posicaoPortal portal) (posicaoBase (baseJogo jogo))) 
        (portaisJogo jogo)

-- | Verifica existência de caminhos válidos
-- Utiliza busca em largura (BFS) para encontrar
-- um caminho de terra entre duas posições
existeCaminho :: Mapa -> Posicao -> Posicao -> Bool
existeCaminho mapa inicio fim =
    let (xi, yi) = (floor $ fst inicio, floor $ snd inicio)
        (xf, yf) = (floor $ fst fim, floor $ snd fim)
        vizinhos (x, y) = filter (posicaoValida mapa) [(x-1,y), (x+1,y), (x,y-1), (x,y+1)]
        posicaoValida m (x, y) = x >= 0 && y >= 0 && x < length (head m) && y < length m && m !! y !! x == Terra
        bfs _ [] = False  -- Alterado para underscore já que visitados não é usado neste caso
        bfs visitados ((x,y):resto)
            | (x,y) == (xf,yf) = True
            | (x,y) `elem` visitados = bfs visitados resto
            | otherwise = bfs ((x,y):visitados) (resto ++ filter (`notElem` visitados) (vizinhos (x,y)))
    in bfs [] [(xi,yi)]

    
-- | Verifica posicionamento sobre terreno específico
-- Exemplo:
-- >>> estaSobreTerreno (1.5, 1.5) [[Terra, Relva], [Relva, Terra]] Terra
-- True
estaSobreTerreno :: Posicao -> Mapa -> Terreno -> Bool
estaSobreTerreno (x,y) mapa terreno =
    let i = floor y
        j = floor x
    in i >= 0 && i < length mapa && 
       j >= 0 && j < length (head mapa) && 
       (mapa !! i !! j) == terreno
       
-- | Verifica sobreposição de posições
-- Duas posições estão sobrepostas se suas coordenadas
-- arredondadas para baixo são iguais
estaoSobrepostas :: Posicao -> Posicao -> Bool
estaoSobrepostas (x1,y1) (x2,y2) = 
    (floor x1 :: Int) == (floor x2 :: Int) && 
    (floor y1 :: Int) == (floor y2 :: Int)

-- | Valida todos os critérios relativos à base
validaBase :: Jogo -> Bool
validaBase jogo = 
    let base = baseJogo jogo
    in and [
        estaSobreTerreno (posicaoBase base) (mapaJogo jogo) Terra,
        creditosBase base >= 0,
        not (any (estaoSobrepostas (posicaoBase base) . posicaoTorre) (torresJogo jogo)),
        not (any (estaoSobrepostas (posicaoBase base) . posicaoPortal) (portaisJogo jogo))
        ]

-- | Verifica se existem torres sobrepostas
existemTorresSobrepostas :: [Torre] -> Bool
existemTorresSobrepostas [] = False
existemTorresSobrepostas (t:ts) = 
    any (estaoSobrepostas (posicaoTorre t) . posicaoTorre) ts || 
    existemTorresSobrepostas ts

-- | Verifica sobreposição entre portais
-- Utiliza verificação recursiva para comparar
-- cada portal com os restantes
existemPortaisSobrepostos :: [Portal] -> Bool
existemPortaisSobrepostos [] = False
existemPortaisSobrepostos (p:ps) = 
    any (estaoSobrepostas (posicaoPortal p) . posicaoPortal) ps || 
    existemPortaisSobrepostos ps
