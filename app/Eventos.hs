{-|
Módulo      : Eventos
Descrição   : Sistema de eventos do jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>
Este módulo implementa o sistema de eventos do jogo, incluindo:
* controlos do teclado e rato
* Gestão de estados do jogo
* Sistema de colocação de torres
* Seleção de torres da loja

Principais funcionalidades:
1. controlos básicos (menu, pausa, reinício)
2. Sistema de seleção de torres
3. Validação de posicionamento
4. Gestão de recursos
-}

module Eventos where

import Graphics.Gloss.Interface.Pure.Game
import ImmutableTowers
import LI12425
import Tarefa1 (estaSobreTerreno, estaoSobrepostas)
import Common
import Data.Maybe (listToMaybe)

-- | Função principal de processamento de eventos
-- Recebe um evento e o estado atual do jogo
-- Retorna o novo estado após processar o evento
reageEventos :: Event -> ImmutableTowers -> ImmutableTowers
reageEventos event it = case event of
    -- Recebeo movimento do rato
    EventMotion pos -> 
        it { mousePos = pos }

    -- Lidar com entradas do teclado
    EventKey key Down _ _ -> case key of
        -- controlos de estado do jogo
        SpecialKey KeyEnter -> handleEnter it
        SpecialKey KeyEsc -> handleEscape it
        Char 'p' -> handlePause it
        Char 'r' -> handleRestart it
        
        -- Seleção de torres
        Char 't' -> handleNextTower it
        Char '1' -> handleSelectFirstTower it
        Char '2' -> handleSelectTowerByIndex it 1
        Char '3' -> handleSelectTowerByIndex it 2
        
        -- Clique do rato para colocação de torres
        MouseButton LeftButton -> handleTowerPlacement it
        
        _ -> it
    
    -- Ignorar outros eventos
    _ -> it

-- | Manipuladores de estados do jogo
-- Controlam transições entre:
-- * Menu -> Jogo
-- * Jogo -> Pausa
-- * Vitória/Derrota -> Reinício
handleEnter :: ImmutableTowers -> ImmutableTowers
handleEnter it = case estado it of 
    Menu -> it { estado = Jogando }
    Pausa -> it { estado = Jogando }
    _ -> it

handleEscape :: ImmutableTowers -> ImmutableTowers
handleEscape it = case estado it of
    Jogando -> it { estado = Menu }
    Pausa -> it { estado = Menu }
    _ -> it

handlePause :: ImmutableTowers -> ImmutableTowers
handlePause it = case estado it of
    Jogando -> it { estado = Pausa }
    Pausa -> it { estado = Jogando }
    _ -> it

handleRestart :: ImmutableTowers -> ImmutableTowers
handleRestart it = case estado it of
    Vitoria -> initialState
    Derrota -> initialState
    _ -> it

-- | Manipuladores de seleção de torres
-- Permitem:
-- * Selecionar próxima torre
-- * Selecionar torre específica
-- * Colocar torre selecionada
handleNextTower :: ImmutableTowers -> ImmutableTowers
handleNextTower it = case estado it of
    Jogando -> proximaTorreLoja it
    _ -> it

handleSelectFirstTower :: ImmutableTowers -> ImmutableTowers
handleSelectFirstTower it = case estado it of
    Jogando -> it { selecao = listToMaybe (lojaJogo $ jogo it) }
    _ -> it

handleSelectTowerByIndex :: ImmutableTowers -> Int -> ImmutableTowers
handleSelectTowerByIndex it idx = case estado it of
    Jogando -> 
        let loja = lojaJogo $ jogo it
        in if idx < length loja 
           then it { selecao = Just (loja !! idx) }
           else it
    _ -> it


{-
-- Add to Eventos.hs

-- | Debug helper to show grid position
debugPosition :: Posicao -> String
debugPosition (x,y) = "Grid: (" ++ show (floor x) ++ "," ++ show (floor y) ++ 
                     ") Exact: (" ++ show x ++ "," ++ show y ++ ")"

handleTowerPlacement :: ImmutableTowers -> ImmutableTowers
handleTowerPlacement it@ImmutableTowers{estado = Jogando} = 
    case selecao it of
        Just (custo, torre) -> 
            let screenPos = mousePos it
                rawMapPos = screenToMap screenPos
                mapPos = snapToGrid rawMapPos
                mapa = mapaJogo $ jogo it
                (x,y) = mapPos
                isValidX = x >= 0 && x < fromIntegral (length (head mapa))
                isValidY = y >= 0 && y < fromIntegral (length mapa)
                gridX = floor x
                gridY = floor y
                isGrass = isValidX && isValidY && mapa !! gridY !! gridX == Relva
                noOverlap = not $ any (\t -> estaoSobrepostas mapPos (posicaoTorre t)) 
                                    (torresJogo $ jogo it)
            in if isGrass && noOverlap
               then if creditosBase (baseJogo $ jogo it) >= custo
                    then placeTower (fromIntegral gridX + 0.5, fromIntegral gridY + 0.5) 
                                  custo torre it
                    else it { 
                        errorMessage = Just "Créditos insuficientes!",
                        errorTimer = 2.0
                    }
               else it { 
                    errorMessage = Just $ "Posição inválida! " ++ debugPosition mapPos,
                    errorTimer = 2.0
               }
        Nothing -> it
handleTowerPlacement it = it

-}
handleTowerPlacement :: ImmutableTowers -> ImmutableTowers
handleTowerPlacement it@ImmutableTowers{estado = Jogando} = 
    case selecao it of
        Just (custo, torre) -> 
            let screenPos = mousePos it
                mapPos = snapToGrid $ screenToMap screenPos  -- Ajustar posição do rato para grelha
                mapa = mapaJogo $ jogo it
            in if estaSobreTerreno mapPos mapa Relva && -- Usa função de validação de terreno
                  not (any (\t -> estaoSobrepostas mapPos (posicaoTorre t)) (torresJogo $ jogo it))
               then if creditosBase (baseJogo $ jogo it) >= custo
                    then placeTower mapPos custo torre it
                    else it { 
                        errorMessage = Just "Créditos insuficientes!",
                        errorTimer = 2.0
                    }
               else it { 
                    errorMessage = Just "Posição inválida!",
                    errorTimer = 2.0
               }
        Nothing -> it
handleTowerPlacement it = it


-- | Funções auxiliares para colocação de torres
-- Verificam:
-- * Validade da posição
-- * Disponibilidade de recursos
-- * Atualização do estado do jogo
isValidPlacement :: Posicao -> Creditos -> Torre -> ImmutableTowers -> Bool
isValidPlacement pos custo _ it =
    let jogo' = jogo it
        base = baseJogo jogo'
    in creditosBase base >= custo && 
       estaSobreTerreno pos (mapaJogo jogo') Relva &&
       not (any (\t -> estaoSobrepostas pos (posicaoTorre t)) (torresJogo jogo'))

placeTower :: Posicao -> Creditos -> Torre -> ImmutableTowers -> ImmutableTowers
placeTower pos custo torre it =
    let jogo' = jogo it
        base = baseJogo jogo'
    in it { 
        jogo = jogo' {
            torresJogo = torre { posicaoTorre = pos } : torresJogo jogo',
            baseJogo = base { creditosBase = creditosBase base - custo }
        },
        selecao = Nothing  -- Limpar seleção após colocação
    }

proximaTorreLoja :: ImmutableTowers -> ImmutableTowers
proximaTorreLoja it = 
    case selecao it of
        Nothing -> handleSelectFirstTower it
        Just (currentCost, _) -> 
            let loja = lojaJogo $ jogo it
                currentIdx = findTorreIndex currentCost loja
                nextIdx = (currentIdx + 1) `mod` length loja
            in it { selecao = Just (loja !! nextIdx) }

-- Função auxiliar para encontrar o índice da torre na loja
findTorreIndex :: Creditos -> Loja -> Int
findTorreIndex _ [] = 0
findTorreIndex cost ((c,_):xs) 
    | cost == c = 0
    | otherwise = 1 + findTorreIndex cost xs
