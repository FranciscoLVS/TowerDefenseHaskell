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
import Auxiliar
import Common
import Desenhar (getCurrentLevel)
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
        SpecialKey KeyTab -> handleEscape it --Deveria ser KeyEsc mas não funciona por causa de ser somente import Graphics.Gloss e não ter tbm Graphics.Gloss.Interface.Io.Game, por isso fica o tab
        SpecialKey KeyEnter -> handleEnter it
        SpecialKey KeyLeft -> handleLevelSelect (-1) it
        SpecialKey KeyRight -> handleLevelSelect 1 it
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
    Menu -> it { estado = Level 1 }
    Level n -> if n `elem` niveisDesbloqueados it
               then it { estado = Jogando, jogo = getJogoByLevel n }
               else it
    Vitoria -> unlockNextLevel it
    _ -> it

handleLevelSelect :: Int -> ImmutableTowers -> ImmutableTowers
handleLevelSelect nivel it = case estado it of
    Level n -> it { estado = Level (bound (n + nivel)) }
    _ -> it
  where
    bound n = max 1 (min 3 n)

unlockNextLevel :: ImmutableTowers -> ImmutableTowers
unlockNextLevel it = 
    let currentLevel = getCurrentLevel (jogo it)
        nextLevel = currentLevel + 1
    in if nextLevel <= 3
       then it { niveisDesbloqueados = nextLevel : niveisDesbloqueados it
               , estado = Menu }
       else it { estado = Menu }


handleEscape :: ImmutableTowers -> ImmutableTowers
handleEscape it = case estado it of
    Jogando -> it { estado = Pausa }
    Pausa -> it { estado = Menu }
    Level _ -> it { estado = Menu }
    GameComplete -> it { estado = Menu }
    _ -> it

handlePause :: ImmutableTowers -> ImmutableTowers
handlePause it = case estado it of
    Jogando -> it { estado = Pausa }
    Pausa -> it { estado = Jogando }
    _ -> it

handleRestart :: ImmutableTowers -> ImmutableTowers
handleRestart it = case estado it of
    Jogando -> it { jogo = getJogoByLevel (getCurrentLevel $ jogo it) }
    Derrota -> initialState { niveisDesbloqueados = niveisDesbloqueados it }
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
                        errorMessage = Just "Creditos insuficientes!",
                        errorTimer = 2.0
                    }
               else it { 
                    errorMessage = Just "Posicao invalida!",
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
