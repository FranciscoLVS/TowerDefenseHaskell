{-|
Módulo      : Desenhar
Descrição   : Sistema de renderização do jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>
Este módulo implementa o sistema de renderização do jogo, incluindo:
* Renderização do mapa e terrenos
* Renderização de entidades (torres, inimigos, base)
* Interface do utilizador
* Estados do jogo (menu, pausa, vitória/derrota)

Principais funcionalidades:
1. Renderização da grelha do jogo
2. Sistema de sprites e fallbacks
3. Interface do utilizador
4. Debug visual
-}

module Desenhar where

import Graphics.Gloss
import ImmutableTowers
import LI12425
import Common
import qualified Imagens as I

-- | Função principal de renderização
-- Escolhe o modo de renderização baseado no estado do jogo:
-- * Menu inicial
-- * Jogo em execução
-- * Pausa
-- * Vitória
-- * Derrota
-- * Seleção do nível
desenha :: ImmutableTowers -> Picture
desenha it = case estado it of
    Menu -> desenhaMenu
    Jogando -> Pictures [desenhaJogo it]
    Pausa -> desenhaPausa it
    Vitoria -> desenhaVitoria
    Derrota -> desenhaDerrota
    Level n -> desenhaLevel n (niveisDesbloqueados it)
    GameComplete -> desenhaGameComplete

-- | Renderização do estado de jogo ativo
-- Combina todas as camadas visuais:
-- * Mapa base
-- * Entidades (base, torres, inimigos, portais)
-- * Interface do utilizador
desenhaJogo :: ImmutableTowers -> Picture
desenhaJogo it = Pictures [
    I.gameBackground I.gameImages,
    desenhaMapa (mapaJogo $ jogo it),
    desenhaBase (baseJogo $ jogo it),
    Pictures $ map desenhaTorre (torresJogo $ jogo it),
    Pictures $ map desenhaInimigo (inimigosJogo $ jogo it),
    Pictures $ map desenhaPortal (portaisJogo $ jogo it),
    desenhaInterface it
    ]

-- | Renderização do mapa
-- Desenha cada célula do mapa com o terreno apropriado:
-- * Relva: Verde (para torres)
-- * Terra: Castanho (para caminhos)
-- * Água: Azul (obstáculo)
desenhaMapa :: Mapa -> Picture
desenhaMapa mapa = Pictures
    [ Translate x y $ desenhaTerreno (mapa !! y' !! x')
    | x' <- [0..length (head mapa) - 1]
    , y' <- [0..length mapa - 1]
    , let (x, y) = mapToScreen (fromIntegral x' + 0.5, fromIntegral y' + 0.5)
    ]

desenhaTerreno :: Terreno -> Picture
desenhaTerreno terreno = case terreno of
    Relva -> maybe fallback id $ I.getImage "grass" (I.terrainImages I.gameImages)
    Terra -> maybe fallback id $ I.getImage "dirt" (I.terrainImages I.gameImages)
    Agua -> maybe fallback id $ I.getImage "water" (I.terrainImages I.gameImages)
  where
    fallback = Color (makeColor 0.5 0.5 0.5 1.0) $ rectangleSolid tamanhoCelula tamanhoCelula

-- | Renderização de entidades individuais
-- Define como cada tipo de entidade é apresentada:
-- * Base: Sprite ou círculo
-- * Torres: Sprite baseado no tipo
-- * Inimigos: Sprite baseado no estado
desenhaBase :: Base -> Picture
desenhaBase base = Translate x y $ I.baseImage I.gameImages
  where
    (x, y) = mapToScreen $ posicaoBase base

desenhaTorre :: Torre -> Picture
desenhaTorre torre = Translate x y $ case tipoProjetil (projetilTorre torre) of
    Fogo -> maybe fallback id $ I.getImage "fire" (I.towerImages I.gameImages)
    Gelo -> maybe fallback id $ I.getImage "ice" (I.towerImages I.gameImages)
    Resina -> maybe fallback id $ I.getImage "resin" (I.towerImages I.gameImages)
  where
    (x, y) = mapToScreen $ posicaoTorre torre
    fallback = Color red $ circleSolid (tamanhoCelula/2)

desenhaInimigo :: Inimigo -> Picture
desenhaInimigo inimigo = Translate x y $ desenhaInimigoPorEstado inimigo
  where
    (x, y) = mapToScreen $ posicaoInimigo inimigo

desenhaInimigoPorEstado :: Inimigo -> Picture
desenhaInimigoPorEstado inimigo
    | any ((== Gelo) . tipoProjetil) (projeteisInimigo inimigo) = 
        maybe fallback id $ I.getImage "frozen" (I.enemyImages I.gameImages)
    | any ((== Fogo) . tipoProjetil) (projeteisInimigo inimigo) = 
        maybe fallback id $ I.getImage "burning" (I.enemyImages I.gameImages)
    | vidaInimigo inimigo == 75 = -- Inimigo rápido
        maybe fallback id $ I.getImage "fast" (I.enemyImages I.gameImages)
    | vidaInimigo inimigo == 200 = --Inimigo tanque
        maybe fallback id $ I.getImage "tank" (I.enemyImages I.gameImages)
    | vidaInimigo inimigo == 150 = -- Inimigo elite
        maybe fallback id $ I.getImage "elite" (I.enemyImages I.gameImages)
    | otherwise = -- Inimigo básico
        maybe fallback id $ I.getImage "basic" (I.enemyImages I.gameImages)
  where
    fallback = Color red $ circleSolid (tamanhoCelula/3)


desenhaPortal :: Portal -> Picture
desenhaPortal portal = Translate x y $ I.portalImage I.gameImages
  where
    (x, y) = mapToScreen $ posicaoPortal portal


-- | Renderização da interface
-- Mostra informações do jogo:
-- * Vida da base
-- * Créditos disponíveis
-- * Torre selecionada
-- * Mensagens de erro
desenhaInterface :: ImmutableTowers -> Picture
desenhaInterface it = Pictures [
    desenhaVidaBase (baseJogo $ jogo it),
    desenhaCreditos (baseJogo $ jogo it),
    desenhaTorreSelecionada (selecao it),
    desenhaErrorMessage (errorMessage it)
    ]

desenhaVidaBase :: Base -> Picture
desenhaVidaBase base = Translate (-900) 500 $ 
    Scale 0.2 0.2 $ Text $ "Vida: " ++ show (round (vidaBase base) :: Integer)

desenhaCreditos :: Base -> Picture
desenhaCreditos base = Translate (-900) 450 $ 
    Scale 0.2 0.2 $ Text $ "Creditos: " ++ show (creditosBase base)

desenhaTorreSelecionada :: Maybe (Creditos, Torre) -> Picture
desenhaTorreSelecionada Nothing = Blank
desenhaTorreSelecionada (Just (custo, _)) = 
    Translate (-900) 400 $ Scale 0.2 0.2 $ 
    Text $ "Torre selecionada: " ++ show custo ++ " creditos"

desenhaMenu :: Picture
desenhaMenu = Pictures [
    I.menuBackground I.gameImages,
    Translate (-200) 0 $ Scale 0.3 0.3 $ Text "Immutable Towers",
    Translate (-150) (-50) $ Scale 0.2 0.2 $ Text "Pressione ENTER para comecar"
    ]

desenhaLevel :: Int -> [Int] -> Picture
desenhaLevel selectedLevel unlockedLevels = Pictures [
        Translate (-100) 100 $ Color black $ Scale 0.3 0.3 $ Text "Selecionar Nivel",
        
        Pictures [drawLevelButton n selectedLevel (n `elem` unlockedLevels) | n <- [1..3]],
        
        Translate (-150) (-50) $ Color black $ Scale 0.15 0.15 $ 
            Text "Use as setas para selecionar, ENTER para começar"
        ]
  where
    drawLevelButton n current unlocked = 
        let xPos = fromIntegral (n-2) * 150
            buttonColor = if not unlocked   
                         then greyN 0.5
                         else if n == current 
                              then green
                              else white
            lockText = if not unlocked then "🔒" else show n
        in Translate xPos 0 $ Color buttonColor $  
           Pictures [
               rectangleWire 100 40,
               rectangleSolid 98 38,
               Color black $ Translate (-20) (-8) $ Scale 0.15 0.15 $ 
                   Text ("Nivel " ++ lockText)
           ]

desenhaPausa :: ImmutableTowers -> Picture
desenhaPausa it = Pictures [
    desenhaJogo it,
    Translate (-100) 0 $ Scale 0.3 0.3 $ Text "PAUSA"
    ]

desenhaVitoria :: Picture
desenhaVitoria = Pictures [
    Translate (-150) 0 $ Scale 0.3 0.3 $ Text "VITORIA!",
    Translate (-200) (-50) $ Scale 0.2 0.2 $ Text "Pressione R para reiniciar"
    ]

desenhaDerrota :: Picture
desenhaDerrota = Pictures [
    Translate (-150) 0 $ Scale 0.3 0.3 $ Text "DERROTA!",
    Translate (-200) (-50) $ Scale 0.2 0.2 $ Text "Pressione R para reiniciar"
    ]

desenhaGameComplete :: Picture
desenhaGameComplete = Pictures [
    Translate (-200) 0 $ Scale 0.3 0.3 $ Text "Parabens! Jogo Completo!",
    Translate (-150) (-50) $ Scale 0.2 0.2 $ Text "Pressione TAB para voltar ao menu"
    ]

desenhaErrorMessage :: Maybe String -> Picture
desenhaErrorMessage Nothing = Blank
desenhaErrorMessage (Just msg) = Translate 600 (-500) $ 
    Scale 0.2 0.2 $ Text msg

-- | Obtém o nível atual do jogo, seria mais fácil usar o eq para comparar diretamente mas teria de mudar no data para deriving Eq em quase tudo
getCurrentLevel :: Jogo -> Int
getCurrentLevel j
    | length (portaisJogo j) == 2 && length (head $ mapaJogo j) == 12 = 1  -- Nível 1 tem 2 portais, largura do mapa 12
    | length (portaisJogo j) == 2 && length (head $ mapaJogo j) == 14 = 2  -- Nível 2 tem 2 portais, largura do mapa 14
    | length (portaisJogo j) == 3 && length (head $ mapaJogo j) == 16 = 3  -- Nível 3 tem 3 portais, largura do mapa 16
    | otherwise = 1