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

desenha :: ImmutableTowers -> Picture
desenha _ = Translate (-450) 0 $ Scale 0.5 0.5 $ Text "Welcome to Immutable Towers!"

-- | Função principal de renderização
-- Escolhe o modo de renderização baseado no estado do jogo:
-- * Menu inicial
-- * Jogo em execução
-- * Pausa
-- * Vitória
-- * Derrota
desenha :: ImmutableTowers -> Picture
desenha it = case estado it of
    Menu -> desenhaMenu
    Jogando -> Pictures [desenhaJogo it]
    Pausa -> desenhaPausa it
    Vitoria -> desenhaVitoria
    Derrota -> desenhaDerrota

-- | Renderização do estado de jogo ativo
-- Combina todas as camadas visuais:
-- * Mapa base
-- * Entidades (base, torres, inimigos, portais)
-- * Interface do utilizador
desenhaJogo :: ImmutableTowers -> Picture
desenhaJogo it = Pictures [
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
    | otherwise = 
        maybe fallback id $ I.getImage "basic" (I.enemyImages I.gameImages)
  where
    fallback = Color red $ circleSolid (tamanhoCelula/3)

desenhaPortal :: Portal -> Picture
desenhaPortal portal = Translate x y $ I.portalImage I.gameImages
  where
    (x, y) = mapToScreen $ posicaoPortal portal

desenhaDebug :: ImmutableTowers -> Picture
desenhaDebug _ = Pictures
    [ -- Draw grid
      Color (makeColor 0.5 0.5 0.5 0.3) $ Pictures
        [ Pictures [ Line [(x*64-512, -384), (x*64-512, 384)] | x <- [0..16] ]
        , Pictures [ Line [(-512, y*64-384), (512, y*64-384)] | y <- [0..12] ]
        ]
    -- Draw coordinates
    , Color red $ Pictures
        [ Translate (x*64-512) (y*64-384) $ Scale 0.1 0.1 $ 
          Text (show (x,y)) | x <- [0..16], y <- [0..12]
        ]
    ]

desenhaErrorMessage :: Maybe String -> Picture
desenhaErrorMessage Nothing = Blank
desenhaErrorMessage (Just msg) = Translate (-400) (-300) $ 
    Scale 0.2 0.2 $ Text msg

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
desenhaVidaBase base = Translate (-400) 300 $ 
    Scale 0.2 0.2 $ Text $ "Vida: " ++ show (round (vidaBase base) :: Integer)

desenhaCreditos :: Base -> Picture
desenhaCreditos base = Translate (-400) 250 $ 
    Scale 0.2 0.2 $ Text $ "Créditos: " ++ show (creditosBase base)

desenhaTorreSelecionada :: Maybe (Creditos, Torre) -> Picture
desenhaTorreSelecionada Nothing = Blank
desenhaTorreSelecionada (Just (custo, _)) = 
    Translate (-400) 200 $ Scale 0.2 0.2 $ 
    Text $ "Torre selecionada: " ++ show custo ++ " créditos"

desenhaMenu :: Picture
desenhaMenu = Pictures [
    Translate (-200) 0 $ Scale 0.3 0.3 $ Text "Immutable Towers",
    Translate (-150) (-50) $ Scale 0.2 0.2 $ Text "Pressione ENTER para comecar"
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