{-|
Módulo      : Imagens
Descrição   : Sistema de gestão de recursos gráficos
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>
              
Este módulo implementa o sistema de carregamento e gestão de imagens do jogo:
* Carregamento de sprites das torres
* Carregamento de sprites dos inimigos
* Carregamento de texturas de terreno
* Gestão de recursos gráficos globais

Principais funcionalidades:
1. Carregamento único de recursos
2. Redimensionamento automático
3. Acesso indexado às imagens
4. Fallbacks gráficos
-}

module Imagens where

import Graphics.Gloss
import System.IO.Unsafe (unsafePerformIO)
import Common (tamanhoCelula)

-- | Estrutura de dados para armazenar todas as imagens do jogo
data GameImages = GameImages {
    towerImages :: [(String, Picture)],     -- ^ Sprites das torres
    enemyImages :: [(String, Picture)],     -- ^ Sprites dos inimigos
    terrainImages :: [(String, Picture)],   -- ^ Texturas de terreno
    baseImage :: Picture,                   -- ^ Sprite da base
    portalImage :: Picture,                 -- ^ Sprite do portal
    menuBackground :: Picture,              -- ^ Imagem de fundo do menu
    gameBackground :: Picture               -- ^ Imagem de fundo do jogo
}

-- | Carrega todas as imagens do jogo
-- Processo:
-- 1. Carrega torres (fogo, gelo, resina)
-- 2. Carrega inimigos (básico, congelado, queimando)
-- 3. Carrega terrenos (relva, terra, água)
-- 4. Carrega base e portal
-- 5. Carrega imagens do background para o menu e para o jogo
loadGameImages :: IO GameImages
loadGameImages = do
    --putStrLn "Starting to load images..."
    
    -- Torres
    --putStrLn "Loading tower images..."
    fireTower <- loadBMP "assets/towers/fire_tower.bmp"
    let scaledFireTower = Scale (tamanhoCelula/64) (tamanhoCelula/64) fireTower
    --putStrLn "Loaded fire tower"
    
    iceTower <- loadBMP "assets/towers/ice_tower.bmp"
    let scaledIceTower = Scale (tamanhoCelula/64) (tamanhoCelula/64) iceTower
    --putStrLn "Loaded ice tower"
    
    resinTower <- loadBMP "assets/towers/resin_tower.bmp"
    let scaledResinTower = Scale (tamanhoCelula/64) (tamanhoCelula/64) resinTower
    --putStrLn "Loaded resin tower"
    
    -- Inimgos
    --putStrLn "Loading enemy images..."
    basicEnemy <- loadBMP "assets/enemies/basic_enemy.bmp"
    let scaledBasicEnemy = Scale (tamanhoCelula/64) (tamanhoCelula/64) basicEnemy

    fastEnemy <- loadBMP "assets/enemies/fast_enemy.bmp"
    let scaledFastEnemy = Scale (tamanhoCelula/64) (tamanhoCelula/64) fastEnemy
    
    tankEnemy <- loadBMP "assets/enemies/tank_enemy.bmp"
    let scaledTankEnemy = Scale (tamanhoCelula/64) (tamanhoCelula/64) tankEnemy
    
    eliteEnemy <- loadBMP "assets/enemies/elite_enemy.bmp"
    let scaledEliteEnemy = Scale (tamanhoCelula/64) (tamanhoCelula/64) eliteEnemy
    
    frozenEnemy <- loadBMP "assets/enemies/frozen_enemy.bmp"
    let scaledFrozenEnemy = Scale (tamanhoCelula/64) (tamanhoCelula/64) frozenEnemy
    
    burningEnemy <- loadBMP "assets/enemies/burning_enemy.bmp"
    let scaledBurningEnemy = Scale (tamanhoCelula/64) (tamanhoCelula/64) burningEnemy
    --putStrLn "Loaded enemy images"
    
    -- Terreno
    --putStrLn "Loading terrain images..."
    grass <- loadBMP "assets/terrain/grass.bmp"
    let scaledGrass = Scale (tamanhoCelula/64) (tamanhoCelula/64) grass
    
    dirt <- loadBMP "assets/terrain/dirt.bmp"
    let scaledDirt = Scale (tamanhoCelula/64) (tamanhoCelula/64) dirt
    
    water <- loadBMP "assets/terrain/water.bmp"
    let scaledWater = Scale (tamanhoCelula/64) (tamanhoCelula/64) water
    --putStrLn "Loaded terrain images"
    
    -- Base e Portal
    --putStrLn "Loading base and portal images..."
    base <- loadBMP "assets/base.bmp"
    let scaledBase = Scale (tamanhoCelula/64) (tamanhoCelula/64) base
    
    portal <- loadBMP "assets/portal.bmp"
    let scaledPortal = Scale (tamanhoCelula/64) (tamanhoCelula/64) portal
    --putStrLn "Loaded base and portal"

    -- Backgrounds
    menuBg <- loadBMP "assets/backgrounds/menu_bg.bmp"
    gameBg <- loadBMP "assets/backgrounds/game_bg.bmp"
    
    return GameImages {
        towerImages = [
            ("fire", scaledFireTower),
            ("ice", scaledIceTower),
            ("resin", scaledResinTower)
        ],
        enemyImages = [
            ("basic", scaledBasicEnemy),
            ("fast", scaledFastEnemy),
            ("tank", scaledTankEnemy),
            ("elite", scaledEliteEnemy),
            ("frozen", scaledFrozenEnemy),
            ("burning", scaledBurningEnemy)
        ],
        terrainImages = [
            ("grass", scaledGrass),
            ("dirt", scaledDirt),
            ("water", scaledWater)
        ],
        baseImage = scaledBase,
        portalImage = scaledPortal,
        menuBackground = menuBg,
        gameBackground = gameBg
    }

-- | Imagens globais do jogo (carregadas uma única vez)
-- Utiliza unsafePerformIO para carregamento único
gameImages :: GameImages
gameImages = unsafePerformIO loadGameImages

-- | Obtém uma imagem pelo seu identificador
-- Exemplo:
-- >>> getImage "fire" (towerImages gameImages)
-- Just <Picture>
getImage :: String -> [(String, Picture)] -> Maybe Picture
getImage key = lookup key

