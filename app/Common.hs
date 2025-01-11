{-|
Módulo      : Common
Descrição   : Definições comuns e utilitários
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>
Este módulo contém definições e funções comuns utilizadas em todo o jogo:
* Constantes de dimensão e escala
* Conversões de coordenadas
* Funções de alinhamento à grelha
-}

module Common where

--import Graphics.Gloss

-- | Constantes de dimensão
-- | Tamanho de cada célula do mapa em píxeis
tamanhoCelula :: Float
tamanhoCelula = 64

-- | Dimensões do mapa em células
-- | Largura do mapa em células
mapWidth :: Int
mapWidth = 16

-- | Altura do mapa em células
mapHeight :: Int
mapHeight = 12

-- | Deslocamentos para centralização
-- | Deslocamento horizontal para centralizar o mapa
offsetX :: Float
offsetX = fromIntegral mapWidth * tamanhoCelula / 2

-- | Deslocamento vertical para centralizar o mapa
offsetY :: Float
offsetY = fromIntegral mapHeight * tamanhoCelula / 2

-- | Converte coordenadas do mapa para coordenadas do ecrã
-- | Exemplo:
-- | >>> mapToScreen (1.0, 1.0)
-- | (-448.0, -320.0)
mapToScreen :: (Float, Float) -> (Float, Float)
mapToScreen (x, y) = 
    ( x * tamanhoCelula - offsetX
    , y * tamanhoCelula - offsetY
    )

-- | Converte coordenadas do ecrã para coordenadas do mapa
-- | Exemplo:
-- | >>> screenToMap (-448.0, -320.0)
-- | (1.0, 1.0)
screenToMap :: (Float, Float) -> (Float, Float)
screenToMap (x, y) = 
    ( (x + offsetX) / tamanhoCelula
    , (y + offsetY) / tamanhoCelula
    )

-- | Ajusta uma posição para o centro da célula mais próxima
-- | Exemplo:
-- | >>> snapToGrid (1.2, 1.7)
-- | (1.5, 1.5)
snapToGrid :: (Float, Float) -> (Float, Float)
snapToGrid (x, y) = 
    let roundToGrid :: Float -> Float
        roundToGrid n = fromIntegral (round n :: Int) + 0.5
    in (roundToGrid x, roundToGrid y)