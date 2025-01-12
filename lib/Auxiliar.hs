{-|
Módulo      : Auxiliar
Descrição   : Funções auxiliares 
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>

Este módulo contém funções auxiliares para o jogo, incluindo:
* Cálculos de distância
* Verificação de posicionamento
* Validação de propriedades numéricas
* Verificação de caminhos válidos
* Deteção de sobreposições

Principais funcionalidades:
1. Cálculo de distância entre posições
2. Verificação de terreno
3. Verificação de sobreposições
-}

module Auxiliar where 
import LI12425


-- | Calcula a distância entre duas posições
-- Exemplo:
-- >>> distancia (0,0) (3,4)
-- 5.0
distancia :: Posicao -> Posicao -> Float
distancia (x1, y1) (x2, y2) = sqrt ((x2 - x1) ** 2 + (y2 - y1) ** 2)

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


-- | Verifica se uma posição está dentro dos limites do mapa
posicaoValida :: Mapa -> Posicao -> Bool
posicaoValida mapa (x,y) =
    let i = floor y
        j = floor x
    in i >= 0 && i < length mapa && 
       j >= 0 && j < length (head mapa)