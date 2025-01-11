{-|
Módulo      : Main
Descrição   : Ponto de entrada do jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>
              
Este módulo inicializa o jogo e configura:
* Janela principal
* Sistema de renderização
* Controlador de eventos
* Sistema de tempo
-}

module Main where

import Desenhar
import Eventos
import Graphics.Gloss
import ImmutableTowers
import Tempo

-- | Configuração da janela principal
-- Dimensões: 1920x1080 pixels
-- Posição: Centrada (0,0)
janela :: Display
janela = InWindow "Immutable Towers" (1920, 1080) (0, 0)

-- | Cor de fundo da janela
fundo :: Color
fundo = white

-- | Taxa de atualização (frames por segundo)

fr :: Int
fr = 60

-- | Função principal
-- Inicializa o jogo com:
-- * Estado inicial (initialState)
-- * Sistema de renderização (desenha)
-- * Controlador de eventos (reageEventos)
-- * Sistema de tempo (reageTempo)
main :: IO ()
main = do
  putStrLn "Hello from Immutable Towers!"
  play janela fundo fr initialState desenha reageEventos reageTempo
