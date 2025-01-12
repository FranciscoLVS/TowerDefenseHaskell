{-|
Módulo      : Tarefa1Spec
Descrição   : Testes para os invariantes do jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>
Este módulo contém a suite de testes para a verificação dos invariantes do jogo (Tarefa1).
Testa os seguintes componentes:
* Validação da base e seus recursos
* Validação das torres e suas propriedades
* Validação dos portais e suas ondas
* Validação dos inimigos e seus estados
* Verificação de terrenos e sobreposições
-}

module Tarefa1Spec (testesTarefa1) where

import Test.HUnit
import LI12425
import Tarefa1
import Auxiliar

-- | Mapa de teste com vários tipos de terreno
mapaTest :: Mapa
mapaTest = [
    [Terra, Relva, Agua],
    [Terra, Terra, Terra],
    [Relva, Terra, Relva]
    ]

-- | Testes para validação da base
-- Verifica:
-- * Posicionamento válido
-- * Créditos não negativos
-- * Ausência de sobreposições
testesBase :: Test
testesBase = TestLabel "Testes Base" $ test [
    "Base válida" ~: True ~=? validaBase jogoValido,
    "Base em água" ~: False ~=? validaBase jogoBaseAgua,
    "Base com créditos negativos" ~: False ~=? validaBase jogoBaseCredNeg,
    "Base sobreposta com torre" ~: False ~=? validaBase jogoBaseSobreTorre
    ]
  where
    jogoValido = criaJogo (Base 100 (1.0, 1.0) 100) [] [] mapaTest []
    jogoBaseAgua = criaJogo (Base 100 (0.0, 2.0) 100) [] [] mapaTest []
    jogoBaseCredNeg = criaJogo (Base 100 (1.0, 1.0) (-10)) [] [] mapaTest []
    jogoBaseSobreTorre = criaJogo (Base 100 (0.0, 0.0) 100) [] [torreTest (0.0, 0.0)] mapaTest []

-- | Testes para validação das torres
-- Verifica:
-- * Posicionamento em relva
-- * Alcance positivo
-- * Rajada positiva
-- * Ausência de sobreposições
testesTorres :: Test
testesTorres = TestLabel "Testes Torres" $ test [
    "Torre em relva" ~: True ~=? validaTorres jogoTorreValida,
    "Torre em água" ~: False ~=? validaTorres jogoTorreAgua,
    "Torres sobrepostas" ~: False ~=? validaTorres jogoTorresSobrepostas,
    "Torre alcance negativo" ~: False ~=? validaTorres jogoTorreAlcanceNeg,
    "Torre rajada zero" ~: False ~=? validaTorres jogoTorreRajadaZero
    ]
  where
    jogoTorreValida = criaJogo baseTest [] [torreTest (1.0, 0.0)] mapaTest []  -- Position of Relva
    jogoTorreAgua = criaJogo baseTest [] [torreTest (2.0, 0.0)] mapaTest []    -- Position of Agua
    jogoTorresSobrepostas = criaJogo baseTest [] [torreTest (1.0, 0.0), torreTest (1.0, 0.0)] mapaTest []
    jogoTorreAlcanceNeg = criaJogo baseTest [] [Torre (1.0, 0.0) 10 (-1) 1 1 0 projTest] mapaTest []
    jogoTorreRajadaZero = criaJogo baseTest [] [Torre (1.0, 0.0) 10 1 0 1 0 projTest] mapaTest []

-- | Testes para validação dos portais
-- Verifica:
-- * Posicionamento válido
-- * Ausência de sobreposições
-- * Ondas ativas
testesPortais :: Test
testesPortais = TestLabel "Testes Portais" $ test [
    "Portal válido" ~: True ~=? validaPortais jogoPortalValido,
    "Sem portais" ~: False ~=? validaPortais jogoSemPortal,
    "Portal em água" ~: False ~=? validaPortais jogoPortalAgua,
    "Portais sobrepostos" ~: False ~=? validaPortais jogoPortaisSobrepostos,
    "Múltiplas ondas ativas" ~: False ~=? validaPortais jogoPortalMultiOndas
    ]
  where
    jogoPortalValido = criaJogo baseTest [portalTest (1, 1)] [] mapaTest []
    jogoSemPortal = criaJogo baseTest [] [] mapaTest []
    jogoPortalAgua = criaJogo baseTest [portalTest (0, 2)] [] mapaTest []
    jogoPortaisSobrepostos = criaJogo baseTest [portalTest (1, 1), portalTest (1, 1)] [] mapaTest []
    jogoPortalMultiOndas = criaJogo baseTest [portalMultiOndasTest] [] mapaTest []

-- | Testes para validação dos inimigos
-- Verifica:
-- * Posicionamento válido
-- * Velocidade positiva
-- * Projéteis compatíveis
testesInimigos :: Test
testesInimigos = TestLabel "Testes Inimigos" $ test [
    "Inimigo válido" ~: True ~=? validaInimigos jogoInimigoValido,
    "Inimigo em água" ~: False ~=? validaInimigos jogoInimigoAgua,
    "Inimigo velocidade negativa" ~: False ~=? validaInimigos jogoInimigoVelNeg,
    "Inimigos com projéteis duplicados" ~: False ~=? validaInimigos jogoInimigoProjDup,
    "Inimigos com projéteis incompatíveis" ~: False ~=? validaInimigos jogoInimigoProjIncomp
    ]
  where
    jogoInimigoValido = criaJogo baseTest [] [] mapaTest [inimigoTest (1, 1)]
    jogoInimigoAgua = criaJogo baseTest [] [] mapaTest [inimigoTest (0, 2)]
    jogoInimigoVelNeg = criaJogo baseTest [] [] mapaTest [Inimigo (1, 1) Norte 100 (-1) 10 10 []]
    jogoInimigoProjDup = criaJogo baseTest [] [] mapaTest [Inimigo (1, 1) Norte 100 1 10 10 [projFogo, projFogo]]
    jogoInimigoProjIncomp = criaJogo baseTest [] [] mapaTest [Inimigo (1, 1) Norte 100 1 10 10 [projFogo, projGelo]]

-- | Funções auxiliares para criar objetos de teste
baseTest :: Base
baseTest = Base 100 (1.0, 1.0) 100  -- Order: vidaBase posicaoBase creditosBase

torreTest :: Posicao -> Torre
torreTest pos = Torre pos 10 2 1 1 0 projTest

portalTest :: Posicao -> Portal
portalTest pos = Portal pos [ondaTest]

ondaTest :: Onda
ondaTest = Onda [inimigoTest (0, 0)] 1 1 0

inimigoTest :: Posicao -> Inimigo
inimigoTest pos = Inimigo pos Norte 100 1 10 10 []

projTest :: Projetil
projTest = Projetil Fogo (Finita 1)

projFogo :: Projetil
projFogo = Projetil Fogo (Finita 1)

projGelo :: Projetil
projGelo = Projetil Gelo (Finita 1)

portalMultiOndasTest :: Portal
portalMultiOndasTest = Portal (1, 1) [ondaAtiva, ondaAtiva]
  where
    ondaAtiva = Onda [inimigoTest (0, 0)] 1 1 0

-- | Função auxiliar para criar jogos de teste
-- Combina os elementos básicos num estado de jogo completo
criaJogo :: Base -> [Portal] -> [Torre] -> Mapa -> [Inimigo] -> Jogo
criaJogo b p t m i = Jogo b p t m i []

-- | Testes para validação de terreno
-- Verifica:
-- * Posições válidas em diferentes terrenos
-- * Posições fora do mapa
-- * Posições negativas
testesSobreTerreno :: Test
testesSobreTerreno = TestLabel "Testes estaSobreTerreno" $ test [
    "Posição válida em Terra" ~: True ~=? estaSobreTerreno (1.0, 1.0) mapaTest Terra,
    "Posição válida em Relva" ~: True ~=? estaSobreTerreno (1.0, 0.0) mapaTest Relva,
    "Posição válida em Água" ~: True ~=? estaSobreTerreno (2.0, 0.0) mapaTest Agua,
    "Posição fora do mapa" ~: False ~=? estaSobreTerreno (5.0, 5.0) mapaTest Terra,
    "Posição negativa" ~: False ~=? estaSobreTerreno (-1.0, -1.0) mapaTest Terra
    ]

-- | Testes para verificação de sobreposição
-- Verifica:
-- * Posições na mesma célula
-- * Posições em células diferentes
-- * Posições distantes
testesSobreposicao :: Test
testesSobreposicao = TestLabel "Testes estaoSobrepostas" $ test [
    "Mesma posição" ~: True ~=? estaoSobrepostas (1.2, 1.3) (1.7, 1.8),
    "Células diferentes" ~: False ~=? estaoSobrepostas (1.2, 1.3) (2.2, 1.3),
    "Posições distantes" ~: False ~=? estaoSobrepostas (0.0, 0.0) (1.0, 1.0)
    ]

-- | Suite completa de testes
-- Combina todos os grupos de teste numa única bateria
testesTarefa1 :: Test
testesTarefa1 = TestLabel "Testes Tarefa 1" $ test [
    testesBase,
    testesTorres,
    testesPortais,
    testesInimigos,
    testesSobreTerreno,
    testesSobreposicao
    ]