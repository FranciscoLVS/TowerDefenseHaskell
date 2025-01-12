{-|
Módulo      : Tarefa2Spec
Descrição   : Testes para as funções auxiliares do jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>
Este módulo contém a suite de testes para as funções auxiliares do jogo (Tarefa2).
Testa os seguintes componentes:
* Cálculos de alcance e distância
* Interações entre torres e inimigos
* Gestão de projéteis e sinergias
* Sistema de portais e ondas
* Condições de fim de jogo
-}

module Tarefa2Spec (testesTarefa2) where

import Test.HUnit
import LI12425
import Tarefa2
--import Auxiliar

-- | Função auxiliar para comparar portais
-- Verifica posição e quantidade de ondas/inimigos
comparaPortal :: (Portal, [Inimigo]) -> (Portal, [Inimigo]) -> Bool
comparaPortal (p1, is1) (p2, is2) =
    posicaoPortal p1 == posicaoPortal p2 &&
    length (ondasPortal p1) == length (ondasPortal p2) &&
    length is1 == length is2

-- | Função auxiliar para comparar inimigos
-- Verifica posição e estatísticas vitais
comparaInimigos :: [Inimigo] -> [Inimigo] -> Bool
comparaInimigos [] [] = True
comparaInimigos (i1:is1) (i2:is2) = 
    posicaoInimigo i1 == posicaoInimigo i2 &&
    vidaInimigo i1 == vidaInimigo i2 &&
    velocidadeInimigo i1 == velocidadeInimigo i2 &&
    comparaInimigos is1 is2
comparaInimigos _ _ = False

-- | Função auxiliar para comparar projéteis
-- Verifica tipo e duração dos efeitos
comparaProjeteis :: [Projetil] -> [Projetil] -> Bool
comparaProjeteis [] [] = True
comparaProjeteis (p1:ps1) (p2:ps2) =
    tipoProjetil p1 == tipoProjetil p2 &&
    duracaoProjetil p1 == duracaoProjetil p2 &&
    comparaProjeteis ps1 ps2
comparaProjeteis _ _ = False

-- | Dados de teste padrão
projTest :: Projetil  -- Projétil de fogo com duração finita
projTest = Projetil Fogo (Finita 1)

torreTest :: Torre    -- Torre básica com alcance 2
torreTest = Torre (0, 0) 10 2 1 1 0 projTest  

inimigoTest :: Inimigo -- Inimigo básico com 100 de vida
inimigoTest = Inimigo (1, 1) Norte 100 1 10 10 []

-- | Testes para cálculo de alcance
-- Verifica:
-- * Deteção de inimigos dentro do alcance
-- * Exclusão de inimigos fora do alcance
-- * Processamento de múltiplos inimigos
testesAlcance :: Test
testesAlcance = TestLabel "Testes inimigosNoAlcance" $ test [
    "Inimigo dentro do alcance" ~: True ~=? comparaInimigos [inimigoTest] (inimigosNoAlcance torreTest [inimigoTest]),
    "Inimigo fora do alcance" ~: True ~=? comparaInimigos [] (inimigosNoAlcance (Torre (0,0) 10 1 1 1 0 projTest) [Inimigo (2,2) Norte 100 1 10 10 []]),
    "Múltiplos inimigos" ~: 2 ~=? length (inimigosNoAlcance torreTest [inimigoTest, inimigoTest])
    ]

-- | Testes para impacto em inimigos
-- Verifica:
-- * Aplicação de dano
-- * Gestão de ondas vazias
testesAtingeInimigo :: Test
testesAtingeInimigo = TestLabel "Testes atingeInimigo" $ test [
    "Dano básico" ~: 90 ~=? vidaInimigo (atingeInimigo torreTest inimigoTest),
    "Onda vazia" ~: True ~=? verificaOndaVazia ondaVazia
    ]
  where
    ondaVazia = Onda [] 1 0 0

-- | Função para verificar se a onda está vazia
verificaOndaVazia :: Onda -> Bool
verificaOndaVazia onda = null (inimigosOnda onda)

-- | Testes para ativação de inimigos
-- Verifica:
-- * Comportamento com portal vazio
-- * Preservação de inimigos existentes
testesAtivaInimigo :: Test
testesAtivaInimigo = TestLabel "Testes ativaInimigo" $ test [
    "Portal vazio" ~: True ~=? comparaPortal (portalVazio, []) (ativaInimigo portalVazio []),
    "Mantém inimigos existentes" ~: 2 ~=? length (snd $ ativaInimigo portalUmInimigo [inimigoTest])
    ]
  where
    portalVazio = Portal (0,0) []
    portalUmInimigo = Portal (0,0) [Onda [inimigoTest] 1 0 0]

-- | Testes para condições de fim de jogo
-- Verifica:
-- * Jogo em andamento
-- * Condições de vitória
-- * Condições de derrota
testesJogoTerminou :: Test
testesJogoTerminou = TestLabel "Testes terminouJogo" $ test [
    "Jogo em andamento" ~: False ~=? terminouJogo jogoNormal,
    "Vitória" ~: True ~=? terminouJogo jogoVitoria,
    "Derrota" ~: True ~=? terminouJogo jogoDerrota
    ]
  where
    baseNormal = Base 100 (0,0) 100
    baseZeroVida = Base 0 (0,0) 100
    jogoNormal = Jogo baseNormal [] [] [[Terra]] [inimigoTest] []
    jogoVitoria = Jogo baseNormal [] [] [[Terra]] [] []
    jogoDerrota = Jogo baseZeroVida [] [] [[Terra]] [] []

-- | Testes para gestão de projéteis
-- Verifica:
-- * Comparação de projéteis iguais
-- * Diferenciação de projéteis distintos
testesProjeteis :: Test
testesProjeteis = TestLabel "Testes comparaProjeteis" $ test [
    "Projéteis iguais" ~: True ~=? comparaProjeteis [projTest] [projTest],
    "Projéteis diferentes" ~: False ~=? comparaProjeteis [projTest] [Projetil Gelo (Finita 1)]
    ]

-- | Testes específicos para torre de gelo
-- Verifica:
-- * Tipo correto de projétil
-- * Duração do efeito
testesTorreGelo :: Test
testesTorreGelo = TestLabel "Testes torreGelo" $ test [
    "Torre Gelo tem tipo projetil Gelo" ~: Gelo ~=? tipoProjetil (projetilTorre torreGelo),
    "Torre Gelo tem duração finita" ~: Finita 1 ~=? duracaoProjetil (projetilTorre torreGelo)
    ]
  where
    torreGelo = Torre (0, 0) 10 2 1 1 0 (Projetil Gelo (Finita 1))

-- | Suite completa de testes
-- Combina todos os grupos de teste numa única bateria
testesTarefa2 :: Test
testesTarefa2 = TestLabel "Testes Tarefa 2" $ test [
    testesAlcance,
    testesAtingeInimigo,
    testesAtivaInimigo,
    testesJogoTerminou,
    testesProjeteis,
    testesTorreGelo
    ]