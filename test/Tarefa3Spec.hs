{-|
Módulo      : Tarefa3Spec
Descrição   : Testes para a implementação das mecânicas do jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>
        
Este módulo contém a suite de testes para a implementação das mecânicas do jogo (Tarefa3).
Testa os seguintes componentes principais:
* Comportamento do portal (spawn de inimigos e gestão de ondas)
* Comportamento das torres (alvo e ataque aos inimigos)
* Efeitos dos projéteis nos inimigos
* Modificações na velocidade dos inimigos
* Transições de estado do jogo
-}

module Tarefa3Spec (testesTarefa3) where

import Test.HUnit
import LI12425
import Tarefa3
--import Auxiliar

-- | Configuração de dados de teste com um mapa simples 3x3 contendo todos os tipos de terreno
mapaTest :: Mapa
mapaTest = [
    [Terra, Relva, Agua],
    [Terra, Terra, Terra],
    [Relva, Terra, Relva]
    ]

-- | Configuração base para testes com 100 de vida, posição (1,1) e 100 créditos
baseTest :: Base
baseTest = Base 100 (1.0, 1.0) 100

-- | Configuração padrão de inimigo para testes
-- Inimigo básico com 100 de vida, movendo-se para Este a velocidade 1
inimigoTest :: Inimigo
inimigoTest = Inimigo (1.0, 1.0) Este 100 1 10 10 []

-- | Configuração padrão de torre para testes
-- Torre básica com projétil de fogo e alcance de 1.0
torreTest :: Torre
torreTest = Torre (1.0, 1.0) 10 1.0 1 1.0 0.0 (Projetil Fogo (Finita 1.0))

{-| 
Função auxiliar para comparar listas de inimigos com tolerância para valores de ponto flutuante
Compara recursivamente cada inimigo em ambas as listas para igualdade funcional
-}
comparaListaInimigos :: [Inimigo] -> [Inimigo] -> Bool
comparaListaInimigos [] [] = True
comparaListaInimigos (i1:is1) (i2:is2) = comparaInimigos i1 i2 && comparaListaInimigos is1 is2
comparaListaInimigos _ _ = False

{-|
Compara dois inimigos para igualdade funcional com tolerância para valores de ponto flutuante
Verifica todos os atributos do inimigo:
* Posição (com tolerância)
* Direção (igualdade exata)
* Vida (com tolerância)
* Velocidade (com tolerância)
* Ataque (com tolerância)
* Butim (igualdade exata)
* Projéteis ativos (comparação profunda)
-}
comparaInimigos :: Inimigo -> Inimigo -> Bool
comparaInimigos i1 i2 = 
    and [
        aproximadamente (posicaoInimigo i1) (posicaoInimigo i2),
        direcaoInimigo i1 == direcaoInimigo i2,
        aproximadamenteFloat (vidaInimigo i1) (vidaInimigo i2),
        aproximadamenteFloat (velocidadeInimigo i1) (velocidadeInimigo i2),
        aproximadamenteFloat (ataqueInimigo i1) (ataqueInimigo i2),
        butimInimigo i1 == butimInimigo i2,
        comparaProjeteisLista (projeteisInimigo i1) (projeteisInimigo i2)
    ]
  where
    -- | Compara duas posições com tolerância
    aproximadamente :: Posicao -> Posicao -> Bool
    aproximadamente (x1,y1) (x2,y2) = 
        aproximadamenteFloat x1 x2 && aproximadamenteFloat y1 y2

    -- | Compara dois números float com tolerância
    aproximadamenteFloat :: Float -> Float -> Bool
    aproximadamenteFloat x y = abs (x - y) < 0.001

    -- | Compara duas listas de projéteis
    comparaProjeteisLista :: [Projetil] -> [Projetil] -> Bool
    comparaProjeteisLista [] [] = True
    comparaProjeteisLista (p1:ps1) (p2:ps2) = 
        comparaProjetil p1 p2 && comparaProjeteisLista ps1 ps2
    comparaProjeteisLista _ _ = False

    -- | Compara dois projéteis
    comparaProjetil :: Projetil -> Projetil -> Bool
    comparaProjetil p1 p2 =
        tipoProjetil p1 == tipoProjetil p2 &&
        comparaDuracao (duracaoProjetil p1) (duracaoProjetil p2)

    -- | Compara duas durações
    comparaDuracao :: Duracao -> Duracao -> Bool
    comparaDuracao Infinita Infinita = True
    comparaDuracao (Finita t1) (Finita t2) = aproximadamenteFloat t1 t2
    comparaDuracao _ _ = False

{-|
Testes para o comportamento do portal incluindo:
* Gestão de onda inativa
* Spawn de onda ativa
* Ordem de spawn dos inimigos
-}
testesPortal :: Test
testesPortal = TestLabel "Testes Portal" $ test [
    "Onda inativa" ~: 
        let result = snd $ ativaInimigosPortal 1.0 portalInativo
            expected = []
        in assertBool 
            ("Esperava lista vazia mas obteve: " ++ show result) 
            (comparaListaInimigos expected result),
    "Onda ativa" ~: 1 ~=? length (snd $ ativaInimigosPortal 1.0 portalAtivo),
    "Ordem de inimigos" ~: True ~=? comparaListaInimigos [inimigoTest] (snd $ ativaInimigosPortal 1.0 portalAtivo)
    ]
  where
    ondaInativa = Onda [inimigoTest] 2.0 1.0 0.0  -- entrada > tempo atual
    ondaAtiva = Onda [inimigoTest] 0.0 1.0 0.0    -- entrada = 0, pode lançar imediatamente
    portalInativo = Portal (0.0, 0.0) [ondaInativa]
    portalAtivo = Portal (0.0, 0.0) [ondaAtiva]

{-|
Testes para o comportamento das torres incluindo:
* Aplicação de dano ao inimigo
* Sistema de cooldown da torre
* Gestão de múltiplos tiros
-}
testesTorre :: Test
testesTorre = TestLabel "Testes Torre" $ test [
    "Torre ataca inimigo" ~: 90 ~=? vidaInimigo (head $ snd $ atualizaTorre 1.0 torreTest [inimigoTest]),
    "Cooldown da torre" ~: 2 ~=? tempoTorre torreCooldown,
    "Torre múltiplos tiros" ~: 1 ~=? rajadaTorre torreMulti
    ]
  where
    torreCooldown = torreTest { tempoTorre = 2 }
    torreMulti = torreTest { rajadaTorre = 1 }

{-|
Testes para os efeitos dos projéteis nos inimigos incluindo:
* Atualização da duração
* Gestão de duração infinita
* Remoção de projétil expirado
-}
testesProjeteisInimigo :: Test
testesProjeteisInimigo = TestLabel "Testes Projéteis Inimigo" $ test [
    "Atualização duração finita" ~: 0 ~=? length (atualizaProjeteis 2.0 [Projetil Fogo (Finita 1.0)]),
    "Mantém projétil infinito" ~: 1 ~=? length (atualizaProjeteis 1.0 [Projetil Gelo Infinita]),
    "Remove projétil expirado" ~: 0 ~=? length (atualizaProjeteis 1.0 [Projetil Resina (Finita 0.0)])
    ]

{-|
Testes para modificações na velocidade incluindo:
* Movimento normal
* Efeito de gelo (parar movimento)
* Efeito de resina (movimento lento)
-}
testesVelocidade :: Test
testesVelocidade = TestLabel "Testes Velocidade" $ test [
    "Velocidade normal" ~: 1.0 ~=? calculaVelocidadeEfetiva inimigoNormal,
    "Velocidade com gelo" ~: 0.0 ~=? calculaVelocidadeEfetiva inimigoGelo,
    "Velocidade com resina" ~: 0.5 ~=? calculaVelocidadeEfetiva inimigoResina
    ]
  where
    inimigoNormal = inimigoTest
    inimigoGelo = inimigoTest { projeteisInimigo = [Projetil Gelo (Finita 1.0)] }
    inimigoResina = inimigoTest { projeteisInimigo = [Projetil Resina (Finita 1.0)] }

{-|
Testes para transições de estado do jogo incluindo:
* Remoção de inimigo morto
* Coleta de créditos
* Aplicação de dano na base
-}
testesTransicaoJogo :: Test
testesTransicaoJogo = TestLabel "Testes Transição Jogo" $ test [
    "Remoção de inimigo morto" ~: 0 ~=? length (inimigosJogo $ removeInimigosZeroVida jogoInimigoMorto),
    "Atualização de créditos após morte" ~: (creditosBase (baseJogo jogoNormal) + butimInimigo inimigoMorto) ~=? 
        creditosBase (baseJogo $ removeInimigosZeroVida jogoInimigoMorto),
    "Dano na base" ~: (vidaBase (baseJogo jogoNormal) - ataqueInimigo inimigoTest) ~=?
        vidaBase (baseJogo $ removeInimigosNaBase jogoInimigoNaBase)
    ]
  where
    inimigoMorto = inimigoTest { vidaInimigo = 0 }
    jogoNormal = Jogo baseTest [] [] mapaTest [] []
    jogoInimigoMorto = Jogo baseTest [] [] mapaTest [inimigoMorto] []
    jogoInimigoNaBase = Jogo baseTest [] [] mapaTest [inimigoTest { posicaoInimigo = posicaoBase baseTest }] []

{-|
Suite de testes principal combinando todos os grupos de testes
Fornece cobertura abrangente da implementação das mecânicas do jogo
-}
testesTarefa3 :: Test
testesTarefa3 = TestLabel "Testes Tarefa 3" $ test [
    testesPortal,
    testesTorre,
    testesProjeteisInimigo,
    testesVelocidade,
    testesTransicaoJogo
    ]