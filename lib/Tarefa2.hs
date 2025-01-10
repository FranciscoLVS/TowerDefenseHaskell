{-|
Módulo      : Tarefa2
Descrição   : Auxiliares do Jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>

Este módulo implementa funções auxiliares fundamentais para o jogo, incluindo:
* Cálculos de distância e alcance
* Gestão de projéteis e seus efeitos
* Interação entre torres e inimigos
* Sistema de ondas de inimigos
* Condições de vitória/derrota

Principais funcionalidades:
1. Sistema de combate (torres e inimigos)
2. Gestão de projéteis e sinergias
3. Controlo de portais e ondas
4. Verificação do estado do jogo
-}
module Tarefa2 where

import LI12425

-- | Calcula a distância entre duas posições
-- Exemplo:
-- >>> distancia (0,0) (3,4)
-- 5.0
distancia :: Posicao -> Posicao -> Float
distancia (x1, y1) (x2, y2) = sqrt ((x2 - x1) ** 2 + (y2 - y1) ** 2)

-- | Filtra os inimigos que estão dentro do alcance de uma torre
-- Utiliza a função distancia para verificar se cada inimigo está
-- dentro do raio de alcance da torre
inimigosNoAlcance :: Torre -> [Inimigo] -> [Inimigo]
inimigosNoAlcance torre = filter inimigoDentroAlcance
  where
    inimigoDentroAlcance inimigo = 
        distancia (posicaoTorre torre) (posicaoInimigo inimigo) <= alcanceTorre torre

-- | Combina as durações de dois projéteis
-- Regras:
-- * Infinita + qualquer = Infinita
-- * Finita + Finita = soma das durações
somaDuracoes :: Duracao -> Duracao -> Duracao
somaDuracoes (Finita t1) (Finita t2) = Finita (t1 + t2)
somaDuracoes Infinita _ = Infinita
somaDuracoes _ Infinita = Infinita

-- | Duplica a duração de um projétil
-- Utilizado principalmente para o efeito de sinergia Fogo + Resina
dobraDuracao :: Duracao -> Duracao
dobraDuracao (Finita t) = Finita (2 * t)
dobraDuracao Infinita = Infinita

-- | Processa o impacto de uma torre num inimigo
-- Efeitos:
-- 1. Reduz a vida do inimigo pelo dano da torre
-- 2. Atualiza os projéteis ativos considerando sinergias
atingeInimigo :: Torre -> Inimigo -> Inimigo
atingeInimigo torre inimigo = inimigo {
    vidaInimigo = vidaInimigo inimigo - danoTorre torre,
    projeteisInimigo = atualizaProjeteisInimigo (projetilTorre torre) (projeteisInimigo inimigo)
}

-- | Atualiza projéteis ativos num inimigo aplicando regras de sinergia
-- Sinergias:
-- * Fogo + Gelo = Cancelam-se
-- * Fogo + Resina = Dobra duração do Fogo
-- * Projéteis iguais = Somam durações
atualizaProjeteisInimigo :: Projetil -> [Projetil] -> [Projetil]
atualizaProjeteisInimigo novoProj [] = [novoProj]
atualizaProjeteisInimigo novoProj projs
    | tipoProjetil novoProj == Fogo && any ((== Gelo) . tipoProjetil) projs =
        filter (\p -> tipoProjetil p /= Fogo && tipoProjetil p /= Gelo) projs
    | tipoProjetil novoProj == Gelo && any ((== Fogo) . tipoProjetil) projs =
        filter (\p -> tipoProjetil p /= Fogo && tipoProjetil p /= Gelo) projs
    | tipoProjetil novoProj == Fogo && any ((== Resina) . tipoProjetil) projs =
        let novoFogo = Projetil Fogo (dobraDuracao (duracaoProjetil novoProj))
        in novoFogo : filter (\p -> tipoProjetil p /= Resina && tipoProjetil p /= Fogo) projs
    | otherwise = combinarProjeteisIguais (novoProj : projs)

-- | Combina projéteis do mesmo tipo somando suas durações
-- Agrupa projéteis consecutivos do mesmo tipo e soma suas durações
combinarProjeteisIguais :: [Projetil] -> [Projetil]
combinarProjeteisIguais [] = []
combinarProjeteisIguais (p:ps) = 
    let (iguais, diferentes) = span (\x -> tipoProjetil x == tipoProjetil p) ps
        duracaoCombinada = foldr (\proj acc -> somaDuracoes (duracaoProjetil proj) acc) 
                                (duracaoProjetil p) 
                                iguais
    in Projetil (tipoProjetil p) duracaoCombinada : combinarProjeteisIguais diferentes

-- | Ativa o próximo inimigo disponível num portal
-- Retorna:
-- * Portal atualizado (sem o inimigo ativado)
-- * Lista de inimigos atualizada (com o novo inimigo)
ativaInimigo :: Portal -> [Inimigo] -> (Portal, [Inimigo])
ativaInimigo portal inimigos =
    case ondasPortal portal of
        [] -> (portal, inimigos)
        (onda:restantes) ->
            case inimigosOnda onda of
                [] -> (portal { ondasPortal = restantes }, inimigos)
                (i:is) -> (
                    portal { ondasPortal = onda { inimigosOnda = is } : restantes },
                    i : inimigos
                    )

-- | Verifica se o jogo terminou (vitória ou derrota)
-- Um jogo termina quando:
-- * O jogador ganhou (sem inimigos + base viva)
-- * O jogador perdeu (base destruída)
terminouJogo :: Jogo -> Bool
terminouJogo jogo = ganhouJogo jogo || perdeuJogo jogo

-- | Verifica condições de vitória
-- O jogador ganha quando:
-- 1. Não há inimigos ativos
-- 2. Não há inimigos por spawnar
-- 3. A base ainda tem vida
ganhouJogo :: Jogo -> Bool
ganhouJogo jogo = 
    null (inimigosJogo jogo) && 
    all (null . concatMap inimigosOnda . ondasPortal) (portaisJogo jogo) &&
    vidaBase (baseJogo jogo) > 0

-- | Verifica condição de derrota
-- O jogador perde quando:
-- * A vida da base chega a 0 ou menos
perdeuJogo :: Jogo -> Bool
perdeuJogo jogo = vidaBase (baseJogo jogo) <= 0