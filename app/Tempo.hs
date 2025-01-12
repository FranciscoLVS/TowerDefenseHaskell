{-|
Módulo      : Tempo
Descrição   : Sistema de atualização temporal do jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>
              
Este módulo implementa o sistema de atualização temporal do jogo:
* Atualização do estado do jogo
* Verificação de condições de vitória/derrota
* Gestão de mensagens de erro temporárias
* Controle de estados do jogo
-}
module Tempo where

--import LI12425
import ImmutableTowers
import LI12425
import Tarefa2 (terminouJogo, ganhouJogo)
import Tarefa3 (atualizaJogo)
import Desenhar (getCurrentLevel)

-- | Função principal de atualização temporal
-- Processa:
-- * Atualização do estado do jogo
-- * Verificação de fim de jogo
-- * Atualização de mensagens de erro
-- * Transições de estado
reageTempo :: Tempo -> ImmutableTowers -> ImmutableTowers
reageTempo t it = case estado it of
    Jogando -> 
        let jogoAtual = jogo it
            jogoAtualizado = atualizaJogo t jogoAtual
            currentLevel = getCurrentLevel jogoAtual
            newState = if terminouJogo jogoAtualizado
                      then if ganhouJogo jogoAtualizado
                           then if currentLevel < 3  
                                then Level (currentLevel + 1)
                                else GameComplete
                           else Derrota
                      else Jogando
            newErrorTimer = max 0 (errorTimer it - t)
            newErrorMessage = if newErrorTimer <= 0 then Nothing else errorMessage it
            newNiveisDesbloqueados = if ganhouJogo jogoAtualizado && 
                                       currentLevel + 1 <= 3 &&
                                       not ((currentLevel + 1) `elem` niveisDesbloqueados it)
                                    then (currentLevel + 1) : niveisDesbloqueados it
                                    else niveisDesbloqueados it
        in it { jogo = jogoAtualizado
             , estado = newState
             , errorTimer = newErrorTimer
             , errorMessage = newErrorMessage
             , niveisDesbloqueados = newNiveisDesbloqueados
             }
    _ -> it