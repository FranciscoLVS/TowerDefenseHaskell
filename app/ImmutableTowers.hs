{-|
Módulo      : ImmutableTowers
Descrição   : Estado global e configuração do jogo
Copyright   : Francisco Luís Veloso Soares <a106882@alunos.uminho.pt>
              Gonçalo Gomes Gonçalves <a108313@alunos.uminho.pt>
              
Este módulo define o estado global e configurações do jogo:
* Estados possíveis do jogo
* Configuração inicial
* Definição de inimigos
* Configuração de torres
* Definição de ondas

Principais componentes:
1. Estado global (ImmutableTowers)
2. Configurações iniciais
3. Definições de entidades
4. Sistema de ondas
-}
module ImmutableTowers where
import LI12425

-- | Estados possíveis do jogo
data GameState = Menu | Jogando | Pausa | Vitoria | Derrota | Level Int | GameComplete
    deriving (Eq, Show)

-- | Struct principal do jogo
-- Mantém todo o estado global:
-- * Estado atual (menu, jogando, etc)
-- * Estado do jogo (base, torres, etc)
-- * Interface (seleção, mouse, mensagens)
data ImmutableTowers = ImmutableTowers {
    estado :: GameState,
    jogo :: Jogo,
    selecao :: Maybe (Creditos, Torre),
    mousePos :: (Float, Float),
    errorMessage :: Maybe String,
    errorTimer :: Float,
    fps :: Float,
    niveisDesbloqueados :: [Int] 
}  

-- | Estado inicial do jogo
-- Define configuração padrão para:
-- * Estado (menu)
-- * Jogo básico
-- * Interface limpa
initialState :: ImmutableTowers
initialState = ImmutableTowers {
    estado = Menu,
    jogo = jogoInicial3,
    selecao = Nothing,
    mousePos = (0, 0),
    errorMessage = Nothing,
    errorTimer = 0,
    fps = 0,
    niveisDesbloqueados = [1]
}

-- | Configuração inicial do jogo
-- Define:
-- * Base com 100 de vida
-- * Portais iniciais
-- * Mapa padrão
-- * Loja de torres
jogoInicial1 :: Jogo
jogoInicial1 = Jogo {
    baseJogo = Base 100 (10.5, 4.5) 7500, 
    portaisJogo = [portalInicial1_1, portalInicial1_2],
    torresJogo = [],
    mapaJogo = mapaInicial1,
    inimigosJogo = [],
    lojaJogo = lojaInicial
}


jogoInicial2 :: Jogo
jogoInicial2 = Jogo {
    baseJogo = Base 10000 (12.5, 5.5) 7500,
    portaisJogo = [portalInicial2_1, portalInicial2_2],
    torresJogo = [],
    mapaJogo = mapaInicial2,
    inimigosJogo = [],
    lojaJogo = lojaInicial
}

jogoInicial3 :: Jogo
jogoInicial3 = Jogo {
    baseJogo = Base 10000 (14.5, 5.5) 7500, 
    portaisJogo = [portalInicial3, portalInicial4, portalInicial5],
    torresJogo = [],
    mapaJogo = mapaInicial3,
    inimigosJogo = [],
    lojaJogo = lojaInicial
}

-- | Mapa inicial com caminhos de Terra claros
mapaInicial1:: Mapa
mapaInicial1 =
    [ [Relva, Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Relva],
      [Relva, Relva, Terra, Relva, Relva, Relva, Relva, Relva, Relva, Relva, Terra, Relva],
      [Relva, Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Relva],
      [Relva, Relva, Terra, Relva, Relva, Agua, Agua, Relva, Relva, Terra, Terra, Terra],
      [Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra],
      [Relva, Terra, Relva, Relva, Relva, Agua, Agua, Relva, Relva, Terra, Terra, Terra],
      [Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra],
      [Relva, Terra, Relva, Relva, Relva, Relva, Relva, Relva, Relva, Terra, Terra, Terra],
      [Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Relva]
    ]

-- | Mapa um pouco mais complexo que o mapa inicial
mapaInicial2 :: Mapa
mapaInicial2 =
    [ [Relva, Relva, Terra, Terra, Terra, Terra, Terra, Agua, Terra, Terra, Terra, Terra, Relva, Relva],
      [Terra, Terra, Terra, Relva, Relva, Relva, Terra, Agua, Terra, Relva, Relva, Terra, Terra, Terra],
      [Relva, Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Relva, Relva],
      [Relva, Relva, Relva, Relva, Relva, Agua, Agua, Relva, Relva, Terra, Terra, Terra, Terra, Terra],
      [Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Relva, Relva, Relva, Terra],
      [Relva, Relva, Relva, Relva, Terra, Agua, Agua, Terra, Relva, Terra, Terra, Terra, Terra, Terra],
      [Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Relva, Relva, Relva],
      [Relva, Relva, Terra, Terra, Terra, Relva, Relva, Relva, Relva, Terra, Terra, Terra, Terra, Terra],
      [Terra, Terra, Terra, Relva, Terra, Terra, Terra, Terra, Terra, Terra, Relva, Relva, Relva, Terra],
      [Relva, Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra]
    ]

-- | Último mapa mais complexo e com caminhos de terra 
mapaInicial3 :: Mapa
mapaInicial3 =
    [ [Relva, Relva, Terra, Relva, Relva, Terra, Relva, Agua, Agua, Relva, Terra, Relva, Relva, Relva, Relva, Relva],
      [Terra, Terra, Terra, Relva, Relva, Terra, Relva, Agua, Agua, Relva, Terra, Terra, Terra, Terra, Terra, Terra],
      [Relva, Relva, Terra, Relva, Relva, Terra, Relva, Terra, Terra, Relva, Relva, Relva, Relva, Relva, Relva, Terra],
      [Relva, Agua, Terra, Terra, Terra, Terra, Relva, Terra, Relva, Relva, Terra, Terra, Terra, Terra, Terra, Terra],
      [Relva, Agua, Relva, Relva, Relva, Terra, Relva, Terra, Relva, Relva, Terra, Relva, Relva, Relva, Relva, Relva],
      [Terra, Terra, Terra, Terra, Terra, Terra, Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra],
      [Relva, Agua, Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva, Relva],
      [Relva, Agua, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra],
      [Relva, Agua, Terra, Relva, Relva, Relva, Relva, Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva, Relva],
      [Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra],
      [Relva, Relva, Relva, Relva, Relva, Relva, Relva, Relva, Relva, Relva, Terra, Relva, Relva, Relva, Relva, Relva],
      [Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Relva, Relva, Relva, Relva, Relva]
    ]

-- | Portais posicionados em tiles de Terra no início dos caminhos
-- Mapa 1
portalInicial1_1 :: Portal
portalInicial1_1 = Portal (2.5, 0.5) [ondaMap1_1, ondaMap1_2]

portalInicial1_2 :: Portal
portalInicial1_2 = Portal (1.5, 4.5) [ondaMap1_1, ondaMap1_2]


-- Mapa 2
portalInicial2_1 :: Portal
portalInicial2_1 = Portal (2.5, 0.5) [ondaMap2_1, ondaMap2_2, ondaMap2_3]

portalInicial2_2 :: Portal
portalInicial2_2 = Portal (1.5, 8.5) [ondaMap2_1, ondaMap2_2, ondaMap2_3]

-- Mapa 3
portalInicial3 :: Portal
portalInicial3 = Portal (0.5, 11.5) [ondaMap3_1, ondaMap3_2, ondaMap3_3, ondaMap3_4]

portalInicial4 :: Portal
portalInicial4 = Portal (0.5, 1.5) [ondaMap3_1, ondaMap3_2, ondaMap3_3, ondaMap3_4]

portalInicial5 :: Portal
portalInicial5 = Portal (0.5, 5.5) [ondaMap3_1, ondaMap3_2, ondaMap3_3, ondaMap3_4]

-- | Inimigos padrão, com vida e velocidade diferentes,inimigo Rapido, Tanque e Elite
inimigoPadrao :: Inimigo
inimigoPadrao = Inimigo {
    vidaInimigo = 100,
    posicaoInimigo = (0.5, 11.5),
    velocidadeInimigo = 1.0,
    direcaoInimigo = Este,
    ataqueInimigo = 10.0,
    butimInimigo = 25,
    projeteisInimigo = []
}

inimigoRapido :: Inimigo
inimigoRapido = inimigoPadrao {
    vidaInimigo = 75,
    velocidadeInimigo = 1.5,
    ataqueInimigo = 8.0,
    butimInimigo = 35
}

inimigoTanque :: Inimigo
inimigoTanque = inimigoPadrao {
    vidaInimigo = 200,
    velocidadeInimigo = 0.7,
    ataqueInimigo = 15.0,
    butimInimigo = 50
}

inimigoElite :: Inimigo
inimigoElite = inimigoPadrao {
    vidaInimigo = 150,
    velocidadeInimigo = 1.2,
    ataqueInimigo = 20.0,
    butimInimigo = 75
}
    
lojaInicial :: Loja
lojaInicial = 
    [ (50, torreFogo)
    , (75, torreGelo)
    , (60, torreResina)
    ]

-- | Torres disponíveis
-- Cada torre tem características únicas:
-- * Fogo: Alto dano, médio alcance
-- * Gelo: Baixo dano, efeito de congelamento
-- * Resina: Médio dano, reduz velocidade
torreFogo :: Torre
torreFogo = Torre 
    { posicaoTorre = (0, 0)
    , danoTorre = 20
    , alcanceTorre = 3
    , rajadaTorre = 1
    , cicloTorre = 2
    , tempoTorre = 0
    , projetilTorre = Projetil Fogo (Finita 5)
    }

torreGelo :: Torre
torreGelo = Torre 
    { posicaoTorre = (0, 0)
    , danoTorre = 10
    , alcanceTorre = 2
    , rajadaTorre = 2
    , cicloTorre = 3
    , tempoTorre = 0
    , projetilTorre = Projetil Gelo (Finita 3)
    }

torreResina :: Torre
torreResina = Torre 
    { posicaoTorre = (0, 0)
    , danoTorre = 15
    , alcanceTorre = 2.5
    , rajadaTorre = 1
    , cicloTorre = 2
    , tempoTorre = 0
    , projetilTorre = Projetil Resina (Finita 4)
    }


-- | Ondas de inimigos
-- Progressão de dificuldade:
-- * Onda 1: Inimigos básicos
-- * Onda 2: Inimigos fortes
-- * Onda 3: Mistura de inimigos
-- * Onda 4: Inimigos de elite

-- Ondas mais rápidas com mais inimigos
ondaMap1_1 :: Onda
ondaMap1_1 = Onda {
    inimigosOnda = replicate 3 inimigoPadrao { posicaoInimigo = (2.5, 0.5) } ++
                   replicate 2 inimigoPadrao { posicaoInimigo = (1.5, 4.5) },
    cicloOnda = 2.0,
    tempoOnda = 0,
    entradaOnda = 0
}

ondaMap1_2 :: Onda
ondaMap1_2 = Onda {
    inimigosOnda = [inimigoRapido { posicaoInimigo = (2.5, 0.5) },
                    inimigoTanque { posicaoInimigo = (1.5, 4.5) }],
    cicloOnda = 3.0,
    tempoOnda = 0,
    entradaOnda = 15
}


ondaMap2_1 :: Onda
ondaMap2_1 = Onda {
    inimigosOnda = replicate 3 inimigoPadrao { posicaoInimigo = (2.5, 0.5) } ++
                   replicate 3 inimigoPadrao { posicaoInimigo = (1.5, 8.5) },
    cicloOnda = 2.0,
    tempoOnda = 0,
    entradaOnda = 0
}

ondaMap2_2 :: Onda
ondaMap2_2 = Onda {
    inimigosOnda = replicate 2 inimigoRapido { posicaoInimigo = (2.5, 0.5) } ++
                   replicate 2 inimigoRapido { posicaoInimigo = (1.5, 8.5) },
    cicloOnda = 2.5,
    tempoOnda = 0,
    entradaOnda = 15
}

ondaMap2_3 :: Onda
ondaMap2_3 = Onda {
    inimigosOnda = [inimigoTanque { posicaoInimigo = (2.5, 0.5) },
                    inimigoElite { posicaoInimigo = (1.5, 8.5) }],
    cicloOnda = 3.0,
    tempoOnda = 0,
    entradaOnda = 30
}

ondaMap3_1 :: Onda
ondaMap3_1 = Onda {
    inimigosOnda = replicate 3 inimigoPadrao { posicaoInimigo = (0.5, 11.5) } ++
                   replicate 3 inimigoPadrao { posicaoInimigo = (0.5, 1.5) } ++
                   replicate 2 inimigoPadrao { posicaoInimigo = (0.5, 5.5) },
    cicloOnda = 2.0,
    tempoOnda = 0,
    entradaOnda = 0
}

ondaMap3_2 :: Onda
ondaMap3_2 = Onda {
    inimigosOnda = replicate 2 inimigoRapido { posicaoInimigo = (0.5, 11.5) } ++
                   replicate 2 inimigoRapido { posicaoInimigo = (0.5, 1.5) } ++
                   replicate 2 inimigoRapido { posicaoInimigo = (0.5, 5.5) },
    cicloOnda = 2.5,
    tempoOnda = 0,
    entradaOnda = 35 
}

ondaMap3_3 :: Onda
ondaMap3_3 = Onda {
    inimigosOnda = replicate 2 inimigoTanque { posicaoInimigo = (0.5, 11.5) } ++
                   replicate 1 inimigoTanque { posicaoInimigo = (0.5, 1.5) } ++
                   replicate 1 inimigoTanque { posicaoInimigo = (0.5, 5.5) },
    cicloOnda = 3.0,
    tempoOnda = 0,
    entradaOnda = 65  
}

ondaMap3_4 :: Onda
ondaMap3_4 = Onda {
    inimigosOnda = [inimigoElite { posicaoInimigo = (0.5, 11.5) },
                    inimigoElite { posicaoInimigo = (0.5, 1.5) },
                    inimigoElite { posicaoInimigo = (0.5, 5.5) }],
    cicloOnda = 4.0,
    tempoOnda = 0,
    entradaOnda = 90  
}

-- | Seleciona o jogo baseado no nível
getJogoByLevel :: Int -> Jogo
getJogoByLevel 1 = jogoInicial1
getJogoByLevel 2 = jogoInicial2
getJogoByLevel 3 = jogoInicial3
getJogoByLevel _ = jogoInicial1