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
data GameState = Menu | Jogando | Pausa | Vitoria | Derrota
    deriving (Eq, Show)

-- | Contêiner principal do jogo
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
    fps :: Float
}
-- | Estado inicial do jogo
-- Define configuração padrão para:
-- * Estado (menu)
-- * Jogo básico
-- * Interface limpa
initialState :: ImmutableTowers
initialState = ImmutableTowers {
    estado = Menu,
    jogo = jogoInicial,
    selecao = Nothing,
    mousePos = (0, 0),
    errorMessage = Nothing,
    errorTimer = 0,
    fps = 0
}

-- | Configuração inicial do jogo
-- Define:
-- * Base com 100 de vida
-- * Portais iniciais
-- * Mapa padrão
-- * Loja de torres
jogoInicial :: Jogo
jogoInicial = Jogo {
    baseJogo = Base 10000 (11.5, 4.5) 7500,  -- Créditos iniciais 
    portaisJogo = [portalInicial1, portalInicial2],
    torresJogo = [],
    mapaJogo = mapaInicial,
    inimigosJogo = [],
    lojaJogo = lojaInicial
}

-- | Mapa inicial com caminhos de Terra claros
mapaInicial :: Mapa
mapaInicial =
    [ [Relva, Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra],
      [Relva, Relva, Terra, Relva, Relva, Relva, Relva, Relva, Relva, Relva, Relva, Relva],
      [Relva, Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Relva],
      [Relva, Relva, Relva, Relva, Relva, Agua, Agua, Relva, Relva, Terra, Terra, Terra],
      [Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra],
      [Relva, Relva, Relva, Relva, Relva, Agua, Agua, Relva, Relva, Terra, Terra, Terra],
      [Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra],
      [Relva, Relva, Relva, Relva, Relva, Relva, Relva, Relva, Relva, Terra, Terra, Terra],
      [Relva, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Terra, Relva]
    ]

-- | Base posicionada em um tile de Terra
baseInicial :: Base
baseInicial = Base 100 (11.5, 4.5) 100  -- Posição atualizada para estar em Terra

-- | Portais posicionados em tiles de Terra no início dos caminhos
portalInicial1 :: Portal
portalInicial1 = Portal (0.5, 4.5) [onda1, onda2]  -- Atualizado para coincidir com o caminho de Terra

portalInicial2 :: Portal
portalInicial2 = Portal (2.5, 0.5) [onda3, onda4]  -- Atualizado para coincidir com o caminho de Terra

-- Inimigos mais fortes com melhores estatísticas
inimigoBasico :: Inimigo
inimigoBasico = Inimigo (0.5, 4.5) Este 120 1.2 15 15 []  -- Mais HP, mais rápido, mais dano

inimigoForte :: Inimigo
inimigoForte = Inimigo (2.5, 0.5) Sul 180 1.0 20 20 []  -- Muito mais HP, mais dano

inimigoElite :: Inimigo
inimigoElite = Inimigo (0.5, 4.5) Este 250 0.8 25 25 []  -- Unidade tanque

-- Restante do código permanece o mesmo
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
onda1 :: Onda
onda1 = Onda {
    inimigosOnda = [inimigoBasico { posicaoInimigo = (0.5, 4.5) }, 
                    inimigoBasico { posicaoInimigo = (0.5, 4.5) },
                    inimigoBasico { posicaoInimigo = (0.5, 4.5) }],  -- Adicionado inimigo extra
    cicloOnda = 1.5,  -- Reduzido de 2.0
    tempoOnda = 0,
    entradaOnda = 0
}

onda2 :: Onda
onda2 = Onda {
    inimigosOnda = [inimigoForte { posicaoInimigo = (0.5, 4.5) }, 
                    inimigoForte { posicaoInimigo = (0.5, 4.5) },
                    inimigoBasico { posicaoInimigo = (0.5, 4.5) }],
    cicloOnda = 2.0,  -- Reduzido de 3.0
    tempoOnda = 0,
    entradaOnda = 8   -- Segunda onda mais cedo
}

-- Adicionar mais duas ondas para um jogo mais longo
onda3 :: Onda
onda3 = Onda {
    inimigosOnda = [inimigoForte { posicaoInimigo = (2.5, 0.5) }, 
                    inimigoBasico { posicaoInimigo = (2.5, 0.5) }],
    cicloOnda = 2.5,
    tempoOnda = 0,
    entradaOnda = 20
}

onda4 :: Onda
onda4 = Onda {
    inimigosOnda = [inimigoElite { posicaoInimigo = (2.5, 0.5) }, 
                    inimigoElite { posicaoInimigo = (2.5, 0.5) }],
    cicloOnda = 4.0,
    tempoOnda = 0,
    entradaOnda = 30
}