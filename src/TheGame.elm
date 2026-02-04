module TheGame exposing (..)

import Player exposing (PlayerId)


type alias TheGame =
    { players: List TheGamePlayer
    , model: GameModel 
    }

type alias TheGamePlayer =
    { id : PlayerId
    , displayName : String
    }

type alias GameModel =
    { teamk1Score : Int
    , teamk2Score : Int
    }

type alias GameSummary =
    List TheGamePlayer

getPlayers : TheGame -> List PlayerId
getPlayers { players } =
    List.map .id players

create : List PlayerId -> TheGame
create playerList =
    let

        createPlayer : PlayerId -> TheGamePlayer
        createPlayer playerId =
            { id = playerId
            , displayName = "Team" ++ String.fromInt playerId
            }

        players =
            List.map createPlayer playerList

        
    in
    TheGame players (GameModel 0 0)