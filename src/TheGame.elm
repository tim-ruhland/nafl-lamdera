module TheGame exposing (..)

import Player exposing (PlayerId)
import Plays
    exposing
        ( Defense(..)
        , Play(..)
        )

playsPerQuarter : Int
playsPerQuarter = 15

type alias TheGame =
    { players: List TheGamePlayer
    , model: GameModel 
    }

type alias TheGamePlayer =
    { id : PlayerId
    , displayName : String
    }

type alias GameModel =
    { quarter : Int
    , playsLeft : Int
    , ballOn : Int
    , down : Int
    , firstDownMark : Int
    , possession : Team
    , team1Score : Int
    , team2Score : Int
    , team1TPUsed : Bool
    , team2TPUsed : Bool
    , team1Ints : Int
    , team2Ints : Int
    , textDisplay : String
    , t1mode : GameMode
    , t2mode : GameMode
    , t1Play : Play
    , t2Play : Play
    }

type Team
    = T1
    | T2


type GameMode
    = KickOff
    | Offense
    | Defense
    | AfterTouchdown
    | Off


type alias GameSummary =
    List TheGamePlayer

initialGameModel : GameModel
initialGameModel =  
    { quarter = 1
    , playsLeft = playsPerQuarter
    , ballOn = 40
    , down = 1
    , firstDownMark = 50
    , possession = T1
    , team1Score = 0
    , team2Score = 0
    , team1TPUsed = False
    , team2TPUsed = False
    , team1Ints = 0
    , team2Ints = 0
    , textDisplay = "Welcome to NAFL Field \n Team1 will kick off to start game"
    , t1mode = KickOff
    , t2mode = Off
    , t1Play = None
    , t2Play = None
    }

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
    TheGame players initialGameModel

removePlayer : PlayerId -> TheGame -> TheGame
removePlayer playerId theGame =
    let
        newPlayers =
            List.filter (.id >> (/=) playerId) theGame.players

    in
    TheGame newPlayers initialGameModel