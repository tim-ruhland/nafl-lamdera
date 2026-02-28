module Evergreen.V1.TheGame exposing (..)

import Evergreen.V1.Player
import Evergreen.V1.Plays


type alias TheGamePlayer =
    { id : Evergreen.V1.Player.PlayerId
    , displayName : String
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
    , t1Play : Evergreen.V1.Plays.Play
    , t2Play : Evergreen.V1.Plays.Play
    }


type alias TheGame =
    { players : List TheGamePlayer
    , model : GameModel
    }


type alias GameSummary =
    List TheGamePlayer
