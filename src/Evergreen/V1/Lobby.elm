module Evergreen.V1.Lobby exposing (..)

import Evergreen.V1.Player
import Evergreen.V1.Plays
import Evergreen.V1.TheGame


type alias LobbyId =
    Int


type GameWrapper
    = NotStarted (List Evergreen.V1.Player.PlayerId)
    | InProgress Evergreen.V1.TheGame.TheGame
    | Finished Evergreen.V1.TheGame.GameSummary


type alias Lobby =
    { id : LobbyId
    , host : Evergreen.V1.Player.PlayerId
    , t1play : Evergreen.V1.Plays.Play
    , t2play : Evergreen.V1.Plays.Play
    , joinCode : String
    , gameWrapper : GameWrapper
    }
