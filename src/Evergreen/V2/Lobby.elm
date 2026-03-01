module Evergreen.V2.Lobby exposing (..)

import Evergreen.V2.Player
import Evergreen.V2.Plays
import Evergreen.V2.TheGame


type alias LobbyId =
    Int


type GameWrapper
    = NotStarted (List Evergreen.V2.Player.PlayerId)
    | InProgress Evergreen.V2.TheGame.TheGame
    | Finished Evergreen.V2.TheGame.GameSummary


type alias Lobby =
    { id : LobbyId
    , host : Evergreen.V2.Player.PlayerId
    , t1play : Evergreen.V2.Plays.Play
    , t2play : Evergreen.V2.Plays.Play
    , joinCode : String
    , gameWrapper : GameWrapper
    }
