module Evergreen.V1.Sessions exposing (..)

import Dict
import Evergreen.V1.Lobby
import Evergreen.V1.Player
import Lamdera


type alias Session =
    { playerId : Evergreen.V1.Player.PlayerId
    , clientId : Maybe Lamdera.ClientId
    , lobbyId : Maybe Evergreen.V1.Lobby.LobbyId
    }


type alias Sessions =
    Dict.Dict Lamdera.SessionId Session
