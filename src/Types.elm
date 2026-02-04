module Types exposing (..)

import Browser exposing (UrlRequest)
import Browser.Navigation exposing (Key)
import Url exposing (Url)
import Player exposing (Player, PlayerId)
import Sessions exposing (Sessions)
import Dict exposing (Dict)
import Lobby exposing (Lobby, LobbyId)
import Lamdera
import Random



type alias PlayerData =
    Dict PlayerId Player


type alias MainMenuState =
    { id : PlayerId
    , joinCode : String
    , joinCodeIsInvalid : Bool
    , formSubmitted : Bool
    }


type alias InGameState =
    { id : PlayerId
    , lobby : Lobby
    , playerData : PlayerData
    , nameInput : String
    }


type FrontendState
    = Unconnected
    | MainMenu MainMenuState
    | InGame InGameState


type alias FrontendModel =
    { key : Key -- used by Browser.Navigation for things like pushUrl
    , state : FrontendState
    }


type alias BackendModel =
    { lobbies : Dict LobbyId Lobby
    , seed: Random.Seed
    , playerIdNonce : PlayerId
    , lobbyIdNonce : LobbyId
    , sessions : Sessions
    , playerData : PlayerData
    }


type FrontendMsg
    = UrlClicked UrlRequest
    | UrlChanged Url
    | NoOpFrontendMsg
    | HandleJoinCodeInput String
    | HandleJoinCodeSubmit
    | HandleCreateGameButtonClick
    | HandleNameInput String
    | HandleNameSubmit
    | HandleStartGameClick


type ToBackend
    = NoOpToBackend
    | CreateLobby
    | JoinGame String
    | NamePlayer String
    | StartGame LobbyId


type BackendMsg
    = NoOpBackendMsg
    | HandleConnect Lamdera.SessionId Lamdera.ClientId
    | HandleDisconnect Lamdera.SessionId Lamdera.ClientId


type ToFrontend
    = NoOpToFrontend
    | GoToMainMenu PlayerId
    | GoToInGame PlayerId Lobby PlayerData
    | UpdateLobby Lobby
    | UpdatePlayerData (Dict PlayerId Player)
    | JoinGameFailed