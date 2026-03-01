module Evergreen.V2.Types exposing (..)

import Browser
import Browser.Navigation
import Dict
import Evergreen.V2.Lobby
import Evergreen.V2.Player
import Evergreen.V2.Plays
import Evergreen.V2.Sessions
import Lamdera
import Random
import Url


type alias MainMenuState =
    { id : Evergreen.V2.Player.PlayerId
    , joinCode : String
    , joinCodeIsInvalid : Bool
    , formSubmitted : Bool
    }


type alias PlayerData =
    Dict.Dict Evergreen.V2.Player.PlayerId Evergreen.V2.Player.Player


type alias InGameState =
    { id : Evergreen.V2.Player.PlayerId
    , lobby : Evergreen.V2.Lobby.Lobby
    , playerData : PlayerData
    , nameInput : String
    }


type FrontendState
    = Unconnected
    | MainMenu MainMenuState
    | InGame InGameState


type alias FrontendModel =
    { key : Browser.Navigation.Key
    , state : FrontendState
    }


type alias BackendModel =
    { lobbies : Dict.Dict Evergreen.V2.Lobby.LobbyId Evergreen.V2.Lobby.Lobby
    , seed : Random.Seed
    , playerIdNonce : Evergreen.V2.Player.PlayerId
    , lobbyIdNonce : Evergreen.V2.Lobby.LobbyId
    , sessions : Evergreen.V2.Sessions.Sessions
    , playerData : PlayerData
    }


type FrontendMsg
    = UrlClicked Browser.UrlRequest
    | UrlChanged Url.Url
    | NoOpFrontendMsg
    | HandleJoinCodeInput String
    | HandleJoinCodeSubmit
    | HandleCreateGameButtonClick
    | HandleNameInput String
    | HandleNameSubmit
    | HandleStartGameClick
    | ChooseP1 Evergreen.V2.Plays.Play
    | ChooseP2 Evergreen.V2.Plays.Play
    | ReturnToMainMenu


type ToBackend
    = NoOpToBackend
    | CreateLobby
    | JoinGame String
    | NamePlayer String
    | StartGame Evergreen.V2.Lobby.LobbyId
    | T1ButtonClick Evergreen.V2.Lobby.LobbyId Evergreen.V2.Plays.Play
    | T2ButtonClick Evergreen.V2.Lobby.LobbyId Evergreen.V2.Plays.Play
    | ExitLobby


type BackendMsg
    = NoOpBackendMsg
    | HandleConnect Lamdera.SessionId Lamdera.ClientId
    | HandleDisconnect Lamdera.SessionId Lamdera.ClientId
    | T1FreeKickRoll ( Int, ( Int, Int ) )
    | T1KickOffRoll ( Int, ( Int, Int ) )
    | T1OnsideRoll ( Int, ( Int, Int ) )
    | T1KickReturnRoll ( Int, ( Int, Int ) )
    | T1KickReturnFumbleRoll ( Int, ( Int, Int ) )
    | T1PuntRoll ( Int, ( Int, Int ) )
    | T1FieldGoalRoll ( Int, ( Int, Int ) )
    | T1KickBlockedFumbleRoll ( Int, ( Int, Int ) )
    | T1KickPATRoll ( Int, ( Int, Int ) )
    | T1TwoPointRoll ( Int, ( Int, Int ) )
    | T1PuntReturnRoll ( Int, ( Int, Int ) )
    | T1PuntReturnFumbleRoll ( Int, ( Int, Int ) )
    | T1InterceptionReturnRoll ( Int, ( Int, Int ) )
    | T1InterceptionReturnFumbleRoll ( Int, ( Int, Int ) )
    | T1BlockedKickReturnRoll ( Int, ( Int, Int ) )
    | T1RunPlayFumbleRoll ( Int, ( Int, Int ) )
    | T2FreeKickRoll ( Int, ( Int, Int ) )
    | T2KickOffRoll ( Int, ( Int, Int ) )
    | T2OnsideRoll ( Int, ( Int, Int ) )
    | T2KickReturnRoll ( Int, ( Int, Int ) )
    | T2KickReturnFumbleRoll ( Int, ( Int, Int ) )
    | T2PuntRoll ( Int, ( Int, Int ) )
    | T2FieldGoalRoll ( Int, ( Int, Int ) )
    | T2KickBlockedFumbleRoll ( Int, ( Int, Int ) )
    | T2KickPATRoll ( Int, ( Int, Int ) )
    | T2TwoPointRoll ( Int, ( Int, Int ) )
    | T2InterceptionReturnRoll ( Int, ( Int, Int ) )
    | T2InterceptionReturnFumbleRoll ( Int, ( Int, Int ) )
    | T2PuntReturnRoll ( Int, ( Int, Int ) )
    | T2PuntReturnFumbleRoll ( Int, ( Int, Int ) )
    | T2BlockedKickReturnRoll ( Int, ( Int, Int ) )
    | T2RunPlayFumbleRoll ( Int, ( Int, Int ) )
    | ProcessPlay ( Int, ( Int, Int ) )


type ToFrontend
    = NoOpToFrontend
    | GoToMainMenu Evergreen.V2.Player.PlayerId
    | GoToInGame Evergreen.V2.Player.PlayerId Evergreen.V2.Lobby.Lobby PlayerData
    | UpdateLobby Evergreen.V2.Lobby.Lobby
    | UpdatePlayerData (Dict.Dict Evergreen.V2.Player.PlayerId Evergreen.V2.Player.Player)
    | JoinGameFailed
