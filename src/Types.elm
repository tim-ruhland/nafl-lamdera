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
import Plays exposing (Play)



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
    | ChooseP1 Play
    | ChooseP2 Play
    | ReturnToMainMenu


type ToBackend
    = NoOpToBackend
    | CreateLobby
    | JoinGame String
    | NamePlayer String
    | StartGame LobbyId
    | T1ButtonClick LobbyId Play
    | T2ButtonClick LobbyId Play 
    | ExitLobby    


type BackendMsg
    = NoOpBackendMsg
    | HandleConnect Lamdera.SessionId Lamdera.ClientId
    | HandleDisconnect Lamdera.SessionId Lamdera.ClientId
    | T1FreeKickRoll (Int, ( Int, Int ))
    | T1KickOffRoll (Int, ( Int, Int ))
    | T1OnsideRoll (Int, ( Int, Int ))
    | T1KickReturnRoll (Int, ( Int, Int ))
    | T1KickReturnFumbleRoll (Int, ( Int, Int ))
    | T1PuntRoll (Int, ( Int, Int ))
    | T1FieldGoalRoll (Int, ( Int, Int ))
    | T1KickBlockedFumbleRoll (Int, ( Int, Int ))
    | T1KickPATRoll (Int, ( Int, Int ))
    | T1TwoPointRoll (Int, ( Int, Int ))
    | T1PuntReturnRoll (Int, ( Int, Int ))
    | T1PuntReturnFumbleRoll (Int, ( Int, Int ))
    | T1InterceptionReturnRoll (Int, ( Int, Int ))
    | T1InterceptionReturnFumbleRoll (Int, ( Int, Int ))
    | T1BlockedKickReturnRoll (Int, ( Int, Int ))
    | T1RunPlayFumbleRoll (Int, ( Int, Int ))
    | T2FreeKickRoll (Int, ( Int, Int ))
    | T2KickOffRoll (Int, ( Int, Int ))
    | T2OnsideRoll (Int, ( Int, Int ))
    | T2KickReturnRoll (Int, ( Int, Int ))
    | T2KickReturnFumbleRoll (Int, ( Int, Int ))
    | T2PuntRoll (Int, ( Int, Int ))
    | T2FieldGoalRoll (Int, ( Int, Int ))
    | T2KickBlockedFumbleRoll (Int, ( Int, Int ))
    | T2KickPATRoll (Int, ( Int, Int ))
    | T2TwoPointRoll (Int, ( Int, Int ))
    | T2InterceptionReturnRoll (Int, ( Int, Int ))
    | T2InterceptionReturnFumbleRoll (Int, ( Int, Int ))
    | T2PuntReturnRoll (Int, ( Int, Int ))
    | T2PuntReturnFumbleRoll (Int, ( Int, Int ))
    | T2BlockedKickReturnRoll (Int, ( Int, Int ))
    | T2RunPlayFumbleRoll (Int, ( Int, Int ))
    | ProcessPlay (Int, ( Int, Int ))



type ToFrontend
    = NoOpToFrontend
    | GoToMainMenu PlayerId
    | GoToInGame PlayerId Lobby PlayerData
    | UpdateLobby Lobby
    | UpdatePlayerData (Dict PlayerId Player)
    | JoinGameFailed