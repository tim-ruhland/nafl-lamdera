module Backend exposing (..)

import Lamdera exposing (ClientId, SessionId)
import Types exposing (..)
import Dict
import Sessions exposing (Sessions)
import Lobby exposing (Lobby)
import List.Extra
import Random
import Random.String
import Random.Char
import Player exposing (PlayerId)
import Plays
    exposing
        ( Defense(..)
        , Play(..)
        , Roll
        , bomb
        , dive
        , endRun
        , extraPoint
        , fieldGoal
        , freeKick
        , fumble
        , goalLineSneak
        , interceptionReturn
        , kickAway
        , kickReturn
        , onsideKick
        , punt
        , puntReturn
        , shortPass
        , sneak
        , trickPlay
        , twoPoint
        )
import Lobby exposing (GameWrapper(..))
import TheGame exposing (GameModel, Team(..), GameMode(..), playsPerQuarter) 



type alias Model =
    BackendModel


app =
    Lamdera.backend
        { init = init
        , update = update
        , updateFromFrontend = updateFromFrontend
        , subscriptions = subscriptions
        }


init : ( Model, Cmd BackendMsg )
init =
    ( { lobbies = Dict.empty
      , seed = Random.initialSeed 42
      , playerIdNonce = 1
      , lobbyIdNonce = 1
      , sessions = Sessions.create
      , playerData = Dict.empty
      }
    , Cmd.none
    )

updateSessions : (Sessions -> Sessions) -> Model -> Model
updateSessions fn model =
    { model | sessions = fn model.sessions }

updatePlayerIdNonce : (Int -> Int) -> Model -> Model
updatePlayerIdNonce fn model =
    { model | playerIdNonce = fn model.playerIdNonce }

setPlayerData : PlayerData -> Model -> Model
setPlayerData playerData model =
    { model | playerData = playerData }

sendLobbyPlayerData : BackendModel -> Lobby -> List (Cmd BackendMsg)
sendLobbyPlayerData backendModel lobby =
    lobby
        |> Lobby.getPlayerIds
        |> List.filterMap (Sessions.clientIdForPlayerId backendModel.sessions)
        |> List.map
            (\clientIdToUpdate ->
                Lamdera.sendToFrontend clientIdToUpdate (UpdatePlayerData backendModel.playerData)
            )

scopePlayerDataToLobby : Lobby -> PlayerData -> PlayerData
scopePlayerDataToLobby lobby playerData =
    let
        playerIds =
            Lobby.getPlayerIds lobby
    in
    playerData
        |> Dict.filter (\playerId _ -> List.member playerId playerIds)

downToString : Int -> String
downToString down =
    case down of
        1 -> "1st"
        2 -> "2nd"
        3 -> "3rd"
        _ -> "4th"

playTextHeader : GameModel -> String
playTextHeader model =
    "T" ++ (if model.possession == T1 then "1" else "2") ++ " " ++
    downToString model.down ++ " & " ++
    (if abs (model.firstDownMark - model.ballOn) == 0 then
        "inches"

     else
        String.fromInt (abs (model.firstDownMark - model.ballOn))
    ) ++
    " @ " ++
    (if model.ballOn == 50 then
        "50, "

     else if model.ballOn < 50 then
        "T1 " ++ String.fromInt model.ballOn ++ ", "

     else
        "T2 " ++ String.fromInt (100 - model.ballOn) ++ ", "
    ) ++
    (timeLeftInQuarter model.playsLeft ++ "\n")
    
timeLeftInQuarter : Int -> String
timeLeftInQuarter playsLeft =
    let
        
        secondsLeft =
            ((900 // playsPerQuarter) * playsLeft)

        minutesLeft =
            secondsLeft // 60

        seconds = modBy 60 secondsLeft
    in
    String.fromInt minutesLeft ++ ":" ++ ( seconds |> String.fromInt |> String.padLeft 2 '0' )    
    --String.fromInt playsLeft ++ ":00"

update : BackendMsg -> Model -> ( Model, Cmd BackendMsg )
update msg model =
    case msg of
        NoOpBackendMsg ->
            ( model, Cmd.none )

        HandleConnect sessionId clientId ->
            case Dict.get sessionId model.sessions of
                Nothing ->
                    -- User is loading site for the very first time this session
                    let
                        newPlayerId =
                            model.playerIdNonce
                    in
                    ( model
                        |> updateSessions (Sessions.addSession sessionId clientId newPlayerId)
                        |> updatePlayerIdNonce ((+) 1)
                    , Lamdera.sendToFrontend clientId (GoToMainMenu newPlayerId)
                    )

                Just session ->
                    -- User is reconnecting
                    let
                        maybeLobby =
                            session.lobbyId
                                |> Maybe.andThen (\lobbyId -> Dict.get lobbyId model.lobbies)

                        newModel =
                            model
                                |> updateSessions (Dict.insert sessionId { session | clientId = Just clientId })

                        messageToFrontend =
                            case maybeLobby of
                                Nothing ->
                                    Lamdera.sendToFrontend clientId (GoToMainMenu session.playerId)

                                Just lobby ->
                                    let
                                        playerData =
                                            model.playerData
                                                |> scopePlayerDataToLobby lobby
                                    in
                                    Cmd.batch <|
                                        List.concat
                                            [ sendLobbyPlayerData newModel lobby
                                            , [ Lamdera.sendToFrontend clientId (GoToInGame session.playerId lobby playerData) ]
                                            ]
                    in
                    ( newModel
                    , messageToFrontend
                    )

        HandleDisconnect _ _ ->
            ( model, Cmd.none )

        T1FreeKickRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    freeKick (Roll roll1 roll2 (roll1 + roll2))
                            in
                            let
                                newGameModel =
                                    { gameModel
                                        | textDisplay = gameModel.textDisplay ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                        , ballOn = gameModel.ballOn + outcome.gain
                                        , possession = T2
                                        , t1mode = Off
                                        , t2mode = Off
                                    }

                                newGame =
                                    { game | model = newGameModel }

                                newLobby =
                                    { lobby | gameWrapper = InProgress newGame }
                            in
                            ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                            }
                            , Random.generate T2PuntReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                            )
                            
                        _ ->
                            ( model, Cmd.none )

        T1KickOffRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    kickAway (Roll roll1 roll2 (roll1 + roll2))

                                penalty =
                                    outcome.gain < 0

                                touchback =
                                    (gameModel.ballOn + outcome.gain) > 110

                                endzone =
                                    (gameModel.ballOn + outcome.gain) > 100
                            in
                            if penalty then
                                let
                                    newGameModel =
                                        { gameModel 
                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "\n"
                                        , ballOn = gameModel.ballOn - 5
                                        }
                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby | gameWrapper = InProgress newGame }

                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T1KickOffRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if touchback then
                                let
                                    newGameModel =
                                        { gameModel 
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "touchback\n"
                                            , ballOn = 80
                                            , down = 1
                                            , firstDownMark = 70
                                            , possession = T2
                                            , t1mode = Defense
                                            , t2mode = Offense
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else if endzone then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (gameModel.ballOn + outcome.gain - 100) ++ " yards in endzone\n"
                                            , ballOn = gameModel.ballOn + outcome.gain
                                            , possession = T2
                                            , t1mode = Off
                                            , t2mode = Off
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T2KickReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards\n"
                                            , ballOn = gameModel.ballOn + outcome.gain
                                            , possession = T2
                                            , t1mode = Off
                                            , t2mode = Off
                                        }
                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby | gameWrapper = InProgress newGame }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T2KickReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                        _ ->
                            ( model, Cmd.none )

        T1OnsideRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    onsideKick (Roll roll1 roll2 (roll1 + roll2))
                            in
                            -- failed
                            if outcome.to == True then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                            , ballOn = 50
                                            , possession = T2
                                            , down = 1
                                            , firstDownMark = 40
                                            , t1mode = Defense
                                            , t2mode = Offense
                                        }
                                            |>runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                        | gameWrapper = InProgress newGame
                                        , t1play = None
                                        , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }                                
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- success - T1 keeps possession
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                            , ballOn = 50
                                            , down = 1
                                            , firstDownMark = 60
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                        | gameWrapper = InProgress newGame
                                        , t1play = None
                                        , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }                                
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                        _ ->
                            ( model, Cmd.none )

        T1KickReturnRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    kickReturn (Roll roll1 roll2 (roll1 + roll2))

                                returnedTo =
                                    gameModel.ballOn + outcome.gain

                                touchback =
                                    returnedTo < 0

                                touchdown =
                                    returnedTo > 100
                            in
                            -- fumble
                            if outcome.to == True then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T1KickReturnFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if touchdown then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ String.fromInt (100 - returnedTo) ++ " yards for Touchdown!"
                                            , ballOn = 98
                                            , down = 1
                                            , firstDownMark = 100
                                            , team1Score = gameModel.team1Score + 6
                                            , t1mode = AfterTouchdown
                                            , t2mode = Off
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }                                
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else if touchback then
                                let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for touchback"
                                                , ballOn = 20
                                                , down = 1
                                                , firstDownMark = 30
                                                , t1mode = Offense
                                                , t2mode = Defense
                                            }
    
                                        newGame =
                                            { game | model = newGameModel }
    
                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }                                
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                            , ballOn = returnedTo
                                            , down = 1
                                            , firstDownMark = returnedTo + 10
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }                                
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )

        T1KickReturnFumbleRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fumble (Roll roll1 roll2 (roll1 + roll2))

                                inEndzone =
                                    gameModel.ballOn < 0
                            in
                            if outcome.to then
                                if inEndzone then
                                    -- touchdown for kicking team
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " in endzone for opponent Touchdown!"
                                                , ballOn = 2
                                                , possession = T2
                                                , down = 1
                                                , firstDownMark = 0
                                                , team2Score = gameModel.team2Score + 6
                                                , t1mode = Off
                                                , t2mode = AfterTouchdown
                                            }

                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }                                
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                                else
                                    -- kicking team takes over
                                    let
                                        newkGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " at " ++ String.fromInt gameModel.ballOn ++ " yard line"
                                                , possession = T2
                                                , down = 1
                                                , firstDownMark = max (gameModel.ballOn - 10) 0
                                                , t1mode = Defense
                                                , t2mode = Offense
                                            }
                                                |> runClock
                                        newGame =
                                            { game | model = newkGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }                                
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                            else if inEndzone then
                                -- touchback
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " in endzone for Touchback"
                                            , ballOn = 20
                                            , possession = T1
                                            , down = 1
                                            , firstDownMark = 30
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }                                
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- start from spot
                                let
                                     newGameModel =
                                         { gameModel
                                             | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt gameModel.ballOn ++ " yard line"
                                             , possession = T1
                                             , down = 1
                                             , firstDownMark = gameModel.ballOn + 10
                                             , t1mode = Offense
                                             , t2mode = Defense
                                         }
                                             |> runClock

                                     newGame =
                                         { game | model = newGameModel }

                                     newLobby =
                                         { lobby 
                                             | gameWrapper = InProgress newGame
                                             , t1play = None
                                             , t2play = None
                                         }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }                                
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                            
                        _ ->
                            ( model, Cmd.none )
    
        T1PuntRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    punt (Roll roll1 roll2 (roll1 + roll2))

                                penalty =
                                    outcome.gain == 15

                                blocked =
                                    outcome.gain == -10

                                endzone =
                                    (gameModel.ballOn + outcome.gain) > 100
                            in
                            if penalty then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "\n"
                                            , ballOn = gameModel.ballOn + 15
                                            , down = 1
                                            , firstDownMark = gameModel.ballOn + 25
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }                                
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else if blocked then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "\n"
                                            , ballOn = gameModel.ballOn - 10
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in  
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T1KickBlockedFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if endzone then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards - touchback"
                                            , ballOn = 80
                                            , down = 1
                                            , firstDownMark = 70
                                            , possession = T2
                                            , t1mode = Defense
                                            , t2mode = Offense
                                        }
                                            |> runClock 

                                    newGame =
                                        { game | model = newGameModel } 

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }                                
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                            , ballOn = gameModel.ballOn + outcome.gain
                                            , possession = T2
                                            , t1mode = Off
                                            , t2mode = Off
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T2PuntReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                        _ ->
                            ( model, Cmd.none )

        T1FieldGoalRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fieldGoal (Roll roll1 roll2 (roll1 + roll2))

                                blocked =
                                    outcome.gain == -10

                                good =
                                    outcome.gain >= 100 - gameModel.ballOn
                            in
                            if blocked then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                            , ballOn = gameModel.ballOn - 10
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T1KickBlockedFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if good then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ " Good!"
                                            , ballOn = 40
                                            , down = 1
                                            , firstDownMark = 50
                                            , team1Score = gameModel.team1Score + 3
                                            , t1mode = KickOff
                                            , t2mode = Off
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in  
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ " No Good"
                                            , possession = T2
                                            , down = 1
                                            , firstDownMark = gameModel.ballOn - 10
                                            , t1mode = Defense
                                            , t2mode = Offense
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                        _ ->
                            ( model, Cmd.none )

        T1KickBlockedFumbleRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fumble (Roll roll1 roll2 (roll1 + roll2))

                                endzone =
                                    gameModel.ballOn < 0
                            in
                            if endzone then
                                if outcome.to then
                                    -- recovered by defense in endzone for touchdonwn
                                    let
                                         newGameModel =
                                             { gameModel
                                                 | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " in endzone for opponent Touchdown!"
                                                 , ballOn = 2
                                                 , possession = T2
                                                 , down = 1
                                                 , firstDownMark = 0
                                                 , team2Score = gameModel.team2Score + 6
                                                 , t1mode = Off
                                                 , t2mode = AfterTouchdown
                                             }

                                         newGame =
                                             { game | model = newGameModel }

                                         newLobby =
                                             { lobby 
                                                 | gameWrapper = InProgress newGame
                                                 , t1play = None
                                                 , t2play = None
                                             }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                                else
                                    -- recovered by offense in endzone for safety
                                    let
                                        newGameModel = 
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ outcome.text ++ " in endzone for safety!"
                                                , ballOn = 80
                                                , possession = T1
                                                , down = 1
                                                , firstDownMark = 70
                                                , t1mode = Off
                                                , t2mode = Off
                                                , team2Score = gameModel.team2Score + 2
                                             }
                                                 |> runClock    

                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Random.generate T1FreeKickRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                    )

                            else 
                                if outcome.to then
                                -- recovered by defense, roll interception return
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                                , possession = T2
                                                , t1mode = Off
                                                , t2mode = Off
                                            }

                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Random.generate T2BlockedKickReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                                else
                                    -- kicking team recovers, turnover on downs
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                                , possession = T2
                                                , down = 1
                                                , firstDownMark = max (gameModel.ballOn - 10) 0
                                                , t1mode = Defense
                                                , t2mode = Offense
                                            }
                                                |> runClock

                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ({ model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                        _ ->
                            ( model, Cmd.none )

        T1KickPATRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    extraPoint (Roll roll1 roll2 (roll1 + roll2))
                            in
                            if outcome.to then
                                -- missed kick
                                let
                                    newGameModel =
                                         { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                            , ballOn = 40
                                            , down = 1
                                            , firstDownMark = 50
                                            , t1mode = KickOff
                                            , t2mode = Off
                                         }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                 ({ model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- PAT good
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                            , team1Score = gameModel.team1Score + 1
                                            , ballOn = 40
                                            , down = 1
                                            , firstDownMark = 50
                                            , t1mode = KickOff
                                            , t2mode = Off
                                        }
                                            |> runClock

                                    newGame =   
                                        { game | model = newGameModel } 
                                    
                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ({ model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                        _ ->
                            ( model, Cmd.none )

        T1TwoPointRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    twoPoint Run (Roll roll1 roll2 (roll1 + roll2))
                            in
                            if outcome.gain == 0 then
                                -- conversion failed
                                let
                                    newGameModel =
                                         { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                            , ballOn = 40
                                            , down = 1
                                            , firstDownMark = 50
                                            , t1mode = KickOff
                                            , t2mode = Off
                                         }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                 ({ model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- conversion good
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for 2 points!"
                                            , team1Score = gameModel.team1Score + 2
                                            , ballOn = 40
                                            , down = 1
                                            , firstDownMark = 50
                                            , t1mode = KickOff
                                            , t2mode = Off
                                        }
                                            |> runClock

                                    newGame =   
                                        { game | model = newGameModel } 
                                    
                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ({ model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                        _ ->
                            ( model, Cmd.none )

        T1PuntReturnRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    puntReturn (Roll roll1 roll2 (roll1 + roll2))

                                returnedTo =
                                    gameModel.ballOn + outcome.gain

                                touchback =
                                    returnedTo < 0

                                touchdown =
                                    returnedTo > 100
                            in
                            if outcome.to == True then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Random.generate T1PuntReturnFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if touchdown then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ String.fromInt (100 - gameModel.ballOn) ++ " yards for Touchdown!"
                                            , ballOn = 98
                                            , down = 1
                                            , firstDownMark = 100
                                            , team1Score = gameModel.team1Score + 6
                                            , t1mode = AfterTouchdown
                                            , t2mode = Off
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ({ model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else if touchback then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for touchback"
                                            , ballOn = 20
                                            , down = 1
                                            , firstDownMark = 30
                                            , possession = T1
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                let
                                    newGameModel = 
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                            , ballOn = returnedTo
                                            , down = 1
                                            , firstDownMark = returnedTo + 10
                                            , possession = T1
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }   
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )

        T1PuntReturnFumbleRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fumble (Roll roll1 roll2 (roll1 + roll2))

                                inEndzone =
                                    gameModel.ballOn < 0
                            in
                            if outcome.to then
                                if inEndzone then   
                                    -- touchdown for kicking team
                                        let
                                            newGameModel =
                                                { gameModel
                                                    | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " in endzone for opponent Touchdown!"
                                                    , ballOn = 2
                                                    , possession = T2
                                                    , down = 1
                                                    , firstDownMark = 0
                                                    , team2Score = gameModel.team2Score + 6
                                                    , t1mode = Off
                                                    , t2mode = AfterTouchdown
                                                }

                                            newGame =
                                                { game | model = newGameModel }

                                            newLobby =
                                                { lobby 
                                                    | gameWrapper = InProgress newGame
                                                    , t1play = None
                                                    , t2play = None
                                                }
                                        in
                                        ( { model
                                            | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                        }
                                        , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                        )

                                else
                                    -- kicking team takes over
                                        let
                                            newGameModel =
                                                { gameModel
                                                    | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " at " ++ String.fromInt gameModel.ballOn ++ " yard line"
                                                    , possession = T2
                                                    , down = 1
                                                    , firstDownMark = max (gameModel.ballOn - 10) 0
                                                    , t1mode = Defense
                                                    , t2mode = Offense
                                                }
                                                    |> runClock

                                            newGame =
                                                { game | model = newGameModel }

                                            newLobby =
                                                { lobby 
                                                    | gameWrapper = InProgress newGame
                                                    , t1play = None
                                                    , t2play = None
                                                }
                                        in
                                        ( { model
                                            | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                        }
                                        , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                        )

                            else if inEndzone then
                                -- touchback
                                    let
                                         newGameModel =
                                             { gameModel
                                                 | textDisplay = gameModel.textDisplay ++ outcome.text ++ " in endzone for touchback"
                                                 , ballOn = 20
                                                 , possession = T1
                                                 , down = 1
                                                 , firstDownMark = 30
                                                 , t1mode = Offense
                                                 , t2mode = Defense
                                             }
                                                 |> runClock

                                         newGame =
                                             { game | model = newGameModel }

                                         newLobby =
                                             { lobby 
                                                 | gameWrapper = InProgress newGame
                                                 , t1play = None
                                                 , t2play = None
                                             }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- start from spot
                                let
                                    newGameModel = 
                                        { gameModel 
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T1
                                            , down = 1
                                            , firstDownMark = gameModel.ballOn + 10
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock
                                    
                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                        _ ->
                            ( model, Cmd.none )

        T1InterceptionReturnRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    interceptionReturn gameModel.team1Ints (Roll roll1 roll2 (roll1 + roll2))

                                returnedTo =
                                    gameModel.ballOn + outcome.gain

                                touchback =     
                                    returnedTo < 0

                                touchdown =
                                    returnedTo > 100
                            in
                            -- fumble
                            if outcome.to == True then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                            , team1Ints = gameModel.team1Ints + 1
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T1InterceptionReturnFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if touchdown then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ String.fromInt (100 - gameModel.ballOn) ++ " yards for Touchdown!"
                                            , ballOn = 98
                                            , down = 1
                                            , firstDownMark = 100
                                            , possession = T1
                                            , team1Score = gameModel.team1Score + 6
                                            , t1mode = AfterTouchdown
                                            , t2mode = Off
                                            , team1Ints = gameModel.team1Ints + 1
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else if touchback then
                                let
                                    newGameModel =
                                         { gameModel
                                             | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for touchback"
                                             , ballOn = 20
                                             , down = 1
                                             , firstDownMark = 30
                                             , possession = T1
                                             , t1mode = Offense
                                             , t2mode = Defense
                                             , team1Ints = gameModel.team1Ints + 1
                                         }
                                             |> runClock

                                    newGame =
                                         { game | model = newGameModel }

                                    newLobby =
                                         { lobby 
                                             | gameWrapper = InProgress newGame
                                             , t1play = None
                                             , t2play = None
                                         }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                let
                                    newGameModel =
                                         { gameModel
                                             | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                             , possession = T1
                                             , down = 1
                                             , ballOn = returnedTo
                                             , firstDownMark = returnedTo + 10
                                             , t1mode = Offense
                                             , t2mode = Defense
                                             , team1Ints = gameModel.team1Ints + 1
                                         }
                                             |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                        _ ->
                            ( model, Cmd.none )

        T1InterceptionReturnFumbleRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fumble (Roll roll1 roll2 (roll1 + roll2))

                                inEndzone =
                                    gameModel.ballOn < 0
                            in
                            if outcome.to then
                                if inEndzone then
                                    -- touchdown for offense
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " in endzone for opponent Touchdown!"
                                                , ballOn = 2
                                                , possession = T2
                                                , down = 1
                                                , firstDownMark = 0
                                                , team2Score = gameModel.team2Score + 6
                                                , t1mode = Off
                                                , t2mode = AfterTouchdown
                                            }

                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                                else
                                    -- offense takes over
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt gameModel.ballOn ++ " yard line"
                                                , possession = T2
                                                , down = 1
                                                , firstDownMark = max (gameModel.ballOn - 10) 0
                                                , t1mode = Defense
                                                , t2mode = Offense
                                            }
                                                |> runClock
                                
                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                            else if inEndzone then
                                -- touchback
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " in endzone for Touchback"
                                            , ballOn = 20
                                            , possession = T1
                                            , down = 1
                                            , firstDownMark = 30
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- start from spot
                                let
                                    newGameModel =          
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt gameModel.ballOn ++ " yard line"
                                            , possession = T1
                                            , down = 1
                                            , firstDownMark = gameModel.ballOn + 10
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )

        T1BlockedKickReturnRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    interceptionReturn 1 (Roll roll1 roll2 (roll1 + roll2))

                                returnedTo =
                                    gameModel.ballOn + outcome.gain

                                touchdown =
                                    returnedTo > 100
                            in
                            -- fumble - doesn't matter defense gets ball at spot
                            if outcome.to == True then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T1
                                            , down = 1
                                            , firstDownMark = max (gameModel.ballOn + 10) 100
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock 

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else if touchdown then
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ String.fromInt (100 - gameModel.ballOn) ++ " yards for Touchdown!"
                                                , ballOn = 98
                                                , down = 1
                                                , firstDownMark = 100
                                                , team1Score = gameModel.team1Score + 6
                                                , t1mode = AfterTouchdown
                                                , t2mode = Off
                                            }
    
                                        newGame =
                                            { game | model = newGameModel }
    
                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                            else
                                let
                                    newGameModel =  
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                            , ballOn = returnedTo
                                            , down = 1
                                            , firstDownMark = min (returnedTo + 10) 100
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                    
                        _ ->
                            ( model, Cmd.none )

        T1RunPlayFumbleRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fumble (Roll roll1 roll2 (roll1 + roll2))

                            in
                            if outcome.to then
                                -- defense takes over
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T2
                                            , down = 1
                                            , firstDownMark = max (gameModel.ballOn - 10) 0
                                            , t1mode = Defense
                                            , t2mode = Offense
                                        }
                                            |> runClock
                                    
                                    newGame =
                                        { game | model = newGameModel } 

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else if gameModel.down == 4 then
                                -- turnover on downs
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T2
                                            , down = 1
                                            , firstDownMark = max (gameModel.ballOn - 10) 0
                                            , t2mode = Offense
                                            , t1mode = Defense
                                        }
                                            |> runClock
                                        
                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- offense recovers
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T1
                                            , down = gameModel.down + 1
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                                        
                        _ ->
                            ( model, Cmd.none )

        T2FreeKickRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    freeKick (Roll roll1 roll2 (roll1 + roll2))

                            in
                            let
                                newGameModel =
                                     { gameModel
                                        | textDisplay = gameModel.textDisplay ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                        , ballOn = gameModel.ballOn - outcome.gain
                                        , possession = T1
                                        , t2mode = Off
                                        , t1mode = Off
                                    }

                                newGame =
                                    { game | model = newGameModel }

                                newLobby =
                                    { lobby 
                                        | gameWrapper = InProgress newGame
                                        , t1play = None
                                        , t2play = None
                                    }
                            in
                            ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                            , Random.generate T1PuntReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                            )
                        _ ->
                            ( model, Cmd.none )

        T2KickOffRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    kickAway (Roll roll1 roll2 (roll1 + roll2))

                                penalty =
                                    outcome.gain < 0

                                touchback =
                                    (gameModel.ballOn - outcome.gain) < -10

                                endzone =
                                    (gameModel.ballOn - outcome.gain) < 0
                            in
                            if penalty then
                                let
                                    newGameModel =
                                        { gameModel 
                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "\n"
                                        , ballOn = gameModel.ballOn + 5
                                        }
                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby | gameWrapper = InProgress newGame }

                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T2KickOffRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if touchback then
                                let
                                    newGameModel =
                                        { gameModel 
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "touchback\n"
                                            , ballOn = 20
                                            , down = 1
                                            , firstDownMark = 30
                                            , possession = T1
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else if endzone then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (gameModel.ballOn - outcome.gain + 100) ++ " yards in endzone\n"
                                            , ballOn = gameModel.ballOn - outcome.gain
                                            , possession = T1
                                            , t1mode = Off
                                            , t2mode = Off
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T1KickReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards\n"
                                            , ballOn = gameModel.ballOn - outcome.gain
                                            , possession = T1
                                            , t1mode = Off
                                            , t2mode = Off
                                        }
                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby | gameWrapper = InProgress newGame }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T1KickReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )
                        _ ->
                            ( model, Cmd.none )

        T2OnsideRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    onsideKick (Roll roll1 roll2 (roll1 + roll2))
                            in
                            -- failed
                            if outcome.to then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                            , ballOn = 50
                                            , possession = T1
                                            , down = 1
                                            , firstDownMark = 60
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- success - T2 keeps possession
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                            , ballOn = 50
                                            , down = 1
                                            , firstDownMark = 60
                                            , t1mode = Defense
                                            , t2mode = Offense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                 ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                    
                        _ ->
                            ( model, Cmd.none )

        T2KickReturnRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model
                
                                outcome =
                                    kickReturn (Roll roll1 roll2 (roll1 + roll2))

                                returnedTo =
                                    gameModel.ballOn - outcome.gain

                                touchback =
                                    returnedTo > 100

                                touchdown =
                                    returnedTo < 0
                            in
                            -- fumble
                            if outcome.to == True then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T2KickReturnFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if touchdown then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ String.fromInt gameModel.ballOn ++ " yards for Touchdown!"
                                            , ballOn = 2
                                            , down = 1
                                            , firstDownMark = 0
                                            , team2Score = gameModel.team2Score + 6
                                            , t1mode = Defense
                                            , t2mode = AfterTouchdown
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else if touchback then
                                let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for touchback"
                                                , ballOn = 80
                                                , down = 1
                                                , firstDownMark = 70
                                                , t1mode = Defense
                                                , t2mode = Offense
                                            }
    
                                        newGame =
                                            { game | model = newGameModel }
    
                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                            , ballOn = returnedTo
                                            , down = 1
                                            , firstDownMark = returnedTo - 10
                                            , t1mode = Defense
                                            , t2mode = Offense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }       
                                in  
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )


        T2KickReturnFumbleRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fumble (Roll roll1 roll2 (roll1 + roll2))

                                inEndzone = gameModel.ballOn > 100
                            in
                            if outcome.to then
                                if inEndzone then
                                    -- touchdown for kicking team
                                    let
                                            newGameModel =
                                                { gameModel
                                                    | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " in endzone for opponent Touchdown!"
                                                    , ballOn = 98
                                                    , possession = T1
                                                    , down = 1
                                                    , firstDownMark = 100
                                                    , team1Score = gameModel.team1Score + 6
                                                    , t1mode = AfterTouchdown
                                                    , t2mode = Off
                                                }
    
                                            newGame =
                                                { game | model = newGameModel }
    
                                            newLobby =
                                                { lobby 
                                                    | gameWrapper = InProgress newGame
                                                    , t1play = None
                                                    , t2play = None
                                                }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                                else
                                    -- kicking team takes over
                                    let
                                         newGameModel =
                                             { gameModel
                                                 | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " at " ++ String.fromInt (100 - gameModel.ballOn) ++ " yard line"
                                                 , possession = T1
                                                 , down = 1
                                                 , firstDownMark = min (gameModel.ballOn + 10) 100
                                                 , t1mode = Offense
                                                 , t2mode = Defense
                                             }
                                                 |> runClock

                                         newGame =
                                             { game | model = newGameModel }

                                         newLobby =
                                             { lobby 
                                                 | gameWrapper = InProgress newGame
                                                 , t1play = None
                                                 , t2play = None
                                             }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                            else if inEndzone then
                                -- touchback
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " in endzone for Touchback"
                                            , ballOn = 80
                                            , possession = T2
                                            , down = 1
                                            , firstDownMark = 70
                                            , t1mode = Defense
                                            , t2mode = Offense
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- start from spot
                                let
                                    newGameModel =
                                         { gameModel
                                        | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (100 - gameModel.ballOn) ++ " yard line"
                                        , possession = T2
                                        , down = 1
                                        , firstDownMark = gameModel.ballOn - 10
                                        , t1mode = Defense
                                        , t2mode = Offense
                                        }
                                            |> runClock

                                    newGame =
                                            { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                                
                        _ ->
                            ( model, Cmd.none ) 

        T2PuntRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    punt (Roll roll1 roll2 (roll1 + roll2))

                                penalty =
                                    outcome.gain == 15

                                blocked =
                                    outcome.gain == -10

                                endzone =
                                    (gameModel.ballOn - outcome.gain) < 0
                            in
                            if penalty then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "\n"
                                            , ballOn = gameModel.ballOn - 15
                                            , down = 1
                                            , firstDownMark = gameModel.ballOn - 25
                                            , t2mode = Offense
                                            , t1mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else if blocked then
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "\n"
                                                , ballOn = gameModel.ballOn + 10
                                            }
    
                                        newGame =
                                            { game | model = newGameModel }
    
                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T2KickBlockedFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if endzone then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "for " ++ String.fromInt outcome.gain ++ " yards - touchback"
                                            , ballOn = 20
                                            , firstDownMark = 30
                                            , down = 1
                                            , possession = T1
                                            , t2mode = Defense
                                            , t1mode = Offense
                                        }
                                            |> runClock
                                    
                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "for " ++ String.fromInt outcome.gain ++ " yards"
                                            , ballOn = gameModel.ballOn - outcome.gain
                                            , possession = T1
                                            , t2mode = Off
                                            , t1mode = Off
                                        }
                                        

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T1PuntReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )
                        
                        _ ->       
                            ( model, Cmd.none )

        T2FieldGoalRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fieldGoal (Roll roll1 roll2 (roll1 + roll2))

                                blocked =
                                    outcome.gain == -10

                                good =
                                    outcome.gain >= gameModel.ballOn
                            in
                            if blocked then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                            , ballOn = gameModel.ballOn + 10
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T2KickBlockedFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if good then
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "Good!"
                                                , ballOn = 40
                                                , down = 1
                                                , firstDownMark = 50
                                                , t2mode = KickOff
                                                , t1mode = Off
                                                , team2Score = gameModel.team2Score + 3
                                            }
    
                                        newGame =
                                            { game | model = newGameModel }
    
                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }   
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ "No Good"
                                            , down = 1
                                            , possession = T1
                                            , firstDownMark = min (gameModel.ballOn + 10) 100
                                            , t2mode = Defense
                                            , t1mode = Offense
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in  
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )   
            
        T2KickBlockedFumbleRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fumble (Roll roll1 roll2 (roll1 + roll2))

                                endzone =
                                    gameModel.ballOn > 100
                            in
                            if endzone then
                                if outcome.to then
                                    -- recovered by defense in endzone for touchdonwn
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ outcome.text ++ " in endzone for opponent Touchdown!"
                                                , ballOn = 98
                                                , possession = T1
                                                , down = 1
                                                , firstDownMark = 100
                                                , team1Score = gameModel.team1Score + 6
                                                , t1mode = AfterTouchdown
                                                , t2mode = Off
                                            }

                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                                else
                                    -- recovered by offense in endzone for safety
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ outcome.text ++ " in endzone for safety!"
                                                , possession = T2
                                                , down = 1
                                                , ballOn = 80
                                                , firstDownMark = 70
                                                , t2mode = Off
                                                , t1mode = Off
                                                , team1Score = gameModel.team1Score + 2
                                            }
                                                |> runClock
                                        
                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                     ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Random.generate T2FreeKickRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                    )

                            else if outcome.to then
                                -- recovered by defense, roll interception return
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T1
                                            , t2mode = Off
                                            , t1mode = Off
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T1BlockedKickReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else
                                -- kicking team recovers, turnover on downs
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T1
                                            , down = 1
                                            , firstDownMark = min (gameModel.ballOn + 10) 100
                                            , t2mode = Defense
                                            , t1mode = Offense
                                        }
                                            |> runClock

                                    newGame =
                                         { game | model = newGameModel }

                                    newLobby =
                                         { lobby 
                                             | gameWrapper = InProgress newGame
                                             , t1play = None
                                             , t2play = None
                                         }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )

        T2KickPATRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    extraPoint (Roll roll1 roll2 (roll1 + roll2))
                            in
                            if outcome.to then
                                -- missed kick
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                            , possession = T2
                                            , down = 1
                                            , ballOn = 60
                                            , firstDownMark = 50
                                            , t1mode = Off
                                            , t2mode = KickOff
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                    in
                                    ( { model
                                            | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                            else
                                -- PAT good
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                            , possession = T2
                                            , down = 1
                                            , ballOn = 60
                                            , firstDownMark = 50
                                            , t1mode = Off
                                            , team2Score = gameModel.team2Score + 1
                                            , t2mode = KickOff
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )

        T2TwoPointRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    twoPoint Run (Roll roll1 roll2 (roll1 + roll2))
                            in
                            if outcome.gain == 0 then
                                -- conversion failed
                                let
                                    newGameModel =
                                         { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text
                                            , ballOn = 60
                                            , down = 1
                                            , firstDownMark = 50
                                            , t2mode = KickOff
                                            , t1mode = Off
                                         }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                 ({ model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- conversion good
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for 2 points!"
                                            , team2Score = gameModel.team2Score + 2
                                            , ballOn = 60
                                            , down = 1
                                            , firstDownMark = 50
                                            , t2mode = KickOff
                                            , t1mode = Off
                                        }
                                            |> runClock

                                    newGame =   
                                        { game | model = newGameModel } 
                                    
                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ({ model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                        _ ->
                            ( model, Cmd.none ) 

        T2InterceptionReturnRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    interceptionReturn gameModel.team2Ints (Roll roll1 roll2 (roll1 + roll2))

                                returnedTo =
                                    gameModel.ballOn - outcome.gain

                                touchback =
                                    returnedTo > 100

                                touchdown =
                                    returnedTo < 0
                            in
                            -- fumble
                            if outcome.to then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text 
                                            , team2Ints = gameModel.team2Ints + 1
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T2InterceptionReturnFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if touchdown then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ String.fromInt gameModel.ballOn ++ " yards for Touchdown!"
                                            , ballOn = 2
                                            , down = 1
                                            , firstDownMark = 0
                                            , possession = T2
                                            , team2Score = gameModel.team2Score + 6
                                            , t2mode = AfterTouchdown
                                            , t1mode = Off
                                            , team2Ints = gameModel.team2Ints + 1
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )   

                            else if touchback then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for touchback"
                                            , ballOn = 80
                                            , down = 1
                                            , firstDownMark = 70
                                            , possession = T2
                                            , t2mode = Offense
                                            , t1mode = Defense
                                            , team2Ints = gameModel.team2Ints + 1
                                        }
                                            |> runClock
                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                            , ballOn = returnedTo
                                            , down = 1
                                            , firstDownMark = max (returnedTo - 10) 0
                                            , possession = T2
                                            , t2mode = Offense
                                            , t1mode = Defense
                                            , team2Ints = gameModel.team2Ints + 1
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )  

        T2InterceptionReturnFumbleRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fumble (Roll roll1 roll2 (roll1 + roll2))

                                inEndzone =
                                    gameModel.ballOn > 100
                            in
                            if outcome.to then
                                if inEndzone then
                                    -- touchdown for offense
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " in endzone for Touchdown!"
                                                , ballOn = 98
                                                , possession = T1
                                                , down = 1
                                                , firstDownMark = 100
                                                , team1Score = gameModel.team1Score + 6
                                                , t2mode = Off
                                                , t1mode = AfterTouchdown
                                            }

                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                                else
                                    -- offense takes over
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                                , possession = T1
                                                , down = 1
                                                , firstDownMark = min (gameModel.ballOn + 10) 100
                                                , t2mode = Defense
                                                , t1mode = Offense
                                            }
                                                |> runClock

                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                            else if inEndzone then
                                -- touchback
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ outcome.text ++ " in endzone for Touchback"
                                                , ballOn = 80
                                                , possession = T2
                                                , down = 1
                                                , firstDownMark = 70
                                                , t2mode = Offense
                                                , t1mode = Defense
                                            }
                                                |> runClock

                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                            else
                                -- start from spot
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T2
                                            , down = 1
                                            , firstDownMark = max (gameModel.ballOn - 10) 0
                                            , t2mode = Offense
                                            , t1mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )

        T2PuntReturnRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    puntReturn (Roll roll1 roll2 (roll1 + roll2))

                                returnedTo =
                                    gameModel.ballOn - outcome.gain

                                touchback =
                                    returnedTo > 100

                                touchdown =
                                    returnedTo < 0
                            in
                            -- fumble
                            if outcome.to then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text 
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Random.generate T2PuntReturnFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                )

                            else if touchdown then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ String.fromInt gameModel.ballOn ++ " yards for Touchdown!"
                                            , ballOn = 2
                                            , down = 1
                                            , firstDownMark = 0
                                            , team2Score = gameModel.team2Score + 6
                                            , t2mode = AfterTouchdown
                                            , t1mode = Off
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )
                                

                            else if touchback then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for touchback"
                                            , ballOn = 80
                                            , down = 1
                                            , firstDownMark = 70
                                            , t2mode = Offense
                                            , t1mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                            , ballOn = returnedTo
                                            , down = 1
                                            , firstDownMark = max (returnedTo - 10) 0
                                            , t2mode = Offense
                                            , t1mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )

        T2PuntReturnFumbleRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fumble (Roll roll1 roll2 (roll1 + roll2))

                                inEndzone =
                                    gameModel.ballOn > 100
                            in
                            if outcome.to then
                                if inEndzone then
                                    -- touchdown for kicking team
                                    let
                                        newGameModel =
                                             { gameModel
                                                 | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " in endzone for opponent Touchdown!"
                                                 , ballOn = 98
                                                 , possession = T1
                                                 , down = 1
                                                 , firstDownMark = 100
                                                 , team1Score = gameModel.team1Score + 6
                                                 , t2mode = Off
                                                 , t1mode = AfterTouchdown
                                             }

                                        newGame =
                                             { game | model = newGameModel }

                                        newLobby =
                                             { lobby 
                                                 | gameWrapper = InProgress newGame
                                                 , t1play = None
                                                 , t2play = None
                                             }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                                else
                                    -- kicking team takes over
                                    let
                                        newGameModel =
                                            { gameModel
                                                | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                                , possession = T1
                                                , down = 1
                                                , firstDownMark = min (gameModel.ballOn + 10) 100
                                                , t2mode = Defense
                                                , t1mode = Offense
                                            }
                                                |> runClock

                                        newGame =
                                            { game | model = newGameModel }

                                        newLobby =
                                            { lobby 
                                                | gameWrapper = InProgress newGame
                                                , t1play = None
                                                , t2play = None
                                            }
                                    in
                                    ( { model
                                        | lobbies = Dict.insert lobbyId newLobby model.lobbies  
                                    }
                                    , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                    )

                            else if inEndzone then
                                -- touchback
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " in endzone for Touchback"
                                            , ballOn = 80
                                            , possession = T2
                                            , down = 1
                                            , firstDownMark = 70
                                            , t2mode = Offense
                                            , t1mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- start from spot
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T2
                                            , down = 1
                                            , firstDownMark = gameModel.ballOn - 10
                                            , t2mode = Offense
                                            , t1mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none ) 
                        

        T2BlockedKickReturnRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    interceptionReturn 1 (Roll roll1 roll2 (roll1 + roll2))

                                returnedTo =
                                    gameModel.ballOn - outcome.gain

                                touchdown =
                                    returnedTo < 0
                            in
                            -- fumble - doesn't matter who recovers, defense gets ball at spot of fumble
                            if outcome.to then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T2
                                            , down = 1
                                            , firstDownMark = max (gameModel.ballOn - 10) 0
                                            , t2mode = Offense
                                            , t1mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )       

                            else if touchdown then
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ String.fromInt gameModel.ballOn ++ " yards for Touchdown!"
                                            , ballOn = 2
                                            , down = 1
                                            , firstDownMark = 0
                                            , possession = T2
                                            , team2Score = gameModel.team2Score + 6
                                            , t2mode = AfterTouchdown
                                            , t1mode = Off
                                        }

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )                                

                            else
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ "\n" ++ outcome.text ++ " for " ++ String.fromInt outcome.gain ++ " yards"
                                            , ballOn = returnedTo
                                            , down = 1
                                            , firstDownMark = max (returnedTo - 10) 0
                                            , possession = T2
                                            , t2mode = Offense
                                            , t1mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )

        T2RunPlayFumbleRoll (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                                outcome =
                                    fumble (Roll roll1 roll2 (roll1 + roll2))
                            in
                            if outcome.to then
                                -- defense takes over
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T1
                                            , down = 1
                                            , firstDownMark = min (gameModel.ballOn + 10) 100
                                            , t2mode = Defense
                                            , t1mode = Offense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )                                        

                            else if gameModel.down == 4 then
                                -- turnover on downs
                                let
                                    newGameModel =
                                        { gameModel
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T1
                                            , down = 1
                                            , firstDownMark = min (gameModel.ballOn + 10) 100
                                            , t1mode = Offense
                                            , t2mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                            else
                                -- offense recovers
                                let
                                    newGameModel =
                                        { gameModel 
                                            | textDisplay = gameModel.textDisplay ++ outcome.text ++ " at " ++ String.fromInt (min (100 - gameModel.ballOn) gameModel.ballOn) ++ " yard line"
                                            , possession = T2
                                            , down = gameModel.down + 1
                                            , t2mode = Offense
                                            , t1mode = Defense
                                        }
                                            |> runClock

                                    newGame =
                                        { game | model = newGameModel }

                                    newLobby =
                                        { lobby 
                                            | gameWrapper = InProgress newGame
                                            , t1play = None
                                            , t2play = None
                                        }
                                in
                                ( { model
                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                }
                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                )

                        _ ->
                            ( model, Cmd.none )

        ProcessPlay (lobbyId, (roll1, roll2)) ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    ( model, Cmd.none )

                Just lobby ->
                    case lobby.gameWrapper of
                        InProgress game ->
                            let
                                gameModel = game.model

                            in
                            if lobby.t1play == RunDefense || lobby.t1play == PassDefense || lobby.t1play == NormalDefense then
                                let
                                    defense =
                                        case lobby.t1play of
                                            RunDefense ->
                                                Run

                                            PassDefense ->
                                                Pass

                                            _ ->
                                                Normal
                                in
                                case lobby.t2play of
                                    TrickPlay ->
                                        let
                                            outcome =
                                                trickPlay defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn - outcome.gain

                                            touchdown =
                                                ballTo < 0

                                            firstDown =
                                                ballTo < gameModel.firstDownMark
                                        in  
                                        if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (max gameModel.ballOn 5) ++ " yards for Touchdown!"
                                                         , ballOn = 2
                                                         , down = 1
                                                         , firstDownMark = 0
                                                         , team2Score = gameModel.team2Score + 6
                                                         , t2mode = AfterTouchdown
                                                         , t1mode = Off
                                                         , team2TPUsed = True
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                         , ballOn = ballTo
                                                         , down = 1
                                                         , firstDownMark = max (ballTo - 10) 0
                                                         , t2mode = Offense
                                                         , t1mode = Defense
                                                         , team2TPUsed = True
                                                     }
                                                        |> runClock
                                            
                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )                                            

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , firstDownMark = min (ballTo + 10) 100
                                                        , possession = T1
                                                        , t1mode = Offense
                                                        , t2mode = Defense
                                                        , team2TPUsed = True
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )                                            

                                        else
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = gameModel.down + 1
                                                        , t2mode = Offense
                                                        , t1mode = Defense
                                                        , team2TPUsed = True
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                    EndRun ->
                                        let
                                            outcome =
                                                endRun defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn - outcome.gain

                                            touchdown =
                                                ballTo < 0

                                            firstDown =
                                                ballTo < gameModel.firstDownMark

                                            safety =
                                                ballTo > 100
                                        in
                                        -- fumble
                                        if outcome.to == True then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                                     }                                            

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }                                    
                                            , Random.generate T2RunPlayFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if safety then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards for Safety!"
                                                         , ballOn = 80
                                                         , down = 1
                                                         , firstDownMark = 70
                                                         , team1Score = gameModel.team1Score + 2
                                                         , t2mode = Off
                                                         , t1mode = Off
                                                     }
                                                            |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }                                 
                                            , Random.generate T2FreeKickRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (max gameModel.ballOn 5) ++ " yards for Touchdown!"
                                                         , ballOn = 2
                                                         , down = 1
                                                         , firstDownMark = 0
                                                         , team2Score = gameModel.team2Score + 6
                                                         , t2mode = AfterTouchdown
                                                         , t1mode = Off
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , firstDownMark = max (ballTo - 10) 0
                                                        , t2mode = Offense
                                                        , t1mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , possession = T1
                                                        , firstDownMark = min (ballTo + 10) 100
                                                        , t1mode = Offense
                                                        , t2mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                         , ballOn = ballTo
                                                         , down = gameModel.down + 1
                                                         , t2mode = Offense
                                                         , t1mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                    ShortPass ->
                                        let
                                            outcome =
                                                shortPass defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn - outcome.gain

                                            touchdown =
                                                ballTo < 0

                                            firstDown =
                                                ballTo < gameModel.firstDownMark

                                            safety =
                                                ballTo > 100
                                        in
                                        if outcome.to then
                                            -- interception
                                            let
                                                newGameModel =
                                                     { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                                        , ballOn = ballTo
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T1InterceptionReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if safety then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards for Safety!"
                                                         , ballOn = 80
                                                         , down = 1
                                                         , firstDownMark = 70
                                                         , team1Score = gameModel.team1Score + 2
                                                         , t2mode = Off
                                                         , t1mode = Off
                                                     }
                                                            |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T2FreeKickRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (max gameModel.ballOn 5) ++ " yards for Touchdown!"
                                                         , ballOn = 2
                                                         , down = 1
                                                         , firstDownMark = 0
                                                         , team2Score = gameModel.team2Score + 6
                                                         , t2mode = AfterTouchdown
                                                         , t1mode = Off
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , firstDownMark = max (ballTo - 10) 0
                                                        , t2mode = Offense
                                                        , t1mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , possession = T1
                                                        , firstDownMark = min (ballTo + 10) 100
                                                        , t1mode = Offense
                                                        , t2mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                         , ballOn = ballTo
                                                         , down = gameModel.down + 1
                                                         , t2mode = Offense
                                                         , t1mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            } 
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )
                                            
                                    Bomb ->
                                        let
                                            outcome =
                                                bomb defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn - outcome.gain

                                            touchdown =
                                                ballTo < 0

                                            firstDown =
                                                ballTo < gameModel.firstDownMark

                                            safety =
                                                ballTo > 100
                                        in
                                        if outcome.to then
                                            -- interception
                                            let
                                                newGameModel =
                                                     { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                                        , ballOn = ballTo
                                                     }                                            

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T1InterceptionReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if safety then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards for Safety!"
                                                         , ballOn = 80
                                                         , down = 1
                                                         , firstDownMark = 70
                                                         , team1Score = gameModel.team1Score + 2
                                                         , t2mode = Off
                                                         , t1mode = Off
                                                     }
                                                            |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T2FreeKickRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (max gameModel.ballOn 5) ++ " yards for Touchdown!"
                                                         , ballOn = 2
                                                         , down = 1
                                                         , firstDownMark = 0
                                                         , team2Score = gameModel.team2Score + 6
                                                         , t2mode = AfterTouchdown
                                                         , t1mode = Off
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , firstDownMark = max (ballTo - 10) 0
                                                        , t2mode = Offense
                                                        , t1mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                         , ballOn = ballTo
                                                         , down = 1
                                                         , possession = T1
                                                         , firstDownMark = min (ballTo + 10) 100
                                                         , t1mode = Offense
                                                         , t2mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                             ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                         , ballOn = ballTo
                                                         , down = gameModel.down + 1
                                                         , t2mode = Offense
                                                         , t1mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )                                            

                                    Dive ->
                                        let
                                            outcome =
                                                dive defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn - outcome.gain

                                            touchdown =
                                                ballTo < 0

                                            firstDown =
                                                ballTo < gameModel.firstDownMark

                                            safety =
                                                ballTo > 100
                                        in
                                        -- fumble
                                        if outcome.to == True then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                                     }                                            

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }                                    
                                            , Random.generate T2RunPlayFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if safety then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards for Safety!"
                                                         , ballOn = 80
                                                         , down = 1
                                                         , firstDownMark = 70
                                                         , team1Score = gameModel.team1Score + 2
                                                         , t2mode = Off
                                                         , t1mode = Off
                                                     }
                                                            |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }                                 
                                            , Random.generate T2FreeKickRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (max gameModel.ballOn 5) ++ " yards for Touchdown!"
                                                         , ballOn = 2
                                                         , down = 1
                                                         , firstDownMark = 0
                                                         , team2Score = gameModel.team2Score + 6
                                                         , t2mode = AfterTouchdown
                                                         , t1mode = Off
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , firstDownMark = max (ballTo - 10) 0
                                                        , t2mode = Offense
                                                        , t1mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , possession = T1
                                                        , firstDownMark = min (ballTo + 10) 100
                                                        , t1mode = Offense
                                                        , t2mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                         , ballOn = ballTo
                                                         , down = gameModel.down + 1
                                                         , t2mode = Offense
                                                         , t1mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                    Sneak ->
                                        let
                                            outcome =
                                                if gameModel.ballOn == 0 then
                                                    goalLineSneak defense (Roll roll1 roll2 (roll1 + roll2))

                                                else    
                                                    sneak defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn - outcome.gain

                                            touchdown =
                                                ballTo < 0

                                            firstDown =
                                                ballTo < gameModel.firstDownMark
                                        in
                                        if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (max gameModel.ballOn 5) ++ " yards for Touchdown!"
                                                         , ballOn = 2
                                                         , down = 1
                                                         , firstDownMark = 0
                                                         , team2Score = gameModel.team2Score + 6
                                                         , t2mode = AfterTouchdown
                                                         , t1mode = Off
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , firstDownMark = max (ballTo - 10) 0
                                                        , t2mode = Offense
                                                        , t1mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , possession = T1
                                                        , firstDownMark = min (ballTo + 10) 100
                                                        , t1mode = Offense
                                                        , t2mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                         , ballOn = ballTo
                                                         , down = gameModel.down + 1
                                                         , t2mode = Offense
                                                         , t1mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                    _ ->                            
                                        (model, Cmd.none)

                            else
                                let
                                    defense =
                                        case lobby.t2play of
                                            RunDefense ->
                                                Run

                                            PassDefense ->
                                                Pass

                                            _ ->
                                                Normal
                                in
                                case lobby.t1play of
                                    TrickPlay ->
                                        let
                                            outcome =
                                                trickPlay defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn + outcome.gain

                                            touchdown =
                                                ballTo > 100

                                            firstDown =
                                                ballTo > gameModel.firstDownMark
                                        in
                                        if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (100 - gameModel.ballOn) ++ " yards for Touchdown!"
                                                         , ballOn = 98
                                                         , down = 1
                                                         , firstDownMark = 100
                                                         , team1Score = gameModel.team1Score + 6
                                                         , t1mode = AfterTouchdown
                                                         , t2mode = Off
                                                         , team1TPUsed = True
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , firstDownMark = min (ballTo + 10) 100
                                                        , t1mode = Offense
                                                        , t2mode = Defense
                                                        , team1TPUsed = True
                                                    }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                                let
                                                    newGameModel =
                                                        { gameModel
                                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                            , ballOn = ballTo
                                                            , down = 1
                                                            , possession = T2
                                                            , firstDownMark = max (ballTo - 10) 0
                                                            , t2mode = Offense
                                                            , t1mode = Defense
                                                            , team1TPUsed = True
                                                        }
                                                            |> runClock
    
                                                    newGame =
                                                        { game | model = newGameModel }
    
                                                    newLobby =
                                                        { lobby 
                                                            | gameWrapper = InProgress newGame
                                                            , t1play = None
                                                            , t2play = None
                                                        }
                                                in
                                                ( { model
                                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                                }
                                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                                )                                            

                                        else
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                         , ballOn = ballTo
                                                         , down = gameModel.down + 1
                                                         , t1mode = Offense
                                                         , t2mode = Defense
                                                         , team1TPUsed = True
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                    EndRun ->
                                        let
                                            outcome =
                                                endRun defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn + outcome.gain

                                            touchdown =
                                                ballTo > 100

                                            firstDown =
                                                ballTo > gameModel.firstDownMark

                                            safety =
                                                ballTo < 0
                                        in
                                        -- fumble
                                        if outcome.to then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                                     }                                            

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T1RunPlayFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if safety then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards for Safety!"
                                                         , ballOn = 20
                                                         , down = 1
                                                         , firstDownMark = 30
                                                         , team2Score = gameModel.team2Score + 2
                                                         , t1mode = Off
                                                         , t2mode = Off
                                                     }
                                                            |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T1FreeKickRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (max (100 - gameModel.ballOn) 5) ++ " yards for Touchdown!"
                                                         , ballOn = 98
                                                         , down = 1
                                                         , firstDownMark = 100
                                                         , team1Score = gameModel.team1Score + 6
                                                         , t1mode = AfterTouchdown
                                                         , t2mode = Off
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , firstDownMark = min (ballTo + 10) 100
                                                        , t1mode = Offense
                                                        , t2mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , possession = T2
                                                        , firstDownMark = max (ballTo - 10) 0
                                                        , t2mode = Offense
                                                        , t1mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                         , ballOn = ballTo
                                                         , down = gameModel.down + 1
                                                         , t1mode = Offense
                                                         , t2mode = Defense
                                                     }
                                                         |> runClock

                                                newGame = 
                                                    { game | model = newGameModel }
    
                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            (
                                            { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                    ShortPass ->
                                        let
                                            outcome =
                                                shortPass defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn + outcome.gain

                                            touchdown =
                                                ballTo > 100

                                            firstDown =
                                                ballTo > gameModel.firstDownMark

                                            safety =
                                                ballTo < 0
                                        in
                                        if outcome.to then
                                            -- interception
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                                         , ballOn = ballTo
                                                     }                                            

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T2InterceptionReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if safety then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards for Safety!"
                                                         , ballOn = 20
                                                         , down = 1
                                                         , firstDownMark = 30
                                                         , team2Score = gameModel.team2Score + 2
                                                         , t1mode = Off
                                                         , t2mode = Off
                                                     }
                                                            |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T1FreeKickRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (max (100 - gameModel.ballOn) 5) ++ " yards for Touchdown!"
                                                         , ballOn = 98
                                                         , down = 1
                                                         , firstDownMark = 100
                                                         , team1Score = gameModel.team1Score + 6
                                                         , t1mode = AfterTouchdown
                                                         , t2mode = Off
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                         , ballOn = ballTo
                                                         , down = 1
                                                         , firstDownMark = min (ballTo + 10) 100
                                                         , t1mode = Offense
                                                         , t2mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                                let
                                                    newGameModel =
                                                        { gameModel
                                                            | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                            , ballOn = ballTo
                                                            , down = 1
                                                            , possession = T2
                                                            , firstDownMark = max (ballTo - 10) 0
                                                            , t2mode = Offense
                                                            , t1mode = Defense
                                                        }
                                                            |> runClock

                                                    newGame =
                                                        { game | model = newGameModel }

                                                    newLobby =
                                                        { lobby 
                                                            | gameWrapper = InProgress newGame
                                                            , t1play = None
                                                            , t2play = None
                                                        }
                                                in
                                                ( { model
                                                    | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                                }
                                                , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                                )
                                                

                                        else
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = gameModel.down + 1
                                                        , t1mode = Offense
                                                        , t2mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )
                                                    

                                    Bomb ->
                                        let
                                            outcome =
                                                bomb defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn + outcome.gain

                                            touchdown =
                                                ballTo > 100

                                            firstDown =
                                                ballTo > gameModel.firstDownMark

                                            safety =
                                                ballTo < 0
                                        in
                                        if outcome.to then
                                            -- interception
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                                         , ballOn = ballTo
                                                     }                                            

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T2InterceptionReturnRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if safety then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards for Safety!"
                                                         , ballOn = 20
                                                         , down = 1
                                                         , firstDownMark = 30
                                                         , team2Score = gameModel.team2Score + 2
                                                         , t1mode = Off
                                                         , t2mode = Off
                                                     }
                                                            |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T1FreeKickRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (max (100 - gameModel.ballOn) 5) ++ " yards for Touchdown!"
                                                         , ballOn = 98
                                                         , down = 1
                                                         , firstDownMark = 100
                                                         , team1Score = gameModel.team1Score + 6
                                                         , t1mode = AfterTouchdown
                                                         , t2mode = Off
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                         , ballOn = ballTo
                                                         , down = 1
                                                         , firstDownMark = min (ballTo + 10) 100
                                                         , t1mode = Offense
                                                         , t2mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , possession = T2
                                                        , firstDownMark = max (ballTo - 10) 0
                                                        , t2mode = Offense
                                                        , t1mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )                                                    

                                        else
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                         , ballOn = ballTo
                                                         , down = gameModel.down + 1
                                                         , t1mode = Offense
                                                         , t2mode = Defense
                                                     }
                                                        |> runClock

                                                newGame = 
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                    Dive ->
                                        let
                                            outcome =
                                                dive defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn + outcome.gain

                                            touchdown =
                                                ballTo > 100

                                            firstDown =
                                                ballTo > gameModel.firstDownMark

                                            safety =
                                                ballTo < 0
                                        in
                                        -- fumble
                                        if outcome.to then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text
                                                     }                                            

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T1RunPlayFumbleRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if safety then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards for Safety!"
                                                         , ballOn = 20
                                                         , down = 1
                                                         , firstDownMark = 30
                                                         , team2Score = gameModel.team2Score + 2
                                                         , t1mode = Off
                                                         , t2mode = Off
                                                     }
                                                            |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Random.generate T1FreeKickRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                                            )

                                        else if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt (max (100 - gameModel.ballOn) 5) ++ " yards for Touchdown!"
                                                         , ballOn = 98
                                                         , down = 1
                                                         , firstDownMark = 100
                                                         , team1Score = gameModel.team1Score + 6
                                                         , t1mode = AfterTouchdown
                                                         , t2mode = Off
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                         , ballOn = ballTo
                                                         , down = 1
                                                         , firstDownMark = min (ballTo + 10) 100
                                                         , t1mode = Offense
                                                         , t2mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ({ model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )
                                                

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , possession = T2
                                                        , firstDownMark = max (ballTo - 10) 0
                                                        , t2mode = Offense
                                                        , t1mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )
                                                    

                                        else
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = gameModel.down + 1
                                                        , t1mode = Offense
                                                        , t2mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                        | gameWrapper = InProgress newGame
                                                        , t1play = None
                                                        , t2play = None
                                                    }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )                                                    

                                    Sneak ->
                                        let
                                            outcome =
                                                if gameModel.ballOn == 100 then
                                                    goalLineSneak defense (Roll roll1 roll2 (roll1 + roll2))

                                                else
                                                    sneak defense (Roll roll1 roll2 (roll1 + roll2))

                                            ballTo =
                                                gameModel.ballOn + outcome.gain

                                            touchdown =
                                                ballTo > 100

                                            firstDown =
                                                ballTo > gameModel.firstDownMark
                                        in
                                        if touchdown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards for Touchdown!"
                                                         , ballOn = 98
                                                         , down = 1
                                                         , firstDownMark = 100
                                                         , team1Score = gameModel.team1Score + 6
                                                         , t1mode = AfterTouchdown
                                                         , t2mode = Off
                                                     }

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if firstDown then
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards and first down"
                                                         , ballOn = ballTo
                                                         , down = 1
                                                         , firstDownMark = min (ballTo + 10) 100
                                                         , t1mode = Offense
                                                         , t2mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else if gameModel.down == 4 then
                                            -- turnover on downs
                                            let
                                                newGameModel =
                                                    { gameModel
                                                        | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                        , ballOn = ballTo
                                                        , down = 1
                                                        , possession = T2
                                                        , firstDownMark = max (ballTo - 10) 0
                                                        , t2mode = Offense
                                                        , t1mode = Defense
                                                    }
                                                        |> runClock

                                                newGame =
                                                    { game | model = newGameModel }

                                                newLobby =
                                                    { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                        else
                                            let
                                                newGameModel =
                                                     { gameModel
                                                         | textDisplay = (playTextHeader gameModel) ++ outcome.text ++ String.fromInt outcome.gain ++ " yards"
                                                         , ballOn = ballTo
                                                         , down = gameModel.down + 1
                                                         , t1mode = Offense
                                                         , t2mode = Defense
                                                     }
                                                        |> runClock

                                                newGame =
                                                     { game | model = newGameModel }

                                                newLobby =
                                                     { lobby 
                                                         | gameWrapper = InProgress newGame
                                                         , t1play = None
                                                         , t2play = None
                                                     }
                                            in
                                            ( { model
                                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                            }
                                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                                            )

                                    _ ->                            
                                        (model, Cmd.none)

                        _ ->
                            ( model, Cmd.none )




generateJoinCode : Random.Generator String
generateJoinCode =
    Random.String.string 4 Random.Char.upperCaseLatin

giveNameToPlayerId : String -> PlayerId -> PlayerData -> PlayerData
giveNameToPlayerId name playerId =
    Dict.update playerId
        (\maybePlayer ->
            case maybePlayer of
                Nothing ->
                    Just { id = playerId, displayName = Just name }

                Just player ->
                    Just { player | displayName = Just name }
        )

sendLobbyUpdateToFrontend : Model -> Lobby -> List (Cmd BackendMsg)
sendLobbyUpdateToFrontend model newLobby =
            let
                playerIds =
                    Lobby.getPlayerIds newLobby

                clientIds =
                    playerIds
                        |> List.filterMap (Sessions.clientIdForPlayerId model.sessions)
            in
            clientIds
                |> List.map
                    (\id ->
                        Lamdera.sendToFrontend id (UpdateLobby newLobby)
                    )

runClock : GameModel -> GameModel
runClock model =
    let
        quarterEnded =
            model.playsLeft == 1

        gameOver =
            quarterEnded && model.quarter == 4

        newHalf =
            quarterEnded && model.quarter == 2
    in
    -- if gameOver - display endgame
    if gameOver then
        ( { model
            | playsLeft = 0
            , textDisplay = model.textDisplay ++ "\nGAME OVER!!!"
            , t1mode = Off
            , t2mode = Off
          }
        )

    else
    -- if newHalf - set up 2nd half kickoff
    if
        newHalf
    then
        ( { model
            | playsLeft = playsPerQuarter
            , quarter = 3
            , ballOn = 60
            , down = 1
            , firstDownMark = 50
            , possession = T2
            , textDisplay = model.textDisplay ++ "\n*** End of Half ***"
            , t1mode = Off
            , t2mode = KickOff
          }
        )

    else if quarterEnded then
        ( { model
            | playsLeft = playsPerQuarter
            , quarter = model.quarter + 1
            , textDisplay = model.textDisplay ++ "\n*** End of Quarter *** "
          }
        )

    else
        ( { model
            | playsLeft = model.playsLeft - 1
          }
        )

updateFromFrontend : SessionId -> ClientId -> ToBackend -> Model -> ( Model, Cmd BackendMsg )
updateFromFrontend sessionId clientId msg model =
    let
        noOp =
            ( model, Cmd.none )

        

        sendLobbyPlayerDataUpdate : PlayerData -> Lobby -> List (Cmd BackendMsg)
        sendLobbyPlayerDataUpdate playerData lobby =
            lobby
                |> Lobby.getPlayerIds
                |> List.filterMap (Sessions.clientIdForPlayerId model.sessions)
                |> List.map
                    (\clientIdToUpdate ->
                        Lamdera.sendToFrontend clientIdToUpdate (UpdatePlayerData playerData)
                    )
    in
    case msg of
        NoOpToBackend ->
            ( model, Cmd.none )

        CreateLobby ->
            let
                maybePlayerId =
                    model.sessions
                        |> Dict.get sessionId
                        |> Maybe.map .playerId
            in
            case maybePlayerId of
                Nothing ->
                    noOp

                Just playerId ->
                    let
                        seed1 =
                            model.seed

                        ( joinCode, seed2 ) =
                            Random.step generateJoinCode seed1

                        ( seed3, seed4 ) =
                            Random.step Random.independentSeed seed2

                        lobby =
                            Lobby.create model.lobbyIdNonce joinCode playerId seed3

                        playerData =
                            model.playerData
                                |> scopePlayerDataToLobby lobby

                        sessions =
                            Sessions.updateLobbyId sessionId lobby.id model.sessions
                    in
                    ( { model
                        | lobbies =
                            model.lobbies
                                |> Dict.insert lobby.id lobby
                        , lobbyIdNonce = model.lobbyIdNonce + 1
                        , seed = seed4
                        , sessions = sessions
                      }
                    , Cmd.batch
                        (List.concat
                            [ sendLobbyUpdateToFrontend model lobby
                            , [ Lamdera.sendToFrontend clientId (GoToInGame playerId lobby playerData) ]
                            ]
                        )
                    )


        JoinGame joinCode ->
            let
                maybePlayerId =
                    model.sessions
                        |> Dict.get sessionId
                        |> Maybe.map .playerId
            in
            case maybePlayerId of
                Nothing ->
                    noOp

                Just playerId ->
                    let
                        maybeLobbyId =
                            model.lobbies
                                |> Dict.keys
                                |> List.Extra.find
                                    (\idx ->
                                        case Dict.get idx model.lobbies of
                                            Nothing ->
                                                False

                                            Just game ->
                                                String.toLower game.joinCode == String.toLower joinCode
                                    )
                    in
                    case maybeLobbyId of
                        Nothing ->
                            ( model, Lamdera.sendToFrontend clientId JoinGameFailed )

                        Just lobbyId ->
                            case Dict.get lobbyId model.lobbies of
                                Nothing ->
                                    ( model, Lamdera.sendToFrontend clientId JoinGameFailed )

                                Just lobby ->
                                    case Lobby.addPlayer playerId lobby of
                                        Nothing ->
                                            ( model, Lamdera.sendToFrontend clientId JoinGameFailed )

                                        Just newLobby ->
                                            let
                                                playerData =
                                                    model.playerData
                                                        |> scopePlayerDataToLobby newLobby
                                            in
                                            ( { model
                                                | lobbies = model.lobbies |> Dict.insert lobbyId newLobby
                                                , sessions = Sessions.updateLobbyId sessionId lobbyId model.sessions
                                              }
                                            , Cmd.batch <|
                                                List.concat
                                                    [ sendLobbyUpdateToFrontend model newLobby
                                                    , [ Lamdera.sendToFrontend clientId (GoToInGame playerId lobby playerData) ]
                                                    ]
                                            )

        NamePlayer name ->
            case Sessions.getPlayerIdAndLobbyId sessionId model.sessions of
                Nothing ->
                    noOp

                Just ( playerId, lobbyId ) ->
                    let
                        ( _, _ ) =
                            ( playerId, lobbyId )

                        newPlayerData =
                            model.playerData
                                |> giveNameToPlayerId name playerId

                        maybeLobby =
                            Dict.get lobbyId model.lobbies

                        backendMsg =
                            case maybeLobby of
                                Nothing ->
                                    Cmd.none

                                Just lobby ->
                                    Cmd.batch <|
                                        List.concat
                                            [ sendLobbyPlayerDataUpdate newPlayerData lobby
                                            , sendLobbyUpdateToFrontend model lobby
                                            ]
                    in
                    ( model
                        |> setPlayerData newPlayerData
                    , backendMsg
                    )

        StartGame lobbyId ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    noOp

                Just lobby ->
                    case Lobby.startGame lobby of
                        Ok newLobby ->
                
                            ( { model
                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                              }
                            , Cmd.batch <| sendLobbyUpdateToFrontend model newLobby
                            )

                        Err _ ->
                            noOp

        T1ButtonClick lobbyId play ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    noOp

                Just lobby ->
                    if play == KickAway then
                        (model, Random.generate T1KickOffRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))
                    else if play == Onside then
                        (model, Random.generate T1OnsideRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))
                    else if play == ExtraPoint then
                        (model, Random.generate T1KickPATRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))
                    else if play == FieldGoal then
                        (model, Random.generate T1FieldGoalRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))
                    else if play == Punt then
                        (model, Random.generate T1PuntRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))
                    else if play == TwoPoint then
                        (model, Random.generate T1TwoPointRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))                
                    else if lobby.t2play /= None then
                        let
                            newLobby =
                                { lobby | t1play = play }

                        in  
                        ( { model
                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                          }
                        , Random.generate ProcessPlay (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                        )
                    else
                        let
                            newLobby =
                                { lobby | t1play = play }

                        in  
                        ( { model
                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                          }
                            , Cmd.none
                            )
                     
                    
            
        T2ButtonClick lobbyId play ->
            case Dict.get lobbyId model.lobbies of
                Nothing ->
                    noOp

                Just lobby ->
                    if play == KickAway then
                        (model, Random.generate T2KickOffRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))
                    else if play == Onside then
                        (model, Random.generate T2OnsideRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))
                    else if play == ExtraPoint then
                        (model, Random.generate T2KickPATRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))
                    else if play == FieldGoal then
                        (model, Random.generate T2FieldGoalRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))
                    else if play == Punt then
                        (model, Random.generate T2PuntRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6))))
                    else if play == TwoPoint then
                        (model, Random.generate T2TwoPointRoll (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))) 
                    else if lobby.t1play /= None then
                        let
                            newLobby =
                                { lobby | t2play = play }

                        in  
                        ( { model
                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                          }
                        , Random.generate ProcessPlay (Random.pair (Random.constant lobbyId) (Random.pair (Random.int 1 6) (Random.int 1 6)))
                        )
                    else
                        let
                            newLobby =
                                { lobby | t2play = play }

                        in  
                        ( { model
                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                          }
                            , Cmd.none
                            )

        ExitLobby ->
            case Sessions.getPlayerIdAndLobbyId sessionId model.sessions of
                Nothing ->
                    noOp

                Just ( playerId, lobbyId ) ->
                    case Dict.get lobbyId model.lobbies of
                        Nothing ->
                            noOp

                        Just lobby ->
                            let
                                newLobby =
                                    Lobby.removePlayer playerId lobby

                                newSessions =
                                    model.sessions
                                        |> Sessions.exitLobby sessionId
                            in
                            ( { model
                                | lobbies = Dict.insert lobbyId newLobby model.lobbies
                                , sessions = newSessions
                              }
                            , Cmd.none
                            )


subscriptions : Model -> Sub BackendMsg
subscriptions _ =
    Sub.batch
        [ Lamdera.onConnect HandleConnect
        , Lamdera.onDisconnect HandleDisconnect
        ]