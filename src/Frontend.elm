module Frontend exposing (..)

import Browser exposing (UrlRequest(..))
import Browser.Navigation as Nav
import Element exposing (..)
import Element.Background as Background
import Element.Border as Border
import Element.Font as Font
import Element.Input as Input
import Lamdera
import Types exposing (..)
import Url
import Player exposing (PlayerId)
import Dict
import Lobby


type alias Model =
    FrontendModel


app =
    Lamdera.frontend
        { init = init
        , onUrlRequest = UrlClicked
        , onUrlChange = UrlChanged
        , update = update
        , updateFromBackend = updateFromBackend
        , subscriptions = \_ -> Sub.none
        , view = view
        }


init : Url.Url -> Nav.Key -> ( Model, Cmd FrontendMsg )
init _ key =
    ( { key = key
      , state = Unconnected
      }
    , Cmd.none
    )

createMainMenuUpdate : Model -> (MainMenuState -> ( MainMenuState, Cmd FrontendMsg )) -> ( Model, Cmd FrontendMsg )
createMainMenuUpdate model updateFn =
    case model.state of
        MainMenu mainMenuState ->
            let
                ( newMainMenuState, cmd ) =
                    updateFn mainMenuState
            in
            ( { model | state = MainMenu newMainMenuState }, cmd )

        _ ->
            ( model, Cmd.none )

createInGameUpdate : Model -> (InGameState -> ( InGameState, Cmd FrontendMsg )) -> ( Model, Cmd FrontendMsg )
createInGameUpdate model updateFn =
    case model.state of
        InGame inGameState ->
            let
                ( newInGameState, cmd ) =
                    updateFn inGameState
            in
            ( { model | state = InGame newInGameState }, cmd )

        _ ->
            ( model, Cmd.none )

update : FrontendMsg -> Model -> ( Model, Cmd FrontendMsg )
update msg model =
    let
        updateMainMenu =
            createMainMenuUpdate model

        updateInGame =
            createInGameUpdate model
    in
    case msg of
        UrlClicked urlRequest ->
            case urlRequest of
                Internal url ->
                    ( model
                    , Nav.pushUrl model.key (Url.toString url)
                    )

                External url ->
                    ( model
                    , Nav.load url
                    )

        UrlChanged _ ->
            ( model, Cmd.none )

        NoOpFrontendMsg ->
            ( model, Cmd.none )

        HandleJoinCodeInput newJoinCode ->
            updateMainMenu
                (\mainMenuState ->
                    ( { mainMenuState
                        | joinCode = newJoinCode
                        , joinCodeIsInvalid = False
                      }
                    , Cmd.none
                    )
                )

        HandleJoinCodeSubmit ->
            updateMainMenu
                (\mainMenuState ->
                    ( { mainMenuState | joinCodeIsInvalid = False, formSubmitted = True }
                    , Lamdera.sendToBackend (JoinGame mainMenuState.joinCode)
                    )
                )

        HandleCreateGameButtonClick ->
            updateMainMenu
                (\mainMenuState ->
                    ( { mainMenuState | joinCode = "", joinCodeIsInvalid = False, formSubmitted = True }
                    , Lamdera.sendToBackend CreateLobby
                    )
                )

        HandleNameInput newName ->
            updateInGame
                (\inGameState ->
                    ( { inGameState | nameInput = newName }, Cmd.none )
                )

        HandleNameSubmit ->
            updateInGame
                (\inGameState ->
                    ( inGameState, Lamdera.sendToBackend (NamePlayer inGameState.nameInput) )
                )

        HandleStartGameClick ->
            updateInGame
                (\inGameState ->
                    ( inGameState, Lamdera.sendToBackend (StartGame inGameState.lobby.id) )
                )

updateFromBackend : ToFrontend -> Model -> ( Model, Cmd FrontendMsg )
updateFromBackend msg model =
    let
        updateMainMenu =
            createMainMenuUpdate model
            
        updateInGame =
            createInGameUpdate model
    in
    case msg of
        NoOpToFrontend ->
            ( model, Cmd.none )

        GoToMainMenu playerId ->
            ( { model
                | state =
                    MainMenu
                        { id = playerId
                        , joinCode = ""
                        , joinCodeIsInvalid = False
                        , formSubmitted = False
                        }
              }
            , Cmd.none
            )

        GoToInGame playerId lobby playerData ->
            ( { model
                | state =
                    InGame
                        { id = playerId
                        , lobby = lobby
                        , playerData = playerData
                        , nameInput = "Joe"
                        }
              }
            , Cmd.none
            )

        UpdatePlayerData newPlayerData ->
            updateInGame
                (\inGameState ->
                    ( { inGameState
                        | playerData = newPlayerData
                      }
                    , Cmd.none
                    )
                )

        UpdateLobby newLobby ->
            updateInGame
                (\inGameState ->
                    ( { inGameState
                        | lobby = newLobby
                      }
                    , Cmd.none
                    )
                )

        JoinGameFailed ->
            updateMainMenu
                (\mainMenuState ->
                    ( { mainMenuState
                        | joinCodeIsInvalid = True
                        , formSubmitted = False
                      }
                    , Cmd.none
                    )
                )


view : Model -> Browser.Document FrontendMsg
view model =
    { title = "NAFL Football"
    , body =
        [layout [ width fill, height fill ] <|
            column [ centerX, centerY, spacing 16 ] <|
               [ el [Font.bold, Font.size 64, Font.color (rgb255 0 0 255)] (text "NAFL Football") 
               , case model.state of
                    Unconnected ->
                        text "connecting..."

                    MainMenu { joinCode, joinCodeIsInvalid, formSubmitted } ->
                        if not formSubmitted then
                            
                            column 
                            [ spacing 8          -- Equivalent to space-y-2 (8px)
                            , centerX            -- Equivalent to items-center
                            ]
                            [ -- Join Code Input Group
                            el [centerX, Font.semiBold, Font.size 24] (text "Join a game")
                            , Input.text 
                                [ Border.width 1
                                , Border.color (rgb255 100 100 255) -- input-primary color
                                , Border.rounded 4
                                ]
                                { onChange = HandleJoinCodeInput
                                , text = joinCode
                                , placeholder = Nothing
                                , label = Input.labelAbove [ Font.size 16 ] (text "Join code")
                                }
                            -- Validation Message
                            , el 
                                [ Font.color (rgb255 255 165 0) -- text-warning
                                , if joinCodeIsInvalid then alpha 1 else alpha 0 -- toggle visibility
                                ] 
                                (text "Join code was incorrect")

                            -- Submit Button
                            , Input.button 
                                [ centerX
                                , Background.color (rgb255 100 100 255)
                                , Font.color (rgb255 255 255 255)
                                , paddingXY 20 10
                                , Border.rounded 4
                                ]
                                { onPress = Just HandleJoinCodeSubmit
                                , label = text "Join"
                                }
                            , row [ width fill, spacing 16 ]
                                [ el [ width fill, height (px 1), Background.color (rgb255 200 200 200) ] none -- before:bg-neutral
                                , el [ Font.size 14, Font.color (rgb255 50 50 50) ] (text "OR")
                                , el [ width fill, height (px 1), Background.color (rgb255 200 200 200) ] none -- after:bg-neutral
                                ]
                            , Input.button 
                                [ centerX
                                , paddingXY 24 12
                                , Border.rounded 8
                                , Background.color (rgb255 0 200 200) -- btn-accent color
                                , Font.color (rgb255 255 255 255)
                                , Font.bold
                                , mouseOver [ Background.color (rgb255 0 170 170) ] -- subtle hover effect
                                ]
                                { onPress = Just HandleCreateGameButtonClick
                                , label = text "Create game"
                                }
                            ]
                        else
                            -- Trying to connect to new or existing game
                                text "Connecting to game"

                    InGame inGameState ->
                        let
                                { lobby, id, playerData, nameInput } =
                                    inGameState

                                viewPlayerName : PlayerId -> Element msg
                                viewPlayerName playerId =
                                    let
                                        displayName =
                                            Dict.get playerId playerData
                                                |> Maybe.andThen .displayName
                                                |> Maybe.withDefault "Anonymous"
                                    in
                                    el [] (text displayName)

                            in
                            case lobby.gameWrapper of
                                Lobby.NotStarted playerIds ->
                                    if Dict.member id playerData then
                                        -- Show game
                                        column 
                                            [ centerX
                                            , centerY        -- Equivalent to justify-center in a full-height container
                                            , spacing 16     -- Equivalent to space-y-4 (16px)
                                            ]
                                            [ -- Title
                                            el [ Font.size 18 ] (text "Game not started") -- text-lg
                                            
                                            -- Join Code
                                            , text ("Join Code: " ++ lobby.joinCode)
                                            
                                            -- Players List
                                            , column [ spacing 8 ]
                                                ( text "Players:"
                                                :: (playerIds |> List.map (viewPlayerName))
                                                )

                                            -- Start Button
                                            , Input.button 
                                                [ Background.color (rgb255 100 100 255) -- btn-primary
                                                , Font.color (rgb255 255 255 255)
                                                , paddingXY 20 10
                                                , Border.rounded 4
                                                ]
                                                { onPress = Just HandleStartGameClick
                                                , label = text "Start game"
                                                }
                                            ]
                                    else
                                        -- Show player naming screen
                                        column 
                                            [ centerX            -- Centers column horizontally
                                            , centerY            -- Equivalent to justify-center
                                            , spacing 16         -- Equivalent to space-y-4
                                            ]
                                            [ -- "My name is" label
                                            el [ centerX ] (text "My name is")
                                            
                                            -- Input Field
                                            , Input.text 
                                                [ Border.width 1
                                                , Border.color (rgb255 100 100 255) -- input-primary
                                                , Border.rounded 4
                                                , width (px 250)
                                                ]
                                                { onChange = HandleNameInput
                                                , text = nameInput
                                                , placeholder = Nothing
                                                , label = Input.labelHidden "Name"
                                                }

                                             -- Submit Button
                                            , Input.button 
                                                [ centerX
                                                , paddingXY 20 10
                                                , Background.color (rgb255 100 100 255) -- btn-primary
                                                , Font.color (rgb255 255 255 255)
                                                , Border.rounded 4
                                                ]
                                                { onPress = Just HandleNameSubmit
                                                , label = text "Submit"
                                                }
                                            ]

                                Lobby.InProgress game ->
                                    -- Show in-game view
                                    text "Game in progress..."
                                    -- renderTheGame inGameState game

                                Lobby.Finished players ->
                                    -- Show game finished view
                                    column 
                                        [ centerX
                                        , centerY        -- Equivalent to justify-center in a full-height container
                                        , spacing 16     -- Equivalent to space-y-4 (16px)
                                        ]                   
                                        [ el [ Font.size 18 ] (text "Game over!") -- text-lg
                                        , el [ Font.size 16 ] (text "Final Scores:") -- text-base
                                        ]                              
    
               ]
        ]
    }