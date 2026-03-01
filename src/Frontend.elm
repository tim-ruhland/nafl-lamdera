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
import Lobby exposing (GameWrapper(..))
import TheGame exposing (TheGame, Team(..), GameMode(..), playsPerQuarter )   
import Color exposing (..)
import Plays exposing (..)


type alias Model =
    FrontendModel

fieldWidth : Int
fieldWidth = 360

fieldHeight : Int
fieldHeight = 160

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

setLocalT1ModeOff : Model -> Model
setLocalT1ModeOff model =
    case model.state of
        InGame inGameState ->
            case inGameState.lobby.gameWrapper of
                InProgress game ->
                    let
                        gameModel = game.model

                        lobby = inGameState.lobby
                        newGame = { game | model = { gameModel | t1mode = Off } }

                        newLobby = { lobby | gameWrapper = InProgress newGame }   
                    in
                    ( { model | state = InGame { inGameState | lobby = newLobby } })
            
                _ ->
                    ( model )

        _ ->
            ( model )

setLocalT2ModeOff : Model -> Model
setLocalT2ModeOff model =
    case model.state of
        InGame inGameState ->
            case inGameState.lobby.gameWrapper of
                InProgress game ->
                    let
                        gameModel = game.model

                        lobby = inGameState.lobby
                        newGame = { game | model = { gameModel | t2mode = Off } }
                        newLobby = { lobby | gameWrapper = InProgress newGame }   
                    in
                    ( { model | state = InGame { inGameState | lobby = newLobby } })
            
                _ ->
                    ( model )

        _ ->
            ( model )

getPlayerId : Model -> Maybe PlayerId
getPlayerId model =
    case model.state of
        Unconnected ->
            Nothing

        MainMenu { id } ->
            Just id

        InGame { id } ->
            Just id

update : FrontendMsg -> Model -> ( Model, Cmd FrontendMsg )
update msg model =
    let
        updateMainMenu =
            createMainMenuUpdate model

        updateInGame =
            createInGameUpdate model

        id =
            case model.state of
                MainMenu mainMenuState ->
                    mainMenuState.id

                InGame inGameState ->
                    inGameState.id

                Unconnected ->
                    -1

        hostId =
            case model.state of
                InGame inGameState ->
                    inGameState.lobby.host

                _ ->
                    -1

        lobbyId =
            case model.state of
                InGame inGameState ->
                    inGameState.lobby.id

                _ ->
                    0

        t1mode = 
            case model.state of
                InGame inGameState ->
                    case inGameState.lobby.gameWrapper of
                        InProgress game ->
                            game.model.t1mode

                        _ ->
                            Off

                _ ->
                    Off
        t2mode = 
            case model.state of
                InGame inGameState ->
                    case inGameState.lobby.gameWrapper of
                        InProgress game ->
                            game.model.t2mode

                        _ ->
                            Off

                _ ->
                    Off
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

        ChooseP1 choice ->
            if id == hostId then
                case t1mode of
                    KickOff ->
                        case choice of
                            KickAway ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId KickAway))
                            _ ->
                            -- onside kick
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId Onside))

                    Offense ->
                        case choice of
                            Punt ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId Punt))

                            Dive ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId Dive))

                            EndRun ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId EndRun))

                            ShortPass ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId ShortPass))

                            Bomb ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId Bomb))

                            TrickPlay ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId TrickPlay))

                            Sneak ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId Sneak))

                            FieldGoal ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId FieldGoal))

                            _ ->
                                ( model, Cmd.none )

                    AfterTouchdown ->
                        case choice of
                            ExtraPoint ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId ExtraPoint))

                            TwoPoint ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId TwoPoint))

                            _ ->
                                ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )
            else
                case t2mode of
                    KickOff ->
                        case choice of
                            KickAway ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId KickAway))
                            _ ->
                            -- onside kick
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId Onside))

                    Offense ->
                        case choice of
                            Punt ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId Punt))

                            Dive ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId Dive))

                            EndRun ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId EndRun))

                            ShortPass ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId ShortPass))

                            Bomb ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId Bomb))
                                
                            TrickPlay ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId TrickPlay))

                            Sneak ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId Sneak))

                            FieldGoal ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId FieldGoal))

                            _ ->
                                ( model, Cmd.none )

                    AfterTouchdown ->
                        case choice of
                            ExtraPoint ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId ExtraPoint))

                            TwoPoint ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId TwoPoint))

                            _ ->
                                ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        ChooseP2 choice ->
            if id == hostId then  
                case t1mode of
                    Defense ->
                        case choice of
                            RunDefense ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId RunDefense))

                            PassDefense ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId PassDefense))

                            NormalDefense ->
                                (setLocalT1ModeOff model, Lamdera.sendToBackend (T1ButtonClick lobbyId NormalDefense))

                            _ ->
                                ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )
            else
                case t2mode of
                    Defense ->
                        case choice of
                            RunDefense ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId RunDefense))

                            PassDefense ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId PassDefense))

                            NormalDefense ->
                                (setLocalT2ModeOff model, Lamdera.sendToBackend (T2ButtonClick lobbyId NormalDefense))

                            _ ->
                                ( model, Cmd.none )

                    _ ->
                        ( model, Cmd.none )

        ReturnToMainMenu ->
            case getPlayerId model of
                Nothing ->
                    ( model, Cmd.none )

                Just playerId ->
                    ( { model
                        | state =
                            MainMenu
                                { id = playerId
                                , joinCode = ""
                                , joinCodeIsInvalid = False
                                , formSubmitted = False
                                }
                      }
                    , Lamdera.sendToBackend ExitLobby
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

viewMultilineBoldFirst : String -> Element msg
viewMultilineBoldFirst input =
    let
        lines =
            String.lines input
    in
    case lines of
        [] ->
            Element.none

        first :: rest ->
            column [ Element.spacing 8 ] -- Space between the lines
                [ el [ Font.bold ] (text first)
                , -- Remaining lines each on their own line
                  column [ Element.spacing 4 ] 
                    (List.map text rest)
                ]

fieldCanvas : TheGame -> Element msg
fieldCanvas game =
    row
        [ width (px fieldWidth)
        , height (px fieldHeight)
        , Background.color fieldGreen
        , Border.width 2
        , Border.color white
        , clip
        , inFront (numbersOverlay)
        , inFront (scrimmageOverlay game)
        ]
        [ -- Endzone Left
          endZone "TEAM 1"
        , -- Playing Field Area (100 yards)
          playingField
        , -- Endzone Right
          endZone "TEAM 2"
        ]



-- Helper: Create a single yardage number label
yardageLabelElement : Int -> Element msg
yardageLabelElement index =
    -- Calculate the yard value (10, 20...50...10)
    let
        yardValue = if index <= 5 then index * 10 else (10 - index) * 10
    in
    el 
        [ width (px 30) -- Each number box is 10 yards (30px) wide
        , centerX
        , Font.color (rgb255 255 255 255)
        , Font.size 14
        , Font.bold
        ] 
        (text (String.fromInt yardValue))


-- FIELD LAYOUT
playingField =
    row [ width (px 300), height fill ] (List.repeat 10 yardSegment)

yardSegment =
    el [ width (px 30), height fill, Border.widthEach { right = 1, left = 0, top = 0, bottom = 0 }, Border.color (rgba 255 255 255 0.3) ] none


-- YARD NUMBERS OVERLAY
numbersOverlay =
    -- Starts at 30px (first 10-yard line) and adds a label every 30px
    row [ width fill, height fill, paddingEach { left = 30, right = 30, top = 0, bottom = 0 } ]
        (List.map numberMarker (List.range 1 9))

numberMarker index =
    let
        -- Yard numbers: 10, 20, 30, 40, 50, 40, 30, 20, 10
        yardValue = if index <= 5 then index * 10 else (10 - index) * 10
    in
    el [ width (px 30), height fill ] <|
        -- moveRight centers the ~20px wide text block on the 1px line
        el [ alignRight, centerY, moveRight 6, Font.color (rgba 255 255 255 0.7), Font.size 12, Font.bold ] 
           (text (String.fromInt yardValue))

-- CORRECTED SCRIMMAGE OVERLAY
-- We use separate 'el' containers for each line to ensure they don't stack horizontally
scrimmageOverlay : TheGame -> Element msg
scrimmageOverlay game =
    let
        -- Formula: 30px (Endzone) + (Yard * 3px scale)
        calcX yard = toFloat (30 + (yard * 3))
    in
    el
        [ width (px 360)
        , height fill
        , inFront (el [ moveRight (calcX game.model.ballOn), height fill, width (px 2), Background.color (rgb255 0 100 255) ] none)
        , inFront (el [ moveRight (calcX game.model.firstDownMark), height fill, width (px 2), Background.color (rgb255 255 255 0) ] none)
        ]
        none

-- End Zones are 30px wide (10 yards)
endZone name =
    el
        [ width (px 30)
        , height fill
        , Background.color endzoneColor 
        , Border.widthEach { bottom = 0, left = 1, right = 1, top = 0 }
        , Border.color (rgb255 255 255 255)
        ]
        (el [ centerX, centerY, rotate (pi / 2), Font.color (white), Font.bold ] (text name))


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

timeLeftInQuarter2 : Int -> String
timeLeftInQuarter2 playsLeft =
    let
        secondsLeft =
            ((900 // playsPerQuarter) * playsLeft)

        minutesLeft =
            secondsLeft // 60

        seconds = modBy 60 secondsLeft
    in
    String.fromInt minutesLeft ++ " : " ++ ( seconds |> String.fromInt |> String.padLeft 2 '0' )   
    --String.fromInt playsLeft ++ " : 00"

buttonsList : InGameState -> TheGame -> List (Element FrontendMsg)
buttonsList inGameState game =
    if inGameState.id == inGameState.lobby.host then
        case game.model.t1mode of
            KickOff ->
                [ kickAwayButton, onsideKickButton ]

            Offense ->
                -- include trickPlay if not used
                -- include fieldGoal only if in range
                -- include bomb only if more than 25 yards+ from endzone
                let
                    buttons =
                        [ diveButton, endRunButton, shortPassButton, sneakButton, puntButton ]

                    buttonsWithBomb =
                        if game.model.ballOn < 75 then
                            buttons ++ [ bombButton ]

                        else
                            buttons

                    buttonsWithTP =
                        if not game.model.team1TPUsed then
                            buttonsWithBomb ++ [ trickPlayButton ]

                        else
                            buttonsWithBomb
                in
                if game.model.ballOn >= 40 then
                    let
                        fgpct =
                            String.fromFloat (fieldGoalPct (100 - game.model.ballOn))
                    in
                    buttonsWithTP ++ [ fieldGoalButton fgpct ]

                else
                    buttonsWithTP

            Defense ->
                [ passDefenseButton, normalDefenseButton, runDefenseButton ]

            AfterTouchdown ->
                [ extraPointButton, twoPointConversionButton ]

            _ ->
                []
    else
        case game.model.t2mode of
            KickOff ->
                [ kickAwayButton, onsideKickButton ]

            Offense ->
                -- include trickPlay if not used
                -- include fieldGoal only if in range
                -- include bomb only if more than 25 yards+ from endzone
                let
                    buttons =
                        [ diveButton, endRunButton, shortPassButton, sneakButton, puntButton ]

                    buttonsWithBomb =
                        if game.model.ballOn > 25 then
                            buttons ++ [ bombButton ]

                        else
                            buttons

                    buttonsWithTP =
                        if not game.model.team2TPUsed then
                            buttonsWithBomb ++ [ trickPlayButton ]

                        else
                            buttonsWithBomb
                in
                if game.model.ballOn <= 60 then
                    let
                        fgpct =
                            String.fromFloat (fieldGoalPct (game.model.ballOn))
                    in
                    buttonsWithTP ++ [ fieldGoalButton fgpct ]

                else
                    buttonsWithTP

            Defense ->
                [ passDefenseButton, normalDefenseButton, runDefenseButton ]

            AfterTouchdown ->
                [ extraPointButton, twoPointConversionButton ]

            _ ->
                []

buttonAttributesList : List (Attribute msg)
buttonAttributesList =
    [ padding 10
    , Border.width 3
    , Border.rounded 6
    , Border.color Color.blue
    , Background.color Color.lightBlue
    , Font.variant Font.smallCaps

    -- The order of mouseDown/mouseOver can be significant when changing
    -- the same attribute in both
    , mouseDown
        [ Background.color Color.blue
        , Border.color Color.blue
        , Font.color Color.white
        ]
    , mouseOver
        [ Background.color Color.white
        , Border.color Color.lightGrey
        ]
    ]

kickAwayButton : Element FrontendMsg
kickAwayButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 KickAway), label = text "Kick Away" }


onsideKickButton : Element FrontendMsg
onsideKickButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 Onside), label = text "Onside Kick" }

runDefenseButton : Element FrontendMsg
runDefenseButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP2 RunDefense), label = text "Run" }


passDefenseButton : Element FrontendMsg
passDefenseButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP2 PassDefense), label = text "Pass" }


normalDefenseButton : Element FrontendMsg
normalDefenseButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP2 NormalDefense), label = text "Normal" }


diveButton : Element FrontendMsg
diveButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 Dive), label = text "Dive" }


endRunButton : Element FrontendMsg
endRunButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 EndRun), label = text "End Run" }


shortPassButton : Element FrontendMsg
shortPassButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 ShortPass), label = text "Short Pass" }


bombButton : Element FrontendMsg
bombButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 Bomb), label = text "Bomb" }


trickPlayButton : Element FrontendMsg
trickPlayButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 TrickPlay), label = text "Trick Play" }


sneakButton : Element FrontendMsg
sneakButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 Sneak), label = text "QB Sneak" }


fieldGoalButton : String -> Element FrontendMsg
fieldGoalButton pct =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 FieldGoal), label = text ("Field Goal " ++ pct) }


puntButton : Element FrontendMsg
puntButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 Punt), label = text "Punt" }


extraPointButton : Element FrontendMsg
extraPointButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 ExtraPoint), label = text "Kick Extra Point" }


twoPointConversionButton : Element FrontendMsg
twoPointConversionButton =
    Input.button
        buttonAttributesList
        { onPress = Just (ChooseP1 TwoPoint), label = text "Two Point Conversion" }

leaveGameButton : Element FrontendMsg
leaveGameButton =
    Input.button
        buttonAttributesList
        { onPress = Just ReturnToMainMenu, label = text "Exit" }

renderTheGame : InGameState -> TheGame -> Element FrontendMsg
renderTheGame inGameState game =
    -- text ("Game in progress... for player " ++ String.fromInt inGameState.id)
    let
        team1Possession =
            if game.model.possession == T1 then
                "🏈"

            else
                ""

        team2Possession =
            if game.model.possession == T2 then
                "🏈"

            else
                ""

        ballOnDisplay =
            if game.model.ballOn == 50 then
                "50"

            else if game.model.ballOn < 50 then
                "T1 " ++ String.fromInt game.model.ballOn

            else
                "T2 " ++ String.fromInt (100 - game.model.ballOn)

        togo =
            abs (game.model.firstDownMark - game.model.ballOn)

        togoDisplay =
            if togo == 0 then
                "inches"

            else
                String.fromInt togo
    in
    --layout [ width fill, height fill, padding 50 ] <|
    column [ centerX, centerY ] <|
        [ row
            [ height (px 60)
            , width (px 480)
            , Background.color Color.sboard
            , Border.color Color.white
            , Border.solid
            , Border.widthEach { bottom = 5, top = 0, left = 0, right = 0 }
            ]
            [ el
                [ Font.size 40
                , centerX
                , Font.color Color.white
                ]
                (text "NAFL 🏈 FIELD")
            ]
        , row
            [ height (px 120)
            , width (px 480)
            , Background.color Color.sboard
            , Border.color Color.white
            , Border.solid
            , Border.widthEach { bottom = 5, top = 0, left = 0, right = 0 }
            ]
            [ column [ paddingEach { left = 10, top = 0, bottom = 0, right = 0 } ]
                [ el
                    [ Font.size 20
                    , Font.color Color.white
                    ]
                    (text "TEAM 1")
                , el
                    [ Font.size 50
                    , Font.color Color.yellow
                    , Background.color Color.black
                    , centerX
                    ]
                    (text (String.fromInt game.model.team1Score))
                ]
            , column [ paddingEach { left = 0, top = 0, bottom = 0, right = 10 } ] [ text team1Possession ]
            , column
                [ Border.color Color.white
                , Border.solid
                , Border.width 3
                , padding 10
                , centerX
                ]
                [ el
                    [ Font.size 60
                    , Font.color Color.yellow
                    , Background.color Color.black
                    ]
                    (text (timeLeftInQuarter2 game.model.playsLeft))
                ]
            , column
                [ paddingEach { left = 10, top = 0, bottom = 0, right = 10 }
                , alignRight
                ]
                [ el
                    [ Font.size 20
                    , Font.color Color.white
                    ]
                    (text "TEAM 2")
                , el
                    [ Font.size 50
                    , Font.color Color.yellow
                    , Background.color Color.black
                    , centerX
                    ]
                    (text (String.fromInt game.model.team2Score))
                ]
            , column [ paddingEach { left = 0, top = 0, bottom = 0, right = 20 } ] [ text team2Possession ]
            ]
        , row
            [ height (px 80)
            , width (px 480)
            , Background.color Color.sboard
            , Font.color Color.white
            , Font.size 20
            ]
            [ column
                [ width (fillPortion 1) ]
                [ el [ centerX ] (text "DOWN")
                , el
                    [ Font.color Color.yellow
                    , Background.color Color.black
                    , Font.size 40
                    , centerX
                    ]
                    (text (String.fromInt game.model.down))
                ]
            , column [ width (fillPortion 1) ]
                [ el [ centerX ] (text "BALL ON")
                , el
                    [ Font.color Color.yellow
                    , Background.color Color.black
                    , Font.size 40
                    , centerX
                    ]
                    (text ballOnDisplay)
                ]
            , column [ width (fillPortion 1) ]
                [ el [ centerX ] (text "TO GO")
                , el
                    [ Font.color Color.yellow
                    , Background.color Color.black
                    , Font.size 40
                    , centerX
                    ]
                    (text togoDisplay)
                ]
            , column [ width (fillPortion 1) ]
                [ el [ centerX ] (text "QTR")
                , el
                    [ Font.color Color.yellow
                    , Background.color Color.black
                    , Font.size 40
                    , centerX
                    ]
                    (text (String.fromInt game.model.quarter))
                ]
            ]
        , row [ centerX ] [(fieldCanvas game)]
        , row
            [ height (px 120)
            , width (px 480)
            , paddingXY 0 10
            , Background.color Color.white
            , Font.color Color.black
            , Font.size 20
            , clipY
            , scrollbarY
            ]
            [ paragraph [ alignTop ] [ viewMultilineBoldFirst game.model.textDisplay ]
            ]
        , wrappedRow
                [ width (px 480)
                , spaceEvenly
                ]
                (buttonsList inGameState game)
        ]


view : Model -> Browser.Document FrontendMsg
view model =
    { title = "NAFL Football"
    , body =
        [layout [ width fill, height fill ] <|
            column [ centerX, centerY, spacing 16 ] <|
               [ row [] [ el [Font.bold, Font.size 40, Font.color (rgb255 0 0 255)] (text "NAFL Football  ")
                        , leaveGameButton
                        ] 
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
                                        row [ Font.size 18 ] [ el [] (text "Game not started ") ] -- text-lg
                                        
                                        -- Join Code
                                        , text ("Join Code: " ++ lobby.joinCode)
                                        
                                        -- Players List
                                        , column [ spacing 8 ]
                                            ( text "Players:"
                                            :: (playerIds |> List.map (viewPlayerName))
                                            )

                                        -- Start Button
                                        , if id == lobby.host then
                                            Input.button 
                                                [ Background.color (rgb255 100 100 255) -- btn-primary
                                                , Font.color (rgb255 255 255 255)
                                                , paddingXY 20 10
                                                , Border.rounded 4
                                                ]
                                                { onPress = Just HandleStartGameClick
                                                , label = text "Start game"
                                                }
                                        else
                                            text ("Waiting for host to start the game")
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
                                renderTheGame inGameState game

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