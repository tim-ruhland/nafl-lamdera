module Lobby exposing (..)




import Player exposing (PlayerId)
import Random
import TheGame exposing (TheGame, GameSummary)
import Plays exposing (Play (..))


type alias LobbyId =
    Int


type GameWrapper
    = NotStarted (List PlayerId)
    | InProgress TheGame
    | Finished GameSummary


type alias Lobby =
    { id : LobbyId
    , host: PlayerId
    , t1play : Play
    , t2play : Play
    , joinCode : String -- the code that players can use to join the game
    , gameWrapper : GameWrapper
    }


create : LobbyId -> String -> PlayerId -> Random.Seed -> Lobby
create lobbyId joinCode playerId _ =
    { id = lobbyId
    , host = playerId
    , t1play = None
    , t2play = None
    , joinCode = joinCode
    , gameWrapper = NotStarted [ playerId ]
    }

removePlayer : PlayerId -> Lobby -> Lobby
removePlayer removedPlayerId lobby =
    { lobby
        | gameWrapper =
            case lobby.gameWrapper of
                NotStarted playerIds ->
                    NotStarted (List.filter ((/=) removedPlayerId) playerIds)

                InProgress game ->
                    let
                        newGame = 
                            TheGame.removePlayer removedPlayerId game
                    in
                    InProgress newGame

                Finished players ->
                    let
                        newPlayers : GameSummary
                        newPlayers =
                            players
                                |> List.filter
                                    (\player ->
                                        player.id /= removedPlayerId
                                    )
                    in
                    Finished newPlayers
    }




getPlayerIds : Lobby -> List PlayerId
getPlayerIds lobby =    
    case lobby.gameWrapper of
        NotStarted playerIds ->
            playerIds

        InProgress game ->
            TheGame.getPlayers game
                

        Finished players ->
            List.map .id players


type StartLobbyErr
    = NotEnoughPlayers
    | GameAlreadyStarted



startGame : Lobby -> Result StartLobbyErr Lobby
startGame lobby =
    case lobby.gameWrapper of
        NotStarted [] ->
            Err NotEnoughPlayers

        NotStarted (first :: rest) ->
            if List.isEmpty rest then
                Err NotEnoughPlayers
            else    
                Ok <|
                    (
                        let
                            game =
                                TheGame.create (first :: rest)
                        in
                        { lobby | gameWrapper = InProgress game }
                    )
                

        InProgress _ ->
            Err GameAlreadyStarted

        Finished _ ->
            Err GameAlreadyStarted




addPlayer : PlayerId -> Lobby -> Maybe Lobby
addPlayer playerId lobby =

    case lobby.gameWrapper of
        NotStarted playerIds ->
            Just { lobby | gameWrapper = NotStarted (playerId :: playerIds) }

        InProgress _ ->
            Nothing

        Finished _ ->
            Nothing


{-
updateGame : ShipGame.ShipGameMsg -> Lobby -> Lobby
updateGame shipGameMsg lobby =
    case lobby.gameWrapper of
        NotStarted _ ->
            lobby

        InProgress game ->
            case ShipGame.update shipGameMsg game of
                ShipGame.GameOver gameSummary ->
                    { lobby | gameWrapper = Finished gameSummary }

                ShipGame.GameContinues newGame ->
                    { lobby | gameWrapper = InProgress newGame }

        Finished _ ->
            lobby
-}
{-
getDice : Lobby -> Maybe Dice
getDice lobby =
    case lobby.gameWrapper of
        InProgress game ->
            Just game.dice

        _ ->
            Nothing
-}