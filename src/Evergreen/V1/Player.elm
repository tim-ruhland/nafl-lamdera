module Evergreen.V1.Player exposing (..)


type alias PlayerId =
    Int


type alias Player =
    { id : PlayerId
    , displayName : Maybe String
    }
