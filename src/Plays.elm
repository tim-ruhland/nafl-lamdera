module Plays exposing (..)


type Play
    = Dive
    | EndRun
    | ShortPass
    | Bomb
    | TrickPlay
    | Sneak
    | Punt
    | FieldGoal
    | NormalDefense
    | PassDefense
    | RunDefense
    | KickAway
    | Onside
    | TwoPoint
    | ExtraPoint
    | PReturn
    | InterceptionReturn
    | BlockedKickReturn
    | KickOffReturn
    | Touchback
    | FairCatch
    | None


type Defense
    = Normal
    | Pass
    | Run


type alias Roll =
    { die1 : Int
    , die2 : Int
    , sum : Int
    }


type alias Outcome =
    { gain : Int
    , text : String
    , to : Bool
    }


defenseToString : Defense -> String
defenseToString defense =
    case defense of
        Normal ->
            "Normal"

        Pass ->
            "Pass"

        Run ->
            "Run"


fumble : Roll -> Outcome
fumble roll =
    if modBy 2 roll.sum == 0 then
        Outcome 0 " lost " True

    else
        Outcome 0 " recovered " False


interceptionReturn : Int -> Roll -> Outcome
interceptionReturn teamInts roll =
    let
        outcome =
            Outcome 0 "interception returned " False

        updatedOutcome =
            case roll.sum of
                2 ->
                    if teamInts == 0 then
                        { outcome | gain = 115 }

                    else
                        { outcome | gain = 40 }

                3 ->
                    if teamInts == 0 then
                        { outcome | gain = 115 }

                    else
                        { outcome | gain = 35 }

                4 ->
                    if teamInts == 0 then
                        { outcome | gain = 30 }

                    else
                        { outcome | gain = -5 }

                5 ->
                    { outcome | gain = -10 }

                6 ->
                    { outcome | gain = -5 }

                7 ->
                    { outcome | gain = 5 }

                8 ->
                    { outcome | gain = 10 }

                9 ->
                    { outcome | gain = 15 }

                10 ->
                    { outcome | gain = 20 }

                11 ->
                    { outcome | gain = 25 }

                _ ->
                    { outcome | text = outcome.text ++ "fumble ", to = True }
    in
    updatedOutcome


blockedKickReturn : Roll -> Outcome
blockedKickReturn roll =
    let
        outcome =
            Outcome 0 "block kick returned " False

        updatedOutcome =
            case roll.sum of
                2 ->
                    { outcome | gain = 40 }

                3 ->
                    { outcome | gain = 35 }

                4 ->
                    { outcome | gain = -5 }

                5 ->
                    { outcome | gain = -10 }

                6 ->
                    { outcome | gain = -5 }

                7 ->
                    { outcome | gain = 5 }

                8 ->
                    { outcome | gain = 10 }

                9 ->
                    { outcome | gain = 15 }

                10 ->
                    { outcome | gain = 20 }

                11 ->
                    { outcome | gain = 25 }

                _ ->
                    { outcome | gain = 0 }
    in
    updatedOutcome


dive : Defense -> Roll -> Outcome
dive defense roll =
    let
        outcome =
            Outcome 0 ("Dive vs. " ++ defenseToString defense ++ " defense ") False

        updatedOutcome =
            case defense of
                Normal ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | gain = -5 }

                        4 ->
                            { outcome | gain = 5 }

                        5 ->
                            { outcome | gain = 5 }

                        6 ->
                            { outcome | gain = 5 }

                        7 ->
                            { outcome | gain = 5 }

                        8 ->
                            { outcome | gain = -5 }

                        9 ->
                            { outcome | gain = -10 }

                        10 ->
                            { outcome | gain = -5 }

                        11 ->
                            { outcome | gain = 5 }

                        _ ->
                            { outcome | text = outcome.text ++ "fumble ", to = True }

                Pass ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | gain = 5 }

                        4 ->
                            { outcome | gain = 10 }

                        5 ->
                            { outcome | gain = 5 }

                        6 ->
                            { outcome | gain = 5 }

                        7 ->
                            { outcome | gain = 5 }

                        8 ->
                            { outcome | gain = 5 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = -5 }

                        11 ->
                            { outcome | gain = -5 }

                        _ ->
                            { outcome | gain = -5 }

                Run ->
                    case roll.sum of
                        2 ->
                            { outcome | text = outcome.text ++ "fumble ", to = True }

                        3 ->
                            { outcome | text = outcome.text ++ "fumble ", to = True }

                        4 ->
                            { outcome | gain = 0 }

                        5 ->
                            { outcome | gain = 0 }

                        6 ->
                            { outcome | gain = 5 }

                        7 ->
                            { outcome | gain = 5 }

                        8 ->
                            { outcome | gain = 5 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = 0 }

                        11 ->
                            { outcome | text = outcome.text ++ "fumble ", to = True }

                        _ ->
                            { outcome | text = outcome.text ++ "fumble ", to = True }
    in
    updatedOutcome


endRun : Defense -> Roll -> Outcome
endRun defense roll =
    let
        outcome =
            Outcome 0 ("End run vs. " ++ defenseToString defense ++ " defense ") False

        updatedOutcome =
            case defense of
                Normal ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | gain = -10 }

                        4 ->
                            { outcome | gain = 15 }

                        5 ->
                            { outcome | gain = 5 }

                        6 ->
                            { outcome | gain = 10 }

                        7 ->
                            { outcome | gain = 5 }

                        8 ->
                            { outcome | gain = 0 }

                        9 ->
                            { outcome | gain = -10 }

                        10 ->
                            { outcome | gain = -5 }

                        11 ->
                            { outcome | gain = -5 }

                        _ ->
                            { outcome | text = outcome.text ++ "fumble ", to = True }

                Pass ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | gain = 20 }

                        4 ->
                            { outcome | gain = 15 }

                        5 ->
                            { outcome | gain = 40 }

                        6 ->
                            { outcome | gain = 10 }

                        7 ->
                            { outcome | gain = 5 }

                        8 ->
                            { outcome | gain = 0 }

                        9 ->
                            { outcome | gain = -10 }

                        10 ->
                            { outcome | gain = 5 }

                        11 ->
                            { outcome | gain = -10 }

                        _ ->
                            { outcome | gain = -10 }

                Run ->
                    case roll.sum of
                        2 ->
                            { outcome | text = outcome.text ++ "fumble ", to = True }

                        3 ->
                            { outcome | gain = -10 }

                        4 ->
                            { outcome | gain = 15 }

                        5 ->
                            { outcome | gain = 10 }

                        6 ->
                            { outcome | gain = -5 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 0 }

                        9 ->
                            { outcome | gain = 5 }

                        10 ->
                            { outcome | gain = -10 }

                        11 ->
                            { outcome | text = outcome.text ++ "fumble ", to = True }

                        _ ->
                            { outcome | text = outcome.text ++ "fumble ", to = True }
    in
    updatedOutcome


shortPass : Defense -> Roll -> Outcome
shortPass defense roll =
    let
        outcome =
            Outcome 0 ("Short pass vs. " ++ defenseToString defense ++ " defense ") False

        updatedOutcome =
            case defense of
                Normal ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        4 ->
                            { outcome | gain = 10 }

                        5 ->
                            { outcome | gain = 5 }

                        6 ->
                            { outcome | gain = 5 }

                        7 ->
                            { outcome | gain = 5 }

                        8 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        9 ->
                            { outcome | gain = -5, text = outcome.text ++ "QB sacked " }

                        10 ->
                            { outcome | gain = 0 }

                        11 ->
                            { outcome | gain = 5, text = outcome.text ++ "QB runs " }

                        _ ->
                            { outcome | text = outcome.text ++ "intercepted ", gain = 10, to = True }

                Pass ->
                    case roll.sum of
                        2 ->
                            { outcome | text = outcome.text ++ "intercepted ", gain = 10, to = True }

                        3 ->
                            { outcome | text = outcome.text ++ "intercepted ", gain = 10, to = True }

                        4 ->
                            { outcome | gain = 0 }

                        5 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        6 ->
                            { outcome | gain = 5 }

                        7 ->
                            { outcome | gain = 5 }

                        8 ->
                            { outcome | gain = 5 }

                        9 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        10 ->
                            { outcome | gain = 0 }

                        11 ->
                            { outcome | text = outcome.text ++ "intercepted ", gain = 10, to = True }

                        _ ->
                            { outcome | text = outcome.text ++ "intercepted ", gain = 10, to = True }

                Run ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        4 ->
                            { outcome | gain = 5 }

                        5 ->
                            { outcome | gain = 5 }

                        6 ->
                            { outcome | gain = 10 }

                        7 ->
                            { outcome | gain = 5 }

                        8 ->
                            { outcome | gain = 10 }

                        9 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        10 ->
                            { outcome | gain = -5, text = outcome.text ++ "QB sacked " }

                        11 ->
                            { outcome | gain = -5, text = outcome.text ++ "QB sacked " }

                        _ ->
                            { outcome | gain = 10 }
    in
    updatedOutcome


bomb : Defense -> Roll -> Outcome
bomb defense roll =
    let
        outcome =
            Outcome 0 ("Bomb vs. " ++ defenseToString defense ++ " defense ") False

        updatedOutcome =
            case defense of
                Normal ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | gain = 35 }

                        4 ->
                            { outcome | gain = 30 }

                        5 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        6 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        7 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        8 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        9 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        10 ->
                            { outcome | gain = 5, text = outcome.text ++ "QB runs " }

                        11 ->
                            { outcome | gain = -10, text = outcome.text ++ "QB sacked " }

                        _ ->
                            { outcome | text = outcome.text ++ "intercepted ", gain = 35, to = True }

                Pass ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = -10, text = outcome.text ++ "QB sacked " }

                        3 ->
                            { outcome | gain = 5, text = outcome.text ++ "QB runs " }

                        4 ->
                            { outcome | text = outcome.text ++ "intercepted ", gain = 35, to = True }

                        5 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        6 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        7 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        8 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        9 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        10 ->
                            { outcome | text = outcome.text ++ "intercepted ", gain = 35, to = True }

                        11 ->
                            { outcome | gain = 30 }

                        _ ->
                            { outcome | gain = 35 }

                Run ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | gain = 110 }

                        4 ->
                            { outcome | gain = 25 }

                        5 ->
                            { outcome | gain = 20 }

                        6 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        7 ->
                            { outcome | text = outcome.text ++ "incomplete " }

                        8 ->
                            { outcome | gain = 5, text = outcome.text ++ "QB runs " }

                        9 ->
                            { outcome | gain = -10, text = outcome.text ++ "QB sacked " }

                        10 ->
                            { outcome | gain = 30 }

                        11 ->
                            { outcome | gain = 110 }

                        _ ->
                            { outcome | gain = 110 }
    in
    updatedOutcome


goalLineSneak : Defense -> Roll -> Outcome
goalLineSneak defense roll =
    let
        outcome =
            Outcome 0 ("QB sneak vs. " ++ defenseToString defense ++ " defense ") False

        updatedOutcome =
            case defense of
                Normal ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 5 }

                        3 ->
                            { outcome | gain = 1 }

                        4 ->
                            { outcome | gain = 1 }

                        5 ->
                            { outcome | gain = 0 }

                        6 ->
                            { outcome | gain = 1 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 1 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = 1 }

                        11 ->
                            { outcome | gain = 0 }

                        _ ->
                            { outcome | gain = -1 }

                Pass ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 5 }

                        3 ->
                            { outcome | gain = 1 }

                        4 ->
                            { outcome | gain = 1 }

                        5 ->
                            { outcome | gain = 0 }

                        6 ->
                            { outcome | gain = 1 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 1 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = 1 }

                        11 ->
                            { outcome | gain = 0 }

                        _ ->
                            { outcome | gain = -1 }

                Run ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 1 }

                        3 ->
                            { outcome | gain = 0 }

                        4 ->
                            { outcome | gain = 0 }

                        5 ->
                            { outcome | gain = 1 }

                        6 ->
                            { outcome | gain = 0 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 0 }

                        9 ->
                            { outcome | gain = 1 }

                        10 ->
                            { outcome | gain = 1 }

                        11 ->
                            { outcome | gain = -1 }

                        _ ->
                            { outcome | gain = -1 }
    in
    updatedOutcome


sneak : Defense -> Roll -> Outcome
sneak defense roll =
    let
        outcome =
            Outcome 0 ("QB sneak vs. " ++ defenseToString defense ++ " defense ") False

        updatedOutcome =
            case defense of
                Normal ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 5 }

                        3 ->
                            { outcome | gain = 0 }

                        4 ->
                            { outcome | gain = 1 }

                        5 ->
                            { outcome | gain = 0 }

                        6 ->
                            { outcome | gain = 1 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 1 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = 1 }

                        11 ->
                            { outcome | gain = 0 }

                        _ ->
                            { outcome | gain = 1 }

                Pass ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 5 }

                        3 ->
                            { outcome | gain = 0 }

                        4 ->
                            { outcome | gain = 1 }

                        5 ->
                            { outcome | gain = 0 }

                        6 ->
                            { outcome | gain = 1 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 1 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = 1 }

                        11 ->
                            { outcome | gain = 0 }

                        _ ->
                            { outcome | gain = 1 }

                Run ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 0 }

                        3 ->
                            { outcome | gain = 1 }

                        4 ->
                            { outcome | gain = 0 }

                        5 ->
                            { outcome | gain = 1 }

                        6 ->
                            { outcome | gain = 0 }

                        7 ->
                            { outcome | gain = 1 }

                        8 ->
                            { outcome | gain = 0 }

                        9 ->
                            { outcome | gain = 1 }

                        10 ->
                            { outcome | gain = 0 }

                        11 ->
                            { outcome | gain = 1 }

                        _ ->
                            { outcome | gain = 0 }
    in
    updatedOutcome


trickPlay : Defense -> Roll -> Outcome
trickPlay defense roll =
    let
        outcome =
            Outcome 0 ("Trick play vs. " ++ defenseToString defense ++ " defense ") False

        updatedOutcome =
            case defense of
                Normal ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | gain = 110 }

                        4 ->
                            { outcome | gain = 0 }

                        5 ->
                            { outcome | gain = 0 }

                        6 ->
                            { outcome | gain = 0 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 0 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = 110 }

                        11 ->
                            { outcome | gain = 110 }

                        _ ->
                            { outcome | gain = 110 }

                Pass ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | gain = 110 }

                        4 ->
                            { outcome | gain = 0 }

                        5 ->
                            { outcome | gain = 0 }

                        6 ->
                            { outcome | gain = 110 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 0 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = 110 }

                        11 ->
                            { outcome | gain = 50 }

                        _ ->
                            { outcome | gain = 110 }

                Run ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 110 }

                        3 ->
                            { outcome | gain = 110 }

                        4 ->
                            { outcome | gain = 0 }

                        5 ->
                            { outcome | gain = 0 }

                        6 ->
                            { outcome | gain = 110 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 0 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = 110 }

                        11 ->
                            { outcome | gain = 50 }

                        _ ->
                            { outcome | gain = 110 }
    in
    updatedOutcome


twoPoint : Defense -> Roll -> Outcome
twoPoint defense roll =
    let
        outcome =
            Outcome 0 ("Two point conversion vs. " ++ defenseToString defense ++ " defense ") False

        updatedOutcome =
            case defense of
                Normal ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 10 }

                        3 ->
                            { outcome | gain = 0 }

                        4 ->
                            { outcome | gain = 10 }

                        5 ->
                            { outcome | gain = 0 }

                        6 ->
                            { outcome | gain = 10 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 10 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = 10 }

                        11 ->
                            { outcome | gain = 0 }

                        _ ->
                            { outcome | gain = 10 }

                Pass ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 0 }

                        3 ->
                            { outcome | gain = 0 }

                        4 ->
                            { outcome | gain = 10 }

                        5 ->
                            { outcome | gain = 10 }

                        6 ->
                            { outcome | gain = 10 }

                        7 ->
                            { outcome | gain = 10 }

                        8 ->
                            { outcome | gain = 10 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            if roll.die1 == 5 then
                                { outcome | gain = 10 }

                            else
                                { outcome | gain = 0 }

                        11 ->
                            { outcome | gain = 0 }

                        _ ->
                            { outcome | gain = 0 }

                Run ->
                    case roll.sum of
                        2 ->
                            { outcome | gain = 10 }

                        3 ->
                            { outcome | gain = 10 }

                        4 ->
                            { outcome | gain = 0 }

                        5 ->
                            { outcome | gain = 0 }

                        6 ->
                            { outcome | gain = 0 }

                        7 ->
                            { outcome | gain = 0 }

                        8 ->
                            { outcome | gain = 0 }

                        9 ->
                            { outcome | gain = 0 }

                        10 ->
                            { outcome | gain = 10 }

                        11 ->
                            { outcome | gain = 10 }

                        _ ->
                            { outcome | gain = 10 }
    in
    updatedOutcome


punt : Roll -> Outcome
punt roll =
    let
        outcome =
            Outcome 0 "Punt " False

        updatedOutcome =
            case roll.sum of
                2 ->
                    { outcome | gain = 15, text = outcome.text ++ "- Roughing the kicker. 15 yard penalty. First down." }

                3 ->
                    { outcome | gain = 70 }

                4 ->
                    { outcome | gain = 45 }

                5 ->
                    { outcome | gain = 60 }

                6 ->
                    { outcome | gain = 45 }

                7 ->
                    { outcome | gain = 55 }

                8 ->
                    { outcome | gain = 45 }

                9 ->
                    { outcome | gain = 50 }

                10 ->
                    { outcome | gain = 40 }

                11 ->
                    { outcome | gain = 35 }

                _ ->
                    { outcome | gain = -10, text = outcome.text ++ "is blocked " }
    in
    updatedOutcome


freeKick : Roll -> Outcome
freeKick roll =
    let
        outcome =
            Outcome 0 "Free kick " False

        updatedOutcome =
            case roll.sum of
                2 ->
                    { outcome | gain = 60 }

                3 ->
                    { outcome | gain = 70 }

                4 ->
                    { outcome | gain = 45 }

                5 ->
                    { outcome | gain = 60 }

                6 ->
                    { outcome | gain = 45 }

                7 ->
                    { outcome | gain = 55 }

                8 ->
                    { outcome | gain = 45 }

                9 ->
                    { outcome | gain = 50 }

                10 ->
                    { outcome | gain = 40 }

                11 ->
                    { outcome | gain = 35 }

                _ ->
                    { outcome | gain = 45 }
    in
    updatedOutcome


puntReturn : Roll -> Outcome
puntReturn roll =
    let
        outcome =
            Outcome 0 "Punt returned " False

        updatedOutcome =
            case roll.sum of
                2 ->
                    { outcome | text = outcome.text ++ "fumble ", to = True }

                3 ->
                    { outcome | gain = 115 }

                4 ->
                    { outcome | gain = 10 }

                5 ->
                    { outcome | gain = -5 }

                6 ->
                    { outcome | gain = 5 }

                7 ->
                    { outcome | gain = 0, text = outcome.text ++ "fair catch " }

                8 ->
                    { outcome | gain = 5 }

                9 ->
                    { outcome | gain = -5 }

                10 ->
                    { outcome | gain = 10 }

                11 ->
                    { outcome | gain = 15 }

                _ ->
                    { outcome | gain = -10 }
    in
    updatedOutcome


kickAway : Roll -> Outcome
kickAway roll =
    let
        outcome =
            Outcome 0 "Kicking away " False

        updatedOutcome =
            case roll.sum of
                2 ->
                    { outcome | gain = -5, text = outcome.text ++ "out of bounds, -5 yard penalty" }

                3 ->
                    { outcome | gain = 45 }

                4 ->
                    { outcome | gain = 50 }

                5 ->
                    { outcome | gain = 55 }

                6 ->
                    { outcome | gain = 60 }

                7 ->
                    { outcome | gain = 60 }

                8 ->
                    { outcome | gain = 60 }

                9 ->
                    { outcome | gain = 65 }

                10 ->
                    { outcome | gain = 70 }

                11 ->
                    { outcome | gain = 100 }

                _ ->
                    { outcome | gain = 100 }
    in
    updatedOutcome


onsideKick : Roll -> Outcome
onsideKick roll =
    let
        outcome =
            Outcome 10 "Onside kick " False

        updatedOutcome =
            case roll.sum of
                2 ->
                    { outcome | text = outcome.text ++ "fails ", to = True }

                3 ->
                    { outcome | text = outcome.text ++ "succeeds " }

                4 ->
                    { outcome | text = outcome.text ++ "fails ", to = True }

                5 ->
                    { outcome | text = outcome.text ++ "succeeds " }

                6 ->
                    { outcome | text = outcome.text ++ "fails ", to = True }

                7 ->
                    { outcome | text = outcome.text ++ "fails ", to = True }

                8 ->
                    { outcome | text = outcome.text ++ "fails ", to = True }

                9 ->
                    { outcome | text = outcome.text ++ "succeeds " }

                10 ->
                    { outcome | text = outcome.text ++ "fails ", to = True }

                11 ->
                    { outcome | text = outcome.text ++ "succeeds " }

                _ ->
                    { outcome | text = outcome.text ++ "fails ", to = True }
    in
    updatedOutcome


kickReturn : Roll -> Outcome
kickReturn roll =
    let
        outcome =
            Outcome 0 "Kick off returned " False

        updatedOutcome =
            case roll.sum of
                2 ->
                    { outcome | to = True, text = outcome.text ++ "fumbled " }

                3 ->
                    { outcome | gain = 115 }

                4 ->
                    { outcome | gain = 40 }

                5 ->
                    { outcome | gain = 35 }

                6 ->
                    { outcome | gain = 30 }

                7 ->
                    { outcome | gain = 25 }

                8 ->
                    { outcome | gain = 20 }

                9 ->
                    { outcome | gain = 15 }

                10 ->
                    { outcome | gain = 10 }

                11 ->
                    { outcome | gain = 5 }

                _ ->
                    { outcome | gain = 0 }
    in
    updatedOutcome


fieldGoal : Roll -> Outcome
fieldGoal roll =
    let
        outcome =
            Outcome 0 "Field goal is " False

        updatedOutcome =
            case roll.sum of
                2 ->
                    -- 1 = 2.7%
                    { outcome | gain = 60 }

                3 ->
                    -- 3 = 8.3%
                    { outcome | gain = 45 }

                4 ->
                    -- 6 = 16.6%
                    { outcome | gain = 40 }

                5 ->
                    -- 10 = 27.7%
                    { outcome | gain = 35 }

                6 ->
                    -- 15 = 41.6%
                    { outcome | gain = 30 }

                7 ->
                    -- 21 = 58.3 %
                    { outcome | gain = 25 }

                8 ->
                    -- 26 = 72.2%
                    { outcome | gain = 20 }

                9 ->
                    -- 30 = 83.3 %
                    { outcome | gain = 15 }

                10 ->
                    -- 33 = 91.6%
                    { outcome | gain = 10 }

                11 ->
                    -- 2 = 5.5%
                    { outcome | text = outcome.text ++ " wide right" }

                _ ->
                    -- 1 = 2.7%
                    { outcome | gain = -10, text = outcome.text ++ "blocked " }
    in
    updatedOutcome


extraPoint : Roll -> Outcome
extraPoint roll =
    let
        outcome =
            Outcome 0 "PAT is " False

        updatedOutcome =
            case roll.sum of
                11 ->
                    -- 2 = 5.5%
                    { outcome | text = outcome.text ++ "wide right", to = True }

                12 ->
                    -- 1 = 2.7%
                    { outcome | text = outcome.text ++ "blocked ", to = True }

                _ ->
                    { outcome | text = outcome.text ++ "good" }
    in
    updatedOutcome


fieldGoalPct : number -> Float
fieldGoalPct from =
    if from <= 10 then
        91.6

    else if from <= 15 then
        83.3

    else if from <= 20 then
        72.2

    else if from <= 25 then
        58.3

    else if from <= 30 then
        41.6

    else if from <= 35 then
        27.7

    else if from <= 40 then
        16.6

    else if from <= 45 then
        8.3

    else if from <= 60 then
        2.7

    else
        0.0
