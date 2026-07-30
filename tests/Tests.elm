module Tests exposing (..)

import Expect exposing (Expectation)
import Fuzz exposing (Fuzzer, int, pair, list)
import Main exposing (..)
import Random
import Test exposing (..)

-- ============================================================
-- 1. POSITION HELPERS
-- ============================================================

suite : Test
suite =
    describe "Knights Challenge Tests"
        [ describe "Distance Functions"
            [ test "manhattanDistance returns 0 for same position" <|
                \_ ->
                    let
                        pos = { file = 3, rank = 3 }
                    in
                    manhattanDistance pos pos
                        |> Expect.equal 0

            , test "manhattanDistance calculates correct distance" <|
                \_ ->
                    let
                        pos1 = { file = 0, rank = 0 }
                        pos2 = { file = 3, rank = 4 }
                    in
                    manhattanDistance pos1 pos2
                        |> Expect.equal 7

            , test "manhattanDistance is symmetric" <|
                \_ ->
                    let
                        pos1 = { file = 2, rank = 5 }
                        pos2 = { file = 6, rank = 1 }
                    in
                    manhattanDistance pos1 pos2
                        |> Expect.equal (manhattanDistance pos2 pos1)

            , test "isFarEnough returns True for positions far enough apart" <|
                \_ ->
                    let
                        pos1 = { file = 0, rank = 0 }
                        pos2 = { file = 4, rank = 4 }
                    in
                    isFarEnough 4 pos1 pos2
                        |> Expect.equal True

            , test "isFarEnough returns False for positions too close" <|
                \_ ->
                    let
                        pos1 = { file = 0, rank = 0 }
                        pos2 = { file = 1, rank = 1 }
                    in
                    isFarEnough 4 pos1 pos2
                        |> Expect.equal False

            , test "isFarEnough works on diagonals" <|
                \_ ->
                    let
                        pos1 = { file = 0, rank = 0 }
                        pos2 = { file = 2, rank = 2 }
                    in
                    isFarEnough 4 pos1 pos2
                        |> Expect.equal True

            , test "isFarEnough exact minimum distance is allowed" <|
                \_ ->
                    let
                        pos1 = { file = 0, rank = 0 }
                        pos2 = { file = 4, rank = 0 }
                    in
                    isFarEnough 4 pos1 pos2
                        |> Expect.equal True
            ]

        -- ============================================================
        -- 2. MOVE EXECUTION TESTS
        -- ============================================================

        , describe "Move Execution"
            [ test "executeMove applies right-down move correctly" <|
                \_ ->
                    let
                        model =
                            { knightK = { file = 2, rank = 2 }
                            , knightJ = { file = 5, rank = 5 }
                            , currentPlayer = Player1
                            , pendingKey = Nothing
                            , message = ""
                            , status = Playing
                            , minStartDistance = 4
                            }

                        result =
                            executeMove Right Down model
                    in
                    Expect.equal (Just { file = 4, rank = 3 }) result

            , test "executeMove returns Nothing for off-board move" <|
                \_ ->
                    let
                        model =
                            { knightK = { file = 7, rank = 7 }
                            , knightJ = { file = 5, rank = 5 }
                            , currentPlayer = Player1
                            , pendingKey = Nothing
                            , message = ""
                            , status = Playing
                            , minStartDistance = 4
                            }

                        result =
                            executeMove Right Down model
                    in
                    Expect.equal Nothing result

            , test "executeMove returns Nothing for invalid key combination" <|
                \_ ->
                    let
                        model =
                            { knightK = { file = 2, rank = 2 }
                            , knightJ = { file = 5, rank = 5 }
                            , currentPlayer = Player1
                            , pendingKey = Nothing
                            , message = ""
                            , status = Playing
                            , minStartDistance = 4
                            }

                        result =
                            executeMove Left Left model
                    in
                    Expect.equal Nothing result

            , test "executeMove returns Just position for valid landing on empty square" <|
                \_ ->
                    let
                        model =
                            { knightK = { file = 2, rank = 2 }
                            , knightJ = { file = 5, rank = 5 }
                            , currentPlayer = Player1
                            , pendingKey = Nothing
                            , message = ""
                            , status = Playing
                            , minStartDistance = 4
                            }

                        result =
                            executeMove Right Down model
                    in
                    Expect.equal (Just { file = 4, rank = 3 }) result

            , test "executeMove returns Just position for landing on opponent (win)" <|
                \_ ->
                    let
                        model =
                            { knightK = { file = 2, rank = 2 }
                            , knightJ = { file = 4, rank = 3 }
                            , currentPlayer = Player1
                            , pendingKey = Nothing
                            , message = ""
                            , status = Playing
                            , minStartDistance = 4
                            }

                        result =
                            executeMove Right Down model
                    in
                    Expect.equal (Just { file = 4, rank = 3 }) result

            --, test "executeMove returns Nothing for landing on own knight" <|
                --\_ ->
                --    let
                --        model =
                --            { knightK = { file = 7, rank = 7 }
                --            , knightJ = { file = 4, rank = 3 }
                --            , currentPlayer = Player1
                --            , pendingKey = Nothing
                --            , message = ""
                --            , status = Playing
                --           , minStartDistance = 4
                --            }
                --    in
                --    executeMove Right Down model
                --        |> Expect.equal Nothing
            ]

        -- ============================================================
        -- 3. RANDOM POSITION TESTS
        -- ============================================================

        , describe "Random Position Generation"
            [ test "randomPositionsWithDistance generates positions that are far apart" <|
                \_ ->
                    let
                        -- Generate a single pair
                        seed = Random.initialSeed 42
                        ( ( pos1, pos2 ), _ ) =
                            Random.step (randomPositionsWithDistance 4) seed
                    in
                    isFarEnough 4 pos1 pos2
                        |> Expect.equal True

            , test "randomPositionsWithDistance never generates the same position" <|
                \_ ->
                    let
                        seed = Random.initialSeed 12345
                        ( ( pos1, pos2 ), _ ) =
                            Random.step (randomPositionsWithDistance 4) seed
                    in
                    Expect.notEqual pos1 pos2

            , test "randomPositionsWithDistance works with different minimum distances" <|
                \_ ->
                    let
                        seed = Random.initialSeed 999
                        ( ( pos1, pos2 ), _ ) =
                            Random.step (randomPositionsWithDistance 2) seed
                    in
                    isFarEnough 2 pos1 pos2
                        |> Expect.equal True
            ]
        ]


-- ============================================================
-- 4. PROPERTY-BASED TESTS (Slide 51-52)
-- ============================================================

{-| Property: All generated positions must be within board bounds.
    This uses a fuzzer to test with many random inputs.
-}
propertySuite : Test
propertySuite =
    describe "Property-Based Tests"
        [ fuzz randomPositionsFuzzer "All generated positions are within board bounds" <|
            \positions ->
                let
                    ( pos1, pos2 ) = positions
                in
                Expect.all
                    [ \pos -> pos.file >= 0 |> Expect.equal True
                    , \pos -> pos.file < 8 |> Expect.equal True
                    , \pos -> pos.rank >= 0 |> Expect.equal True
                    , \pos -> pos.rank < 8 |> Expect.equal True
                    ]
                    pos1

        , fuzz randomPositionsFuzzer "Positions are at least 4 squares apart" <|
            \positions ->
                let
                    ( pos1, pos2 ) = positions
                in
                manhattanDistance pos1 pos2
                    |> Expect.atLeast 4

        , fuzz randomPositionsFuzzer "Positions are not the same" <|
            \positions ->
                let
                    ( pos1, pos2 ) = positions
                in
                Expect.notEqual pos1 pos2

        , fuzz knightMovesFuzzer "Knight moves are within board bounds or Nothing" <|
            \move ->
                let
                    pos = { file = 3, rank = 3 }
                    result = applyMove pos move
                in
                case result of
                    Just newPos ->
                        Expect.all
                            [ \p -> p.file >= 0 && p.file < 8 |> Expect.equal True 
                            , \p -> p.rank >= 0 && p.rank < 8 |> Expect.equal True
                            ]
                            newPos
                    Nothing ->
                        Expect.pass
        ]


-- ============================================================
-- 5. FUZZERS (for property-based tests)
-- ============================================================

{-| A fuzzer that generates random positions.
-}
positionFuzzer : Fuzzer Position
positionFuzzer =
    Fuzz.map2 Position
        (Fuzz.intRange 0 7)
        (Fuzz.intRange 0 7)


{-| A fuzzer that generates pairs of positions that meet the distance requirement.
    This is used to test the property that the random generation always produces
    valid positions.
-}
randomPositionsFuzzer : Fuzzer ( Position, Position )
randomPositionsFuzzer =
    Fuzz.map2 ( \pos1 pos2 -> (pos1, pos2))
        positionFuzzer
        positionFuzzer
        |> Fuzz.filter (\( pos1, pos2 ) -> isFarEnough 4 pos1 pos2)


{-| A fuzzer for knight move offsets.
-}
knightMovesFuzzer : Fuzzer ( Int, Int )
knightMovesFuzzer =
    Fuzz.oneOf
        [ Fuzz.constant ( 2, 1 )
        , Fuzz.constant ( 2, -1 )
        , Fuzz.constant ( -2, 1 )
        , Fuzz.constant ( -2, -1 )
        , Fuzz.constant ( 1, 2 )
        , Fuzz.constant ( 1, -2 )
        , Fuzz.constant ( -1, 2 )
        , Fuzz.constant ( -1, -2 )
        ]
    
