module Main exposing (..)

import Browser
import Browser.Events
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (..)
import Json.Decode as D
import Random
import String



-- ============================================================
-- 1. DATA TYPES
-- ============================================================


{-| A position on the board: file (column) 0-7, rank (row) 0-7.
File 0 = A, File 7 = H
Rank 0 = 8 (top), Rank 7 = 1 (bottom)
-}
type alias Position =
    { file : Int
    , rank : Int
    }


{-| A knight is either K (Player 1) or J (Player 2).
This is a sum type with arity 0 (Slide 15).
-}
type KnightId
    = K
    | J


{-| Which player's turn it is.
-}
type Player
    = Player1
    | Player2


{-| Directions for the first keypress.
This is a sum type (Slide 15).
-}
type Direction
    = Up
    | Down
    | Left
    | Right


{-| Possible game states.
-}
type GameStatus
    = Playing
    | Player1Wins
    | Player2Wins


{-| The complete game state.
This is a product type (record) (Slide 13).
-}
type alias Model =
    { knightK : Position
    , knightJ : Position
    , currentPlayer : Player
    , pendingKey : Maybe Direction -- The first key of the two-keypress combo
    , message : String
    , status : GameStatus
    , minStartDistance : Int
    }


{-| Messages that can be sent to the update function.
-}
type Msg
    = KeyDown Direction
    | EscPressed
    | Reset
    | NewPositions ( Position, Position )



-- ============================================================
-- 2. CONSTANTS
-- ============================================================


boardSize : Int
boardSize =
    8


files : List String
files =
    [ "A", "B", "C", "D", "E", "F", "G", "H" ]


ranks : List String
ranks =
    [ "8", "7", "6", "5", "4", "3", "2", "1" ]



-- ============================================================
-- 3. KNIGHT MOVEMENT (Slide 32-33: Recursion)
-- ============================================================


{-| All 8 possible L-shaped knight moves as offsets.
Each tuple is (fileOffset, rankOffset).
-}
knightMoves : List ( Int, Int )
knightMoves =
    [ ( 2, 1 )
    , ( 2, -1 )
    , ( -2, 1 )
    , ( -2, -1 )
    , ( 1, 2 )
    , ( 1, -2 )
    , ( -1, 2 )
    , ( -1, -2 )
    ]


{-| Apply a move to a position, returning Nothing if it goes off the board.
This uses pattern matching (Slide 27).
-}
applyMove : Position -> ( Int, Int ) -> Maybe Position
applyMove pos ( fileOffset, rankOffset ) =
    let
        newFile =
            pos.file + fileOffset

        newRank =
            pos.rank + rankOffset
    in
    if newFile >= 0 && newFile < boardSize && newRank >= 0 && newRank < boardSize then
        Just { file = newFile, rank = newRank }

    else
        Nothing


{-| Get all valid moves for a knight at a given position.
Uses List.filterMap (Slide 44-46) to apply each move and keep only valid ones.
-}
validMoves : Position -> List Position
validMoves pos =
    knightMoves
        |> List.filterMap (applyMove pos)


{-| Check if a position is occupied by the opponent's knight.
-}
isOccupiedByOpponent : Position -> Model -> Bool
isOccupiedByOpponent pos model =
    case model.currentPlayer of
        Player1 ->
            pos == model.knightJ

        Player2 ->
            pos == model.knightK


{-| Check if a position is occupied by either knight.
-}
isOccupied : Position -> Model -> Bool
isOccupied pos model =
    pos == model.knightK || pos == model.knightJ


{-| Execute a move for the current player.
Returns Just newPosition if valid and not occupied by own knight.
-}
executeMove : Direction -> Direction -> Model -> Maybe Position
executeMove firstKey secondKey model =
    let
        -- Determine which knight we're moving
        currentKnight =
            case model.currentPlayer of
                Player1 ->
                    model.knightK

                Player2 ->
                    model.knightJ

        -- Map the two keypresses to a move offset
        moveOffset =
            case ( firstKey, secondKey ) of
                ( Right, Down ) ->
                    Just ( 2, 1 )

                ( Right, Up ) ->
                    Just ( 2, -1 )

                ( Left, Down ) ->
                    Just ( -2, 1 )

                ( Left, Up ) ->
                    Just ( -2, -1 )

                ( Down, Right ) ->
                    Just ( 1, 2 )

                ( Down, Left ) ->
                    Just ( -1, 2 )

                ( Up, Right ) ->
                    Just ( 1, -2 )

                ( Up, Left ) ->
                    Just ( -1, -2 )

                _ ->
                    Nothing

        -- Apply the move
        newPos =
            moveOffset
                |> Maybe.andThen (applyMove currentKnight)
    in
    case newPos of
        Just pos ->
            -- Can't land on your own knight
            if isOccupiedByOpponent pos model then
                -- You win!
                Just pos

            else if isOccupied pos model then
                -- Can't land on your own knight
                Nothing

            else
                Just pos

        Nothing ->
            Nothing



-- ============================================================
-- 4. DISTANCE HELPER FUNCTIONS
-- ============================================================
-- Calculate Manhattan distance between two positions


manhattanDistance : Position -> Position -> Int
manhattanDistance pos1 pos2 =
    abs (pos1.file - pos2.file) + abs (pos1.rank - pos2.rank)



-- Check if two positions are at least N squares apart


isFarEnough : Int -> Position -> Position -> Bool
isFarEnough minDistance pos1 pos2 =
    manhattanDistance pos1 pos2 >= minDistance



-- ============================================================
-- 5. RANDOM POSITION GENERATION
-- ============================================================


{-| Generate a random position.
-}
randomPosition : Random.Generator Position
randomPosition =
    Random.map2 Position
        (Random.int 0 (boardSize - 1))
        (Random.int 0 (boardSize - 1))


{-| Generate two different random positions.
This uses Random.andThen to ensure they are different.
-}
randomPositions : Random.Generator ( Position, Position )
randomPositions =
    Random.andThen
        (\pos1 ->
            Random.andThen
                (\pos2 ->
                    if pos1 == pos2 then
                        -- If same, try again (simple recursion!)
                        randomPositions

                    else
                        Random.constant ( pos1, pos2 )
                )
                randomPosition
        )
        randomPosition



{- | Now with constraint: Random placement of each player's knight must be at
   least 4 squares away from the other player.
-}


randomPositionsWithDistance : Int -> Random.Generator ( Position, Position )
randomPositionsWithDistance minDistance =
    Random.andThen
        (\pos1 ->
            Random.andThen
                (\pos2 ->
                    if isFarEnough minDistance pos1 pos2 then
                        Random.constant ( pos1, pos2 )

                    else
                        -- Try again!
                        randomPositionsWithDistance minDistance
                )
                randomPosition
        )
        randomPosition


{-| A command to generate new random positions.
-}
newPositionsCmd : Model -> Cmd Msg
newPositionsCmd model =
    Random.generate NewPositions ( randomPositionsWithDistance model.minStartDistance )



-- ============================================================
-- 6. ASCII BOARD RENDERER
-- ============================================================


{-| Render the board as a list of strings.
This uses List.map and List.foldl (Slide 44-46).
-}
boardAscii : Model -> List String
boardAscii model =
    let
        -- Build a row of the board
        buildRow rank =
            let
                -- For each file (0-7), decide what to show
                cells =
                    List.range 0 (boardSize - 1)
                        |> List.map
                            (\file ->
                                let
                                    pos =
                                        { file = file, rank = rank }
                                in
                                if pos == model.knightK then
                                    "K"

                                else if pos == model.knightJ then
                                    "J"

                                else
                                    "."
                            )
            in
            -- Add the rank label at the start
            (String.fromInt (boardSize - rank) ++ " ")
                :: cells
                |> String.join " "

        -- Build all rows (rank 0 = top, rank 7 = bottom)
        rows =
            List.range 0 (boardSize - 1)
                |> List.map buildRow

        -- Add the file labels at the bottom
        fileLabels =
            "  "
                :: List.map String.toLower files
                |> String.join " "
    in
    rows ++ [ fileLabels ]


{-| Render the board with a message.
-}
viewBoard : Model -> Html Msg
viewBoard model =
    let
        boardLines =
            boardAscii model
    in
    div
        [ style "font-family" "monospace"
        , style "font-size" "20px"
        , style "line-height" "1.6"
        , style "background" "#1e1e1e"
        , style "color" "#d4d4d4"
        , style "padding" "20px"
        , style "border-radius" "8px"
        , style "display" "inline-block"
        ]
        [ div [] (List.map (\line -> div [] [ text line ]) boardLines) ]



-- ============================================================
-- 7. VIEW (Slide 10, 45)
-- ============================================================


view : Model -> Html Msg
view model =
    div
        [ style "font-family" "Arial, sans-serif"
        , style "max-width" "600px"
        , style "margin" "20px auto"
        , style "padding" "20px"
        , style "background" "#f5f5f5"
        , style "border-radius" "10px"
        , style "text-align" "center"
        ]
        [ h1 [] [ text "♞ Knights Challenge" ]
        , viewGameStatus model
        , viewTurn model
        , viewInputHelp model
        , viewBoard model
        , viewMessage model
        , viewControls
        ]


viewGameStatus : Model -> Html Msg
viewGameStatus model =
    case model.status of
        Playing ->
            div [ style "font-size" "18px", style "margin" "10px 0" ] []

        Player1Wins ->
            div [ style "font-size" "24px", style "color" "#4CAF50", style "font-weight" "bold" ]
                [ text "🏆 Player 1 (K) Wins!" ]

        Player2Wins ->
            div [ style "font-size" "24px", style "color" "#4CAF50", style "font-weight" "bold" ]
                [ text "🏆 Player 2 (J) Wins!" ]


viewTurn : Model -> Html Msg
viewTurn model =
    if model.status == Playing then
        div [ style "font-size" "18px", style "margin" "10px 0" ]
            [ text <|
                "Turn: "
                    ++ (case model.currentPlayer of
                            Player1 ->
                                "Player 1 (K)"

                            Player2 ->
                                "Player 2 (J)"
                       )
            ]

    else
        text ""


viewInputHelp : Model -> Html Msg
viewInputHelp model =
    if model.status == Playing then
        div [ style "font-size" "14px", style "color" "#666", style "margin" "10px 0" ]
            [ text "Use arrow keys: "
            , text "→↓, →↑, ←↓, ←↑, ↓→, ↓←, ↑→, ↑←"
            , text " | Press Esc to cancel"
            ]

    else
        text ""


viewMessage : Model -> Html Msg
viewMessage model =
    div
        [ style "margin" "15px 0"
        , style "padding" "10px"
        , style "background" "#fff"
        , style "border-radius" "5px"
        , style "border-left" "4px solid #2196F3"
        , style "min-height" "40px"
        ]
        [ text model.message ]


viewControls : Html Msg
viewControls =
    div []
        [ button
            [ onClick Reset
            , style "padding" "8px 16px"
            , style "background" "#607D8B"
            , style "color" "white"
            , style "border" "none"
            , style "border-radius" "4px"
            , style "cursor" "pointer"
            , style "font-size" "16px"
            ]
            [ text "🔄 New Game" ]
        ]



-- ============================================================
-- 8. UPDATE (Slide 10, 45)
-- ============================================================


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        NewPositions ( posK, posJ )  ->
            -- Start a new game with random positions
            ( { knightK = posK
              , knightJ = posJ
              , currentPlayer = Player1
              , pendingKey = Nothing
              , message = "Game started! Player 1 (K) moves first."
              , status = Playing
              , minStartDistance = model.minStartDistance
              }
            , Cmd.none
            )

        KeyDown key ->
            case model.status of
                Playing ->
                    case model.pendingKey of
                        Nothing ->
                            -- First key of the combination
                            ( { model | pendingKey = Just key, message = "Press second key..." }
                            , Cmd.none
                            )

                        Just firstKey ->
                            -- Second key: try to execute the move
                            let
                                newPos =
                                    executeMove firstKey key model
                            in
                            case newPos of
                                Just pos ->
                                    -- Move is valid!
                                    if isOccupiedByOpponent pos model then
                                        -- Win!
                                        let
                                            winner =
                                                case model.currentPlayer of
                                                    Player1 ->
                                                        Player1Wins

                                                    Player2 ->
                                                        Player2Wins
                                        in
                                        ( { model
                                            | status = winner
                                            , pendingKey = Nothing
                                            , message =
                                                case model.currentPlayer of
                                                    Player1 ->
                                                        "Player 1 (K) wins! 🎉"

                                                    Player2 ->
                                                        "Player 2 (J) wins! 🎉"
                                          }
                                        , Cmd.none
                                        )

                                    else
                                        -- Normal move: update knight position and switch turns
                                        let
                                            updatedKnightK =
                                                if model.currentPlayer == Player1 then
                                                    pos

                                                else
                                                    model.knightK

                                            updatedKnightJ =
                                                if model.currentPlayer == Player2 then
                                                    pos

                                                else
                                                    model.knightJ

                                            nextPlayer =
                                                case model.currentPlayer of
                                                    Player1 ->
                                                        Player2

                                                    Player2 ->
                                                        Player1
                                        in
                                        ( { model
                                            | knightK = updatedKnightK
                                            , knightJ = updatedKnightJ
                                            , currentPlayer = nextPlayer
                                            , pendingKey = Nothing
                                            , message =
                                                "Move successful! "
                                                    ++ (case nextPlayer of
                                                            Player1 ->
                                                                "Player 1 (K)'s turn."

                                                            Player2 ->
                                                                "Player 2 (J)'s turn."
                                                       )
                                          }
                                        , Cmd.none
                                        )

                                Nothing ->
                                    -- Invalid move
                                    ( { model
                                        | pendingKey = Nothing
                                        , message = "❌ Invalid move! The knight cannot move like that or would go off the board. Try again."
                                      }
                                    , Cmd.none
                                    )

                _ ->
                    ( model, Cmd.none )

        EscPressed ->
            -- Cancel the pending key combination
            ( { model
                | pendingKey = Nothing
                , message = "Movement cancelled. Try again."
              }
            , Cmd.none
            )

        Reset ->
            ( model, newPositionsCmd model)



-- ============================================================
-- 9. SUBSCRIPTIONS (Keyboard Input)
-- ============================================================


keyDecoder : D.Decoder Msg
keyDecoder =
    D.field "key" D.string
        |> D.andThen
            (\key ->
                case key of
                    "ArrowUp" ->
                        D.succeed (KeyDown Up)

                    "ArrowDown" ->
                        D.succeed (KeyDown Down)

                    "ArrowLeft" ->
                        D.succeed (KeyDown Left)

                    "ArrowRight" ->
                        D.succeed (KeyDown Right)

                    "Escape" ->
                        D.succeed EscPressed

                    _ ->
                        D.fail "Not a control key"
            )


subscriptions : Model -> Sub Msg
subscriptions model =
    Browser.Events.onKeyDown keyDecoder



-- ============================================================
-- 10. INIT
-- ============================================================


init : () -> ( Model, Cmd Msg )
init _ =
    let
        initialModel =
            { knightK = { file = 0, rank = 0 }
            , knightJ = { file = 7, rank = 7 }
            , currentPlayer = Player1
            , pendingKey = Nothing
            , message = "Loading random positions..."
            , status = Playing
            , minStartDistance = 4
            }
    in
    ( initialModel, newPositionsCmd initialModel)
            



-- ============================================================
-- 11. MAIN
-- ============================================================


main : Program () Model Msg
main =
    Browser.element
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        }



-- ============================================================
-- 12. EXPLANATION OF CONCEPTS USED
-- ============================================================
{-
   This game demonstrates several key functional programming concepts:

   ┌─────────────────────────────────────────────────────────────────┐
   │ DATA TYPES (Slides 13-15, 21-25)                              │
   ├─────────────────────────────────────────────────────────────────┤
   │ Position         – Product type (record)                     │
   │ KnightId         – Sum type (K or J)                        │
   │ Direction        – Sum type (Up, Down, Left, Right)         │
   │ Player           – Sum type (Player1 or Player2)            │
   │ GameStatus       – Sum type (Playing, Player1Wins, Player2Wins)│
   │ Model            – Product type (record)                    │
   └─────────────────────────────────────────────────────────────────┘

   ┌─────────────────────────────────────────────────────────────────┐
   │ PATTERN MATCHING (Slide 27, 59)                              │
   ├─────────────────────────────────────────────────────────────────┤
   │ case model.currentPlayer of ...                              │
   │ case model.pendingKey of ...                                │
   │ case (firstKey, secondKey) of ...                           │
   │ All functions use pattern matching to extract data.          │
   └─────────────────────────────────────────────────────────────────┘

   ┌─────────────────────────────────────────────────────────────────┐
   │ HIGHER-ORDER FUNCTIONS (Slide 44-46)                         │
   ├─────────────────────────────────────────────────────────────────┤
   │ List.map        – Build the board rows                      │
   │ List.filterMap  – Filter valid moves                        │
   │ List.andThen    – Chain random generators                   │
   └─────────────────────────────────────────────────────────────────┘

   ┌─────────────────────────────────────────────────────────────────┐
   │ MAYBE (Slide 12, 47-50)                                      │
   ├─────────────────────────────────────────────────────────────────┤
   │ executeMove returns Maybe Position                           │
   │ applyMove returns Maybe Position                             │
   │ Model.pendingKey is Maybe Direction                         │
   │ Used to represent "no valid move" and "no key pressed".     │
   └─────────────────────────────────────────────────────────────────┘

   ┌─────────────────────────────────────────────────────────────────┐
   │ THE ELM ARCHITECTURE (Slide 10, 45)                          │
   ├─────────────────────────────────────────────────────────────────┤
   │ Model   – Holds all game state                              │
   │ Update  – Processes messages (KeyDown, EscPressed, etc.)    │
   │ View    – Renders the board and controls                    │
   │ Subscriptions – Listens for keyboard events                 │
   │ Commands – Generates random positions (Cmd)                 │
   └─────────────────────────────────────────────────────────────────┘
-}
