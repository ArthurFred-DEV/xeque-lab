module Chess exposing (Move, Position, Proof, at, checked, legal, mates, notation, parse, play, refutation, solve, square)

{-| Exact endgame search on a small, immutable piece list. Coordinates
are (file, rank), both zero-based, starting at a1. No pawn or castling state.
-}


type alias Square =
    ( Int, Int )


type alias Move =
    ( Square, Square )


type alias Position =
    { board : List ( Square, Char ), white : Bool }


type alias Proof =
    { first : Move, replies : List ( Move, List Move ) }


inside ( x, y ) =
    x >= 0 && x < 8 && y >= 0 && y < 8


square ( x, y ) =
    String.fromChar (Char.fromCode (97 + x)) ++ String.fromInt (1 + y)


notation ( src, dst ) =
    square src ++ square dst


at : Position -> Square -> Maybe Char
at pos sq =
    pos.board |> List.filter (\( s, _ ) -> s == sq) |> List.head |> Maybe.map Tuple.second


play : Position -> Move -> Position
play pos ( src, dst ) =
    case at pos src of
        Nothing ->
            pos

        Just c ->
            { white = not pos.white
            , board = ( dst, c ) :: List.filter (\( s, _ ) -> s /= src && s /= dst) pos.board
            }


orthogonal =
    [ ( 1, 0 ), ( -1, 0 ), ( 0, 1 ), ( 0, -1 ) ]


diagonal =
    [ ( 1, 1 ), ( 1, -1 ), ( -1, 1 ), ( -1, -1 ) ]


knight =
    [ ( 2, 1 ), ( 2, -1 ), ( -2, 1 ), ( -2, -1 ), ( 1, 2 ), ( 1, -2 ), ( -1, 2 ), ( -1, -2 ) ]



-- Pseudo-attacks include the first occupied square, even if friendly.
-- Pins do not remove a piece's attacks on the opposing king.


attacks : Position -> ( Square, Char ) -> List Square
attacks pos ( ( x, y ), piece ) =
    let
        ray ( dx, dy ) long step =
            let
                s =
                    ( x + step * dx, y + step * dy )
            in
            if not (inside s) then
                []

            else if long && at pos s == Nothing then
                s :: ray ( dx, dy ) long (step + 1)

            else
                [ s ]

        lines long =
            List.concatMap (\dir -> ray dir long 1)
    in
    case Char.toUpper piece of
        'Q' ->
            lines True (orthogonal ++ diagonal)

        'K' ->
            lines False (orthogonal ++ diagonal)

        'R' ->
            lines True orthogonal

        'B' ->
            lines True diagonal

        'N' ->
            lines False knight

        _ ->
            []


checked : Position -> Bool -> Bool
checked pos white =
    let
        king =
            if white then
                'K'

            else
                'k'

        location =
            List.filter (\( _, piece ) -> piece == king) pos.board
    in
    case location of
        [ ( sq, _ ) ] ->
            List.any (\(( _, c ) as p) -> Char.isUpper c /= white && List.member sq (attacks pos p)) pos.board

        _ ->
            True


legal : Position -> List Move
legal pos =
    let
        possible (( src, c ) as p) =
            if Char.isUpper c /= pos.white then
                []

            else
                attacks pos p
                    |> List.filterMap
                        (\dst ->
                            let
                                capture =
                                    case at pos dst of
                                        Nothing ->
                                            True

                                        Just other ->
                                            Char.isUpper other /= pos.white && Char.toUpper other /= 'K'
                            in
                            if capture && not (checked (play pos ( src, dst )) pos.white) then
                                Just ( src, dst )

                            else
                                Nothing
                        )
    in
    List.concatMap possible pos.board


isMate pos =
    checked pos pos.white && List.isEmpty (legal pos)


mates : Position -> List Move
mates pos =
    legal pos |> List.filter (\move -> isMate (play pos move))



-- Universal branch. Stop at the first escape, keep every continuation
-- for a winning key so that the learner can try each defence.


prove : Position -> List Move -> List ( Move, List Move ) -> Maybe (List ( Move, List Move ))
prove pos defenses acc =
    case defenses of
        [] ->
            Just (List.reverse acc)

        reply :: rest ->
            case mates (play pos reply) of
                [] ->
                    Nothing

                wins ->
                    prove pos rest (( reply, wins ) :: acc)


solve : Position -> List Proof
solve pos =
    let
        checkKey key =
            let
                after =
                    play pos key
            in
            case legal after of
                [] ->
                    Nothing

                responses ->
                    Maybe.map (Proof key) (prove after responses [])
    in
    case mates pos of
        [] ->
            List.filterMap checkKey (legal pos)

        immediate ->
            List.map (\m -> Proof m []) immediate


refutation : Position -> Maybe Move
refutation after =
    let
        find rest =
            case rest of
                [] ->
                    Nothing

                reply :: tail ->
                    if List.isEmpty (mates (play after reply)) then
                        Just reply

                    else
                        find tail
    in
    find (legal after)


parseRank y chars =
    let
        walk x gap entries rest =
            case rest of
                [] ->
                    if x == 8 then
                        Just entries

                    else
                        Nothing

                c :: tail ->
                    if x >= 8 then
                        Nothing

                    else if c >= '1' && c <= '8' && not gap then
                        walk (x + Char.toCode c - 48) True entries tail

                    else if String.contains (String.fromChar c) "KQRBNkqrbn" then
                        walk (x + 1) False (( ( x, y ), c ) :: entries) tail

                    else
                        Nothing
    in
    walk 0 False [] (String.toList chars)


parse : String -> Result String Position
parse fen =
    case String.words fen of
        [ placement, side, "-", "-", half, full ] ->
            let
                ranks =
                    String.split "/" placement

                rows =
                    List.indexedMap (\i rank -> parseRank (7 - i) rank) ranks

                pieces =
                    List.concat (List.filterMap identity rows)

                pos =
                    { board = pieces, white = side == "w" }

                count k =
                    List.length (List.filter (\( _, c ) -> c == k) pieces)

                valid min raw =
                    String.all Char.isDigit raw && Maybe.withDefault -1 (String.toInt raw) >= min
            in
            if List.length rows /= 8 || List.member Nothing rows then
                Err "Use oito fileiras válidas, sem peões."

            else if not (List.member side [ "w", "b" ] && valid 0 half && valid 1 full) then
                Err "Confira o lado a jogar e os contadores."

            else if count 'K' /= 1 || count 'k' /= 1 || List.length pieces > 6 then
                Err "Use um rei de cada cor e no máximo seis peças no total."

            else if checked pos (not pos.white) then
                Err "O rei de quem acabou de jogar está em xeque."

            else
                Ok pos

        _ ->
            Err "Informe os seis campos FEN, sem roque ou en passant."
