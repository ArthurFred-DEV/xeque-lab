module Main exposing (main, studies)

import Browser
import Chess exposing (Move, Position, Proof, at, checked, legal, notation, parse, play, solve, square)
import Html exposing (Html, a, button, div, footer, h1, h2, header, input, main_, p, span, strong, text)
import Html.Attributes exposing (attribute, class, disabled, href, id, title, value)
import Html.Events exposing (onClick, onInput)


studies =
    [ "3r4/8/5R2/6Bk/5K2/8/8/8 w - - 0 1"
    , "8/6R1/8/8/8/8/8/k1K5 w - - 0 1"
    , "4k3/8/3K4/8/8/1Q6/8/8 w - - 0 1"
    , "6r1/5K1k/8/8/3Q4/8/8/8 w - - 0 1"
    , "5K1k/2R5/8/4N3/8/8/8/8 w - - 0 1"
    , "8/8/k7/2KQ4/8/7n/8/8 w - - 0 1"
    , "4k3/Q7/8/3K4/8/8/8/8 w - - 0 1"
    , "1k6/8/1K6/8/6Q1/8/6r1/8 w - - 0 1"
    , "2RN2k1/8/7K/8/8/8/8/8 w - - 0 1"
    , "5k1n/8/4K3/8/8/3Q4/8/8 w - - 0 1"
    , "8/8/8/3R4/K7/1r3B2/8/1k6 w - - 0 1"
    ]


type alias Model =
    { index : Int
    , fen : String
    , draft : String
    , editing : Bool
    , error : String
    , original : Position
    , pos : Position
    , proofs : List Proof
    , proof : Maybe Proof
    , selected : Maybe ( Int, Int )
    , reply : Maybe Move
    , won : Maybe Move
    , reveal : Bool
    , note : String
    , flipped : Bool
    , done : List Int
    }


type Msg
    = Study Int
    | Select ( Int, Int )
    | Reply Proof Move
    | Flip
    | Hint
    | Reset
    | Edit
    | Draft String
    | Analyze
    | Reveal


init index fen pos done =
    { index = index
    , fen = fen
    , draft = fen
    , editing = False
    , error = ""
    , original = pos
    , pos = pos
    , proofs = solve pos
    , proof = Nothing
    , selected = Nothing
    , reply = Nothing
    , won = Nothing
    , reveal = False
    , note = ""
    , flipped = not pos.white
    , done = done
    }


study n done =
    let
        index =
            modBy (List.length studies) n

        fen =
            List.drop index studies |> List.head |> Maybe.withDefault ""
    in
    init index fen (parse fen |> Result.withDefault { board = [], white = True }) done


afterReply model proof reply =
    { model
        | pos = play (play model.original proof.first) reply
        , selected = Nothing
        , proof = Just proof
        , reply = Just reply
        , won = Nothing
        , note = ""
        , reveal = False
    }


finish m move =
    { m
        | pos = play m.pos move
        , won = Just move
        , selected = Nothing
        , note = ""
        , done =
            if m.index < 0 || List.member m.index m.done then
                m.done

            else
                m.index :: m.done
    }


attempt move m =
    let
        after =
            play m.pos move

        wrong msg =
            { m | selected = Nothing, note = msg }
    in
    case m.proof of
        Just _ ->
            if List.member move (Chess.mates m.pos) then
                finish m move

            else
                wrong "Ainda há uma saída. Tente fechar as casas de fuga do rei."

        Nothing ->
            case List.filter (\proof -> proof.first == move) m.proofs |> List.head of
                Just proof ->
                    case proof.replies of
                        [] ->
                            finish m move

                        ( reply, _ ) :: _ ->
                            afterReply m proof reply

                Nothing ->
                    if List.isEmpty (legal after) then
                        wrong "Afogamento. O rei não tem saída, mas também não está em xeque."

                    else if List.any (\k -> k.replies == []) m.proofs then
                        wrong "Esse lance não dá mate. Você pode terminar em um lance."

                    else
                        case Chess.refutation after of
                            Just escape ->
                                wrong ("A defesa " ++ notation escape ++ " impede o mate imediato. Tente outra ideia.")

                            Nothing ->
                                wrong "Procure uma continuação mais curta."


winning m =
    case m.proof of
        Just _ ->
            Chess.mates m.pos

        Nothing ->
            List.map .first m.proofs


update msg m =
    case msg of
        Study n ->
            study n m.done

        Reset ->
            { m | pos = m.original, selected = Nothing, proof = Nothing, reply = Nothing, won = Nothing, note = "", reveal = False }

        Reply proof move ->
            afterReply m proof move

        Flip ->
            { m | flipped = not m.flipped }

        Hint ->
            case List.head (winning m) of
                Just ( s, _ ) ->
                    { m | selected = Just s, note = "Comece com a peça de " ++ square s ++ "." }

                Nothing ->
                    m

        Reveal ->
            { m | reveal = not m.reveal, note = "" }

        Edit ->
            { m | editing = not m.editing, draft = m.fen, error = "" }

        Draft s ->
            { m | draft = s, error = "" }

        Analyze ->
            case parse m.draft of
                Ok pos ->
                    init -1 m.draft pos m.done

                Err message ->
                    { m | error = message }

        Select s ->
            if m.won /= Nothing || List.isEmpty m.proofs then
                m

            else if (at m.pos s |> Maybe.map Char.isUpper) == Just m.pos.white then
                { m
                    | selected =
                        if m.selected == Just s then
                            Nothing

                        else
                            Just s
                    , note = ""
                }

            else
                case m.selected of
                    Nothing ->
                        m

                    Just src ->
                        if List.member ( src, s ) (legal m.pos) then
                            attempt ( src, s ) m

                        else
                            { m | selected = Nothing }


piece c =
    case Char.toUpper c of
        'K' ->
            ( "king", "Rei" )

        'Q' ->
            ( "queen", "Dama" )

        'R' ->
            ( "rook", "Torre" )

        'B' ->
            ( "bishop", "Bispo" )

        _ ->
            ( "knight", "Cavalo" )


board m =
    let
        coords =
            List.range 0 7

        order =
            if m.flipped then
                List.reverse coords

            else
                coords

        targets =
            case m.selected of
                Nothing ->
                    []

                Just src ->
                    legal m.pos |> List.filter (\( s, _ ) -> s == src) |> List.map Tuple.second

        lastMove =
            if m.won /= Nothing then
                m.won

            else
                m.reply

        cell x y =
            let
                s =
                    ( x, y )

                mark =
                    if m.selected == Just s then
                        " picked"

                    else if List.member s targets then
                        " target"

                    else if Maybe.map (\( from, to ) -> from == s || to == s) lastMove == Just True then
                        " played"

                    else
                        ""

                shade =
                    if modBy 2 (x + y) == 0 then
                        " dark"

                    else
                        " light"

                ( name, content ) =
                    case at m.pos s of
                        Nothing ->
                            ( "", text "" )

                        Just c ->
                            let
                                ( symbol, label ) =
                                    piece c

                                color =
                                    if Char.isUpper c then
                                        "white"

                                    else
                                        "black"
                            in
                            ( label
                                ++ (if color == "white" then
                                        " · brancas"

                                    else
                                        " · pretas"
                                   )
                            , span [ class ("piece " ++ color ++ " " ++ symbol), attribute "aria-hidden" "true" ] []
                            )

                rank =
                    if
                        x
                            == (if m.flipped then
                                    7

                                else
                                    0
                               )
                    then
                        String.fromInt (y + 1)

                    else
                        ""

                file =
                    if
                        y
                            == (if m.flipped then
                                    7

                                else
                                    0
                               )
                    then
                        String.left 1 (square s)

                    else
                        ""
            in
            button [ class ("cell" ++ shade ++ mark), attribute "aria-label" (square s ++ " " ++ name), attribute "data-square" (square s), onClick (Select s) ]
                [ span [ class "rank" ] [ text rank ], content, span [ class "file" ] [ text file ] ]
    in
    div [ class "frame" ] [ div [ class "board" ] (List.concatMap (\y -> List.map (\x -> cell x y) order) (List.reverse order)) ]


btn style label action =
    button [ class style, onClick action ] [ text label ]


padded i =
    String.padLeft 2 '0' (String.fromInt i)


editor m =
    if not m.editing then
        text ""

    else
        div [ class "editor" ]
            [ h2 [] [ text "Analisar posição FEN" ]
            , p [] [ text "Cole uma FEN com os seis campos e até seis peças, incluindo os dois reis. Use posições sem peões, roque ou en passant." ]
            , input [ attribute "aria-label" "Posição FEN", value m.draft, onInput Draft ] []
            , p [ class "warning", attribute "aria-live" "polite" ] [ text m.error ]
            , div [ class "row" ] [ btn "plain" "Cancelar" Edit, btn "primary" "Buscar mate" Analyze ]
            ]


variants m =
    case m.proof of
        Nothing ->
            text ""

        Just proof ->
            div [ class "replies" ]
                [ p [] [ text ("Defesas após " ++ displayMove proof.first) ]
                , div [ class "row wrap" ]
                    (List.map
                        (\( move, _ ) ->
                            btn
                                (if Just move == m.reply then
                                    "accent"

                                 else
                                    "plain"
                                )
                                (notation move)
                                (Reply proof move)
                        )
                        proof.replies
                    )
                ]


displayMove ( source, target ) =
    square source ++ " → " ++ square target


playPanel m =
    let
        mateOne =
            List.any (\key -> List.isEmpty key.replies) m.proofs

        outcome =
            if List.isEmpty (legal m.original) then
                if checked m.original m.original.white then
                    "Posição de mate"

                else
                    "Afogamento"

            else
                "Sem mate em até dois"

        description =
            if m.won /= Nothing then
                "Xeque-mate!"

            else if List.isEmpty m.proofs then
                outcome

            else if mateOne || m.reply /= Nothing then
                "Mate em um"

            else
                "Mate em dois"

        explanation =
            if m.won /= Nothing then
                "Com " ++ (Maybe.map displayMove m.won |> Maybe.withDefault "") ++ ", o rei fica em xeque e sem defesa."

            else if List.isEmpty (legal m.original) then
                if checked m.original m.original.white then
                    "O rei já está em xeque e não há nenhum lance legal."

                else
                    "Sem xeque e sem lances legais, a partida termina empatada."

            else if List.isEmpty m.proofs then
                "A análise considera até dois lances de ataque e uma resposta. Um mate mais longo ainda pode ser possível."

            else if m.reply /= Nothing then
                "A resposta está marcada no tabuleiro. Encontre o lance final."

            else if mateOne then
                "Escolha uma peça e toque na casa de destino para dar xeque-mate."

            else
                "Encontre um primeiro lance que garanta o mate contra qualquer resposta."

        status =
            if m.original.white then
                "Brancas jogam"

            else
                "Pretas jogam"

        active =
            not (List.isEmpty m.proofs) && m.won == Nothing
    in
    div [ class "panel" ]
        [ div [ class "row apart pager" ]
            [ span [ class "eyebrow" ]
                [ text
                    (if m.index < 0 then
                        "Análise livre"

                     else
                        "Estudo " ++ padded (m.index + 1) ++ " / " ++ padded (List.length studies)
                    )
                ]
            , div [ class "row" ] [ button [ class "nav prev", onClick (Study (max 0 m.index - 1)), title "Estudo anterior", attribute "aria-label" "Estudo anterior" ] [], button [ class "nav", onClick (Study (m.index + 1)), title "Próximo estudo", attribute "aria-label" "Próximo estudo" ] [] ]
            ]
        , h1 [ attribute "aria-live" "polite" ] [ text description ]
        , if active then
            div [ class "side" ]
                [ span
                    [ class
                        (if m.original.white then
                            "dot"

                         else
                            "dot filled"
                        )
                    ]
                    []
                , text status
                ]

          else
            text ""
        , p [ class "instructions" ] [ text explanation ]
        , variants m
        , div [ attribute "aria-live" "polite", class "warning" ] [ text m.note ]
        , if active then
            div [ class "row actions" ]
                [ btn "primary hint" "Pedir dica" Hint
                , btn "plain eye"
                    (if m.reveal then
                        "Ocultar solução"

                     else
                        "Ver solução"
                    )
                    Reveal
                ]

          else
            btn "primary nav next" "Próximo estudo" (Study (m.index + 1))
        , if m.reveal && active then
            div [ class "solutions", attribute "aria-live" "polite" ]
                [ strong []
                    [ text
                        (if List.length (winning m) == 1 then
                            "Lance vencedor"

                         else
                            "Lances vencedores"
                        )
                    ]
                , p [] [ text (String.join "  ·  " (List.map displayMove (winning m))) ]
                ]

          else
            text ""
        , div [ class "studies" ]
            [ div [ class "row apart" ] [ strong [] [ text "Índice de finais" ], span [] [ text (String.fromInt (List.length m.done) ++ " de " ++ String.fromInt (List.length studies) ++ " resolvidos") ] ]
            , div [ class "numbers" ]
                (List.indexedMap
                    (\i _ ->
                        button
                            [ class
                                ((if i == m.index then
                                    "current "

                                  else
                                    ""
                                 )
                                    ++ (if List.member i m.done then
                                            "done"

                                        else
                                            ""
                                       )
                                )
                            , onClick (Study i)
                            , attribute "aria-current"
                                (if m.index == i then
                                    "true"

                                 else
                                    "false"
                                )
                            , attribute "aria-label"
                                ("Estudo "
                                    ++ padded (i + 1)
                                    ++ (if List.member i m.done then
                                            ", resolvido"

                                        else
                                            ""
                                       )
                                )
                            ]
                            [ text (padded (i + 1)) ]
                    )
                    studies
                )
            ]
        ]


view m =
    div [ class "app" ]
        [ header []
            [ div [ class "logo" ] [ text "Xeque", strong [] [ text "Lab" ] ]
            , span [ class "masthead" ] [ text "Caderno de xadrez" ]
            , btn "plain fen"
                (if m.editing then
                    "Fechar análise"

                 else
                    "Analisar FEN"
                )
                Edit
            ]
        , editor m
        , main_ []
            [ div [ class "left" ] [ board m, div [ class "row apart below" ] [ btn "bare reset" "Reiniciar" Reset, btn "bare flip" "Girar tabuleiro" Flip ] ]
            , playPanel m
            ]
        , footer [] [ text "Busca exata de mate em até dois lances", a [ href "https://github.com/ArthurFred-DEV/xeque-lab" ] [ text "Código no GitHub ↗" ] ]
        ]


main : Program () Model Msg
main =
    Browser.sandbox { init = study 0 [], update = update, view = view }
