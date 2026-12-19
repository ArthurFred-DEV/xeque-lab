module ChessTest exposing (suite)

import Chess exposing (..)
import Expect
import Main exposing (studies)
import Test exposing (Test, describe, test)


fixtures =
    [ ( "f6h6", 18, 0 )
    , ( "g7a7", 17, 0 )
    , ( "b3g8", 29, 0 )
    , ( "d4h4", 30, 0 )
    , ( "e5g6", 25, 0 )
    , ( "d5a8", 29, 0 )
    , ( "d5e6", 29, 2 )
    , ( "g4f4", 27, 2 )
    , ( "h6g6", 16, 2 )
    , ( "d3h7", 31, 3 )
    , ( "a4b3", 23, 2 )
    ]


verify fen ( key, count, branches ) =
    test ("unique key " ++ key) <|
        \_ ->
            case parse fen of
                Err e ->
                    Expect.fail e

                Ok pos ->
                    case solve pos of
                        [ proof ] ->
                            let
                                next =
                                    play pos proof.first

                                mate p =
                                    checked p p.white && List.isEmpty (legal p)

                                valid ( move, finishes ) =
                                    not (List.isEmpty finishes) && List.all (\finish -> mate (play (play next move) finish)) finishes
                            in
                            Expect.all
                                [ \_ -> Expect.equal key (notation proof.first)
                                , \_ -> Expect.equal count (List.length (legal pos))
                                , \_ -> Expect.equal branches (List.length proof.replies)
                                , \_ -> Expect.equal (legal next) (List.map Tuple.first proof.replies)
                                , \_ ->
                                    Expect.equal True
                                        (if branches == 0 then
                                            mate next

                                         else
                                            List.all valid proof.replies
                                        )
                                ]
                                ()

                        _ ->
                            Expect.fail "Expected exactly one winning key"


suite : Test
suite =
    describe "Endgame search"
        (List.map2 verify studies fixtures
            ++ [ test "reject ambiguous or unsupported boards" <|
                    \_ ->
                        [ "8/8/8/8/8/8/8/8 w - - 0 1"
                        , "8/8/8/8/8/8/8/kK6 w - - 0 1"
                        , "k7/8/8/8/8/8/8/4K3 w K - 0 1"
                        , "k7/8/8/8/8/8/8/4K2P w - - 0 1"
                        , "k7/8/8/8/8/8/8/Q3K3 w - - 0 1"
                        , "k7/8/8/8/8/8/8/4K21 w - - 0 1"
                        , "8/8/8/8/8/8/8/k3K1 w - - 0 1"
                        , "8/8/8/8/8/8/8/k3K3 w - - 0 -1"
                        ]
                            |> List.filterMap (parse >> Result.toMaybe)
                            |> Expect.equal []
               , test "stalemate is never a forced mate" <|
                    \_ ->
                        parse "k7/8/1QK5/8/8/8/8/8 b - - 0 1"
                            |> Result.map (\p -> ( checked p False, legal p, solve p ))
                            |> Expect.equal (Ok ( False, [], [] ))
               , test "black can deliver a mate" <|
                    \_ ->
                        parse "4K3/8/3k4/8/8/1q6/8/8 b - - 0 1"
                            |> Result.map (mates >> List.map notation)
                            |> Expect.equal (Ok [ "b3g8" ])
               , test "bare kings never mate" <|
                    \_ ->
                        parse "k7/8/8/8/8/8/8/7K w - - 0 1" |> Result.map solve |> Expect.equal (Ok [])
               , test "a pinned rook cannot expose its king" <|
                    \_ ->
                        parse "k3r3/8/8/8/8/8/4R3/4K3 w - - 0 1"
                            |> Result.map (legal >> List.map notation >> List.member "e2f2")
                            |> Expect.equal (Ok False)
               ]
        )
