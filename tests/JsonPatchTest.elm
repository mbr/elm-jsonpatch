module JsonPatchTest exposing (tests)

{-| Contract edges for patch operations and batches.
-}

import Expect
import Json.Decode as D
import Json.Encode as E
import JsonPatch
import Test exposing (Test, describe, test)


{-| Apply a textual patch to a textual document for compact protocol fixtures.
-}
patch : String -> String -> Result String String
patch operations document =
    Result.map2 Tuple.pair (D.decodeString JsonPatch.decoder operations) (D.decodeString D.value document)
        |> Result.mapError D.errorToString
        |> Result.andThen (\( ops, value ) -> JsonPatch.apply ops value |> Result.mapError JsonPatch.errorToString)
        |> Result.map (E.encode 0)


{-| Exercise an array-index token through an insertion, preserving arbitrary token text.
-}
insertAt : String -> Result String String
insertAt token =
    E.list identity
        [ E.object
            [ ( "op", E.string "add" )
            , ( "path", E.string ("/" ++ token) )
            , ( "value", E.int 9 )
            ]
        ]
        |> E.encode 0
        |> (\operations -> patch operations "[0,1]")


{-| Cover every operation, pointer edges, failures, and batch validation.
-}
tests : Test
tests =
    describe "JsonPatch"
        [ test "all operations, escaped keys, and array move-after-removal"
            (\_ ->
                patch """[
                {"op":"add","path":"/a~1b/~0key/-","value":3},
                {"op":"move","from":"/a~1b/~0key/0","path":"/a~1b/~0key/2"},
                {"op":"copy","from":"/a~1b/~0key/0","path":"/copy"},
                {"op":"replace","path":"/copy","value":null},
                {"op":"test","path":"/copy","value":null},
                {"op":"remove","path":"/copy"}
            ]""" """{"a/b":{"~key":[1,2]}}"""
                    |> Expect.equal (Ok """{"a/b":{"~key":[2,3,1]}}""")
            )
        , test "root replacement and empty object key"
            (\_ ->
                patch """[{"op":"replace","path":"","value":{"":4}},{"op":"test","path":"/","value":4}]""" "null"
                    |> Expect.equal (Ok """{"":4}""")
            )
        , test "inserting null is distinct from deleting a child"
            (\_ ->
                [ ( """[{"op":"add","path":"/n","value":null}]""", """{"n":1}""" )
                , ( """[{"op":"add","path":"/0","value":null},{"op":"remove","path":"/1"}]""", "[0,1]" )
                , ( """[{"op":"add","path":"","value":{"n":null}}]""", "[]" )
                , ( """[{"op":"remove","path":""}]""", """{"n":1}""" )
                ]
                    |> List.map (\( operations, document ) -> patch operations document)
                    |> Expect.equal [ Ok """{"n":null}""", Ok "[null,1]", Ok """{"n":null}""", Ok "null" ]
            )
        , test "decoder rejects malformed patches before application"
            (\_ ->
                [ "null"
                , "{}"
                , "[1]"
                , "[{}]"
                , """[{"op":"bogus","path":""}]"""
                , """[{"op":"remove"}]"""
                , """[{"op":"remove","path":0}]"""
                , """[{"op":"remove","path":"not-a-pointer"}]"""
                , """[{"op":"add","path":"/~2","value":1}]"""
                , """[{"op":"add","path":"/a"}]"""
                , """[{"op":"replace","path":"/a"}]"""
                , """[{"op":"test","path":"/a"}]"""
                , """[{"op":"move","path":"/a"}]"""
                , """[{"op":"copy","path":"/a","from":0}]"""
                , """[{"op":"copy","path":"/a","from":"/~2"}]"""
                ]
                    |> List.map (D.decodeString JsonPatch.decoder >> Result.toMaybe)
                    |> List.all ((==) Nothing)
                    |> Expect.equal True
            )
        , test "a decoded patch is reusable and resolves paths against each document"
            (\_ ->
                case D.decodeString JsonPatch.decoder """[{"op":"replace","path":"/n","value":[null,{"nested":true}]}]""" of
                    Err error ->
                        Expect.fail (D.errorToString error)

                    Ok decoded ->
                        [ """{"n":0}""", """{"n":"old","kept":true}""", "{}" ]
                            |> List.map
                                (\source ->
                                    D.decodeString D.value source
                                        |> Result.mapError D.errorToString
                                        |> Result.andThen (JsonPatch.apply decoded >> Result.mapError JsonPatch.errorToString)
                                        |> Result.map (E.encode 0)
                                )
                            |> Expect.equal
                                [ Ok """{"n":[null,{"nested":true}]}"""
                                , Ok """{"kept":true,"n":[null,{"nested":true}]}"""
                                , Err "Patch operation 0: Missing member: n"
                                ]
            )
        , test "reject missing paths, invalid indices, descendant moves, and failed tests"
            (\_ ->
                [ """[{"op":"remove","path":"/missing"}]"""
                , """[{"op":"add","path":"/a/01","value":1}]"""
                , """[{"op":"add","path":"/a/3","value":1}]"""
                , """[{"op":"replace","path":"/a/-","value":1}]"""
                , """[{"op":"move","from":"/a","path":"/a/b"}]"""
                , """[{"op":"test","path":"/a","value":[2,1]}]"""
                , """[{"op":"test","path":"/a","value":[1]}]"""
                ]
                    |> List.map
                        (\ops ->
                            case patch ops """{"a":[1,2]}""" of
                                Err _ ->
                                    True

                                Ok _ ->
                                    False
                        )
                    |> List.all identity
                    |> Expect.equal True
            )
        , test "operation failures expose typed causes and positions"
            (\_ ->
                [ ( """{"op":"replace","path":"/a/01","value":0}""", JsonPatch.InvalidArrayIndex )
                , ( """{"op":"replace","path":"/a/2147483648","value":0}""", JsonPatch.ArrayIndexOverflow )
                , ( """{"op":"remove","path":"/a/2"}""", JsonPatch.ArrayIndexOutOfBounds )
                , ( """{"op":"remove","path":"/a/-"}""", JsonPatch.AppendNotAllowed )
                , ( """{"op":"remove","path":"/missing"}""", JsonPatch.MissingMember "missing" )
                , ( """{"op":"replace","path":"/scalar/child","value":0}""", JsonPatch.CannotTraverseScalar )
                , ( """{"op":"add","path":"/scalar/child","value":0}""", JsonPatch.CannotEditScalar )
                , ( """{"op":"move","from":"/a","path":"/a/0"}""", JsonPatch.MoveIntoDescendant )
                , ( """{"op":"test","path":"/scalar","value":1}""", JsonPatch.TestFailed )
                ]
                    |> List.map
                        (\( operation, expected ) _ ->
                            case Result.map2 Tuple.pair (D.decodeString JsonPatch.decoder ("[" ++ operation ++ "]")) (D.decodeString D.value """{"a":[0,1],"scalar":0}""") of
                                Err error ->
                                    Expect.fail (D.errorToString error)

                                Ok ( decoded, document ) ->
                                    JsonPatch.apply decoded document
                                        |> Result.map (always ())
                                        |> Expect.equal (Err (JsonPatch.InvalidOperation 0 expected))
                        )
                    |> (\checks -> Expect.all checks ())
            )
        , test "array insertion accepts zero, interior positions, numeric end, and append"
            (\_ ->
                List.map insertAt [ "0", "1", "2", "-" ]
                    |> Expect.equal [ Ok "[9,0,1]", Ok "[0,9,1]", Ok "[0,1,9]", Ok "[0,1,9]" ]
            )
        , test "array index syntax rejects noncanonical numbers and trailing input"
            (\_ ->
                [ "", "00", "01", "+1", "-1", "1.0", "1e0", "0x1", " 1", "1 ", "1\n", "--", String.fromChar (Char.fromCode 0x0661) ]
                    |> List.map insertAt
                    |> List.all (\result -> Result.toMaybe result == Nothing)
                    |> Expect.equal True
            )
        , test "bounds and integer representability are checked separately"
            (\_ ->
                List.map insertAt [ "3", "2147483647", "2147483648", "9007199254740993", String.repeat 1000 "9" ]
                    |> Expect.equal
                        [ Err "Patch operation 0: Array index out of bounds"
                        , Err "Patch operation 0: Array index out of bounds"
                        , Err "Patch operation 0: Array index exceeds supported integer range"
                        , Err "Patch operation 0: Array index exceeds supported integer range"
                        , Err "Patch operation 0: Array index exceeds supported integer range"
                        ]
            )
        , test "end positions cannot be read or removed, while object keys remain literal"
            (\_ ->
                Expect.equal ( True, Ok "{\"-\":1,\"01\":2}" )
                    ( [ """[{"op":"remove","path":"/2"}]"""
                      , """[{"op":"remove","path":"/-"}]"""
                      , """[{"op":"replace","path":"/2","value":9}]"""
                      , """[{"op":"copy","from":"/-","path":"/0"}]"""
                      , """[{"op":"copy","from":"/2","path":"/0"}]"""
                      ]
                        |> List.all (\operations -> Result.toMaybe (patch operations "[0,1]") == Nothing)
                    , patch """[{"op":"test","path":"/-","value":1},{"op":"test","path":"/01","value":2}]""" """{"-":1,"01":2}"""
                    )
            )
        , test "batches preserve ordering, accept empty input, and never return partial failure"
            (\_ ->
                [ "[]"
                , """[[{"op":"replace","path":"/n","value":"intermediate"}],[{"op":"replace","path":"/n","value":2}]]"""
                , """[[{"op":"replace","path":"/n","value":1}],[{"op":"remove","path":"/missing"}]]"""
                ]
                    |> List.map
                        (\operations ->
                            D.decodeString (D.list JsonPatch.decoder) operations
                                |> Result.mapError D.errorToString
                                |> Result.andThen
                                    (\patches ->
                                        JsonPatch.applyBatch patches (E.object [ ( "n", E.int 0 ) ])
                                            |> Result.mapError JsonPatch.errorToString
                                    )
                                |> Result.map (E.encode 0)
                        )
                    |> Expect.equal
                        [ Ok "{\"n\":0}"
                        , Ok "{\"n\":2}"
                        , Err "Patch operation 1: Missing member: missing"
                        ]
            )
        ]
