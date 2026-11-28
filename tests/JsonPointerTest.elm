module JsonPointerTest exposing (tests)

{-| RFC 6901 syntax, token boundaries, and serialization invariants.
-}

import Expect
import Fuzz
import Json.Decode as D
import JsonPointer as Pointer
import Test exposing (Test, describe, fuzz, test)


{-| Cover root and empty keys, literal token contents, and strict escaping.
-}
tests : Test
tests =
    describe "JSON Pointer"
        [ test "decode tokens once without interpreting their contents"
            (\_ ->
                [ "", "/", "//", "/a~1b/m~0n/~01", "/01/-/%20/雪" ]
                    |> List.map (Pointer.parse >> Result.map Pointer.tokens)
                    |> Expect.equal
                        [ Ok []
                        , Ok [ "" ]
                        , Ok [ "", "" ]
                        , Ok [ "a/b", "m~n", "~1" ]
                        , Ok [ "01", "-", "%20", "雪" ]
                        ]
            )
        , test "reject missing separators, URI fragments, and malformed escapes"
            (\_ ->
                [ "a", "#/a", "/~", "/~2", "/x~", "/~~0", "/valid/~2/rest", "/~01~" ]
                    |> List.map Pointer.parse
                    |> Expect.equal
                        [ Err Pointer.MissingLeadingSlash
                        , Err Pointer.MissingLeadingSlash
                        , Err Pointer.InvalidEscape
                        , Err Pointer.InvalidEscape
                        , Err Pointer.InvalidEscape
                        , Err Pointer.InvalidEscape
                        , Err Pointer.InvalidEscape
                        , Err Pointer.InvalidEscape
                        ]
            )
        , test "decode JSON escapes before pointer escapes, preserving controls and Unicode"
            (\_ ->
                [ "\"/i\\\\j\"", "\"/k\\\"l\"", "\"/\\u007e1\"", "\"/\\\\u007e1\"", "\"/\\u0000\"", "\"/\\uD800\\uDC00\"", "\"/\\uDBFF\\uDFFF\"" ]
                    |> List.map (D.decodeString Pointer.decoder >> Result.map Pointer.tokens >> Result.mapError D.errorToString)
                    |> Expect.equal
                        [ Ok [ "i\\j" ]
                        , Ok [ "k\"l" ]
                        , Ok [ "/" ]
                        , Ok [ "\\u007e1" ]
                        , Ok [ String.fromChar (Char.fromCode 0) ]
                        , Ok [ String.fromChar (Char.fromCode 0x00010000) ]
                        , Ok [ String.fromChar (Char.fromCode 0x0010FFFF) ]
                        ]
            )
        , test "long sequences of tokens and escapes do not require recursive parser nesting"
            (\_ ->
                Expect.equal ( Ok 10000, Ok [ String.repeat 10000 "~" ] )
                    ( Pointer.parse (String.repeat 10000 "/") |> Result.map (Pointer.tokens >> List.length)
                    , Pointer.parse ("/" ++ String.repeat 10000 "~0") |> Result.map Pointer.tokens
                    )
            )
        , fuzz (Fuzz.list Fuzz.string)
            "decoded tokens round-trip through string syntax"
            (\tokens ->
                tokens
                    |> Pointer.fromTokens
                    |> Pointer.toString
                    |> Pointer.parse
                    |> Result.map Pointer.tokens
                    |> Expect.equal (Ok tokens)
            )
        , test "strict descendants respect token boundaries, including the root and empty keys"
            (\_ ->
                [ ( [], [ "a" ] )
                , ( [], [] )
                , ( [ "a" ], [ "a" ] )
                , ( [ "a" ], [ "ab" ] )
                , ( [ "a" ], [ "a", "" ] )
                , ( [ "" ], [ "", "a" ] )
                , ( [ "a/b" ], [ "a", "b" ] )
                ]
                    |> List.map (\( prefix, path ) -> Pointer.isStrictPrefixOf (Pointer.fromTokens prefix) (Pointer.fromTokens path))
                    |> Expect.equal [ True, False, False, False, True, True, False ]
            )
        ]
