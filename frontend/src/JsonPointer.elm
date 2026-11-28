module JsonPointer exposing (Error(..), Pointer, decoder, errorToString, fromTokens, isProperPrefixOf, parse, toString, tokens)

{-| RFC 6901 JSON Pointers in string form, not URI fragment form. Tokens remain
strings: their meaning as object keys or array indices depends on the document.
-}

import Json.Decode as D
import Parser.Advanced as Parser exposing ((|.), (|=))


{-| A pointer represented by decoded reference tokens. The empty list names the root.
-}
type Pointer
    = Pointer (List String)


{-| Invalid string-form pointer syntax.
-}
type Error
    = MissingLeadingSlash
    | InvalidEscape


{-| Grammar rules carrying pointer-specific failures without contextual annotations.
-}
type alias PointerParser a =
    Parser.Parser () Error a


{-| Parse an entire string as a root pointer or slash-prefixed reference tokens.
-}
parse : String -> Result Error Pointer
parse source =
    Parser.run pointer source
        |> Result.mapError (List.head >> Maybe.map .problem >> Maybe.withDefault InvalidEscape)


{-| Zero or more reference tokens; require end-of-input rather than accepting a prefix.
-}
pointer : PointerParser Pointer
pointer =
    Parser.loop []
        (\reversed ->
            Parser.oneOf
                [ Parser.succeed (\part -> Parser.Loop (part :: reversed))
                    |. Parser.symbol (Parser.Token "/" MissingLeadingSlash)
                    |= referenceToken
                , Parser.succeed (Parser.Done reversed)
                    |. Parser.end MissingLeadingSlash
                ]
        )
        |> Parser.map (List.reverse >> Pointer)


{-| Concatenate literal runs and decoded escapes, preserving empty reference tokens.
-}
referenceToken : PointerParser String
referenceToken =
    Parser.loop []
        (\reversed ->
            Parser.oneOf
                [ Parser.map (\piece -> Parser.Loop (piece :: reversed)) tokenPiece
                , Parser.succeed (Parser.Done reversed)
                ]
        )
        |> Parser.map (List.reverse >> String.concat)


{-| Consume a nonempty literal run or a committed escape; decoded text is never reparsed.
-}
tokenPiece : PointerParser String
tokenPiece =
    Parser.oneOf
        [ Parser.getChompedString
            (Parser.chompIf isUnescaped InvalidEscape
                |. Parser.chompWhile isUnescaped
            )
        , Parser.succeed identity
            |. Parser.symbol (Parser.Token "~" InvalidEscape)
            |= Parser.oneOf
                [ Parser.succeed "~" |. Parser.symbol (Parser.Token "0" InvalidEscape)
                , Parser.succeed "/" |. Parser.symbol (Parser.Token "1" InvalidEscape)
                ]
        ]


{-| Only the separator and escape marker are excluded from literal token contents.
-}
isUnescaped : Char -> Bool
isUnescaped char =
    char /= '/' && char /= '~'


{-| Construct a pointer from already decoded tokens; every string is a valid token.
-}
fromTokens : List String -> Pointer
fromTokens =
    Pointer


{-| Inspect decoded reference tokens without interpreting them as array indices.
-}
tokens : Pointer -> List String
tokens (Pointer parts) =
    parts


{-| Encode string-form syntax, escaping each token independently.
-}
toString : Pointer -> String
toString (Pointer parts) =
    parts
        |> List.map (\token -> "/" ++ (token |> String.replace "~" "~0" |> String.replace "/" "~1"))
        |> String.concat


{-| Whether the second pointer names a strict descendant of the first.
-}
isProperPrefixOf : Pointer -> Pointer -> Bool
isProperPrefixOf (Pointer prefix) (Pointer path) =
    prefix /= path && List.take (List.length prefix) path == prefix


{-| Decode the JSON string layer before interpreting pointer escapes.
-}
decoder : D.Decoder Pointer
decoder =
    D.string
        |> D.andThen
            (\source ->
                case parse source of
                    Ok value ->
                        D.succeed value

                    Err error ->
                        D.fail (errorToString error)
            )


{-| Describe a syntax error without document-specific context.
-}
errorToString : Error -> String
errorToString error =
    case error of
        MissingLeadingSlash ->
            "JSON Pointer must be empty or start with /"

        InvalidEscape ->
            "Invalid JSON Pointer escape"
