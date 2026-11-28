module JsonPointer exposing
    ( Pointer, parse, decoder, fromTokens, tokens, toString, isStrictPrefixOf
    , Error(..), errorToString
    )

{-| RFC 6901 JSON Pointers in string form, not URI fragment form. Tokens remain
strings: their meaning as object keys or array indices depends on the document.

@docs Pointer, parse, decoder, fromTokens, tokens, toString, isStrictPrefixOf
@docs Error, errorToString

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


{-| A complete pointer is zero or more slash-prefixed reference tokens.
-}
pointer : PointerParser Pointer
pointer =
    Parser.succeed Pointer
        |= many prefixedToken
        |. Parser.end MissingLeadingSlash


{-| Consume the separator before a reference token, which may itself be empty.
-}
prefixedToken : PointerParser String
prefixedToken =
    Parser.succeed identity
        |. Parser.symbol (Parser.Token "/" MissingLeadingSlash)
        |= referenceToken


{-| A reference token concatenates literal text and decoded escapes.
-}
referenceToken : PointerParser String
referenceToken =
    many (Parser.oneOf [ literalRun, escapedCharacter ])
        |> Parser.map String.concat


{-| Consume a nonempty literal run, stopping at separators and escape markers.
-}
literalRun : PointerParser String
literalRun =
    Parser.getChompedString
        (Parser.chompIf isLiteralTokenChar InvalidEscape
            |. Parser.chompWhile isLiteralTokenChar
        )


{-| Consuming `~` commits to an escape; decoded characters are never reparsed.
-}
escapedCharacter : PointerParser String
escapedCharacter =
    Parser.succeed identity
        |. Parser.symbol (Parser.Token "~" InvalidEscape)
        |= Parser.oneOf
            [ Parser.succeed "~" |. Parser.symbol (Parser.Token "0" InvalidEscape)
            , Parser.succeed "/" |. Parser.symbol (Parser.Token "1" InvalidEscape)
            ]


{-| Repeat any parser zero or more times, collecting results in order.
The supplied parser must consume input on every success. An uncommitted failure
ends repetition; a committed failure fails the whole parser.
-}
many : Parser.Parser context problem a -> Parser.Parser context problem (List a)
many parser =
    Parser.loop []
        (\reversed ->
            Parser.oneOf
                [ Parser.map (\value -> Parser.Loop (value :: reversed)) parser
                , Parser.succeed (Parser.Done reversed)
                ]
        )
        |> Parser.map List.reverse


{-| Only the separator and escape marker are excluded from literal token contents.
-}
isLiteralTokenChar : Char -> Bool
isLiteralTokenChar char =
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


{-| Whether the first pointer's tokens prefix the second's, excluding equal pointers.
-}
isStrictPrefixOf : Pointer -> Pointer -> Bool
isStrictPrefixOf (Pointer prefix) (Pointer path) =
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
