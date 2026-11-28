module JsonPointer exposing (Error(..), Pointer, decoder, errorToString, fromTokens, isProperPrefixOf, parse, toString, tokens)

{-| RFC 6901 JSON Pointers in string form, not URI fragment form. Tokens remain
strings: their meaning as object keys or array indices depends on the document.
-}

import Json.Decode as D


{-| A pointer represented by decoded reference tokens. The empty list names the root.
-}
type Pointer
    = Pointer (List String)


{-| Invalid string-form pointer syntax.
-}
type Error
    = MissingLeadingSlash
    | InvalidEscape


{-| Parse a root pointer or slash-separated tokens, rejecting malformed escapes.
-}
parse : String -> Result Error Pointer
parse source =
    if source == "" then
        Ok (Pointer [])

    else if String.startsWith "/" source then
        String.dropLeft 1 source
            |> String.split "/"
            |> List.foldr (\token rest -> Result.map2 (::) (unescape [] (String.toList token)) rest) (Ok [])
            |> Result.map Pointer

    else
        Err MissingLeadingSlash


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


{-| Decode a JSON string as a syntactically valid pointer.
-}
decoder : D.Decoder Pointer
decoder =
    D.string
        |> D.andThen
            (\source ->
                case parse source of
                    Ok pointer ->
                        D.succeed pointer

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


{-| Decode escapes once, so `~01` means the literal token `~1`.
-}
unescape : List Char -> List Char -> Result Error String
unescape reversed chars =
    case chars of
        [] ->
            Ok (String.fromList (List.reverse reversed))

        '~' :: '0' :: rest ->
            unescape ('~' :: reversed) rest

        '~' :: '1' :: rest ->
            unescape ('/' :: reversed) rest

        '~' :: _ ->
            Err InvalidEscape

        char :: rest ->
            unescape (char :: reversed) rest
