module JsonPatch exposing (apply, applyBatch, Error, errorToString)

{-| Pure RFC 6902 patch application. Supports all six operations and RFC 6901
pointer escaping. A batch is atomic: callers retain the old document on error.
No application schema, ports, clocks, or mutable JavaScript objects are involved.

@docs apply, applyBatch, Error, errorToString

-}

import Dict exposing (Dict)
import Json.Decode as D
import Json.Encode as E
import JsonPointer exposing (Pointer)
import List.Extra as List
import Parser.Advanced as Parser exposing ((|.))


{-| Structured boundary failures; operation errors include their batch index.
-}
type Error
    = InvalidJson D.Error
    | InvalidOperation Int String


{-| A JSON tree permits structural edits and semantic equality for `test`.
-}
type Json
    = Object (Dict String Json)
    | Array (List Json)
    | Text String
    | Number Float
    | Boolean Bool
    | Null


{-| A decoded operation with validated pointers.
-}
type Operation
    = Add Pointer Json
    | Remove Pointer
    | Replace Pointer Json
    | Move Pointer Pointer
    | Copy Pointer Pointer
    | Test Pointer Json


{-| Describe a failure for diagnostics, without silently ignoring operations.
-}
errorToString : Error -> String
errorToString error =
    case error of
        InvalidJson cause ->
            D.errorToString cause

        InvalidOperation position cause ->
            "Patch operation " ++ String.fromInt position ++ ": " ++ cause


{-| Apply one patch document.
-}
apply : D.Value -> D.Value -> Result Error D.Value
apply patch =
    applyBatch [ patch ]


{-| Apply ordered patch documents, converting the raw JSON tree only once.
-}
applyBatch : List D.Value -> D.Value -> Result Error D.Value
applyBatch patches document =
    Result.map2 Tuple.pair
        (D.decodeValue jsonDecoder document |> Result.mapError InvalidJson)
        (List.foldr (\value rest -> Result.map2 (++) (D.decodeValue (D.list operationDecoder) value |> Result.mapError InvalidJson) rest) (Ok []) patches)
        |> Result.andThen
            (\( tree, operations ) ->
                operations
                    |> List.indexedMap Tuple.pair
                    |> List.foldl (\( position, op ) state -> state |> Result.andThen (applyOperation op >> Result.mapError (InvalidOperation position))) (Ok tree)
            )
        |> Result.map encode


{-| Decode arbitrary JSON recursively without assuming a view schema.
-}
jsonDecoder : D.Decoder Json
jsonDecoder =
    D.oneOf
        [ D.null Null
        , D.map Boolean D.bool
        , D.map Number D.float
        , D.map Text D.string
        , D.map Array (D.list (D.lazy (\_ -> jsonDecoder)))
        , D.map Object (D.dict (D.lazy (\_ -> jsonDecoder)))
        ]


{-| Reconstitute JSON after all edits succeed.
-}
encode : Json -> E.Value
encode value =
    case value of
        Null ->
            E.null

        Boolean b ->
            E.bool b

        Number n ->
            E.float n

        Text s ->
            E.string s

        Array items ->
            E.list encode items

        Object fields ->
            E.object (Dict.toList fields |> List.map (Tuple.mapSecond encode))


{-| Decode operation-specific required members, rejecting unknown operations.
-}
operationDecoder : D.Decoder Operation
operationDecoder =
    D.field "op" D.string
        |> D.andThen
            (\op ->
                let
                    path =
                        D.field "path" JsonPointer.decoder

                    from =
                        D.field "from" JsonPointer.decoder

                    value =
                        D.field "value" jsonDecoder
                in
                case op of
                    "add" ->
                        D.map2 Add path value

                    "remove" ->
                        D.map Remove path

                    "replace" ->
                        D.map2 Replace path value

                    "move" ->
                        D.map2 Move from path

                    "copy" ->
                        D.map2 Copy from path

                    "test" ->
                        D.map2 Test path value

                    _ ->
                        D.fail ("Unknown patch operation: " ++ op)
            )


{-| A numeric array position or the application-defined append marker.
-}
type ArrayIndex
    = At Int
    | Append


{-| Parse a token as an array index, then resolve it for the current operation.
-}
resolveArrayPosition : Bool -> Int -> String -> Result String Int
resolveArrayPosition inserting length token =
    Parser.run arrayIndex token
        |> Result.mapError (List.head >> Maybe.map .problem >> Maybe.withDefault "Invalid array index")
        |> Result.andThen (resolveIndex inserting length)


{-| Accept only a complete canonical decimal index or the append marker.
-}
arrayIndex : Parser.Parser () String ArrayIndex
arrayIndex =
    Parser.oneOf
        [ Parser.succeed Append |. Parser.symbol (Parser.Token "-" "Invalid array index")
        , decimalIndex
        ]
        |. Parser.end "Invalid array index"


{-| Parse `0` or a nonzero ASCII digit followed by zero or more ASCII digits.
-}
decimalIndex : Parser.Parser () String ArrayIndex
decimalIndex =
    Parser.oneOf
        [ Parser.succeed "0" |. Parser.symbol (Parser.Token "0" "Invalid array index")
        , Parser.getChompedString
            (Parser.chompIf (\char -> char >= '1' && char <= '9') "Invalid array index"
                |. Parser.chompWhile (\char -> char >= '0' && char <= '9')
            )
        ]
        |> Parser.andThen representableIndex


{-| Reject values beyond Elm's signed 32-bit integer range before numeric conversion.
The digits are canonical, so length and lexical comparison establish the bound.
-}
representableIndex : String -> Parser.Parser () String ArrayIndex
representableIndex digits =
    if String.length digits > 10 || (String.length digits == 10 && digits > "2147483647") then
        Parser.problem "Array index exceeds supported integer range"

    else
        case String.toInt digits of
            Just value ->
                Parser.succeed (At value)

            Nothing ->
                Parser.problem "Invalid array index"


{-| Only insertion may target the end of an array, numerically or through `-`.
-}
resolveIndex : Bool -> Int -> ArrayIndex -> Result String Int
resolveIndex inserting length parsed =
    case parsed of
        Append ->
            if inserting then
                Ok length

            else
                Err "Append marker requires array insertion"

        At position ->
            if position < length || (inserting && position == length) then
                Ok position

            else
                Err "Array index out of bounds"


{-| Look up an existing node, distinguishing missing members from JSON null.
-}
getAt : Pointer -> Json -> Result String Json
getAt path tree =
    case JsonPointer.tokens path of
        [] ->
            Ok tree

        key :: rest ->
            case tree of
                Object fields ->
                    Dict.get key fields |> Result.fromMaybe ("Missing member: " ++ key) |> Result.andThen (getAt (JsonPointer.fromTokens rest))

                Array items ->
                    resolveArrayPosition False (List.length items) key |> Result.andThen (\i -> List.getAt i items |> Result.fromMaybe "Missing array element") |> Result.andThen (getAt (JsonPointer.fromTokens rest))

                _ ->
                    Err "Cannot traverse a scalar"


{-| Edit an existing subtree while retaining all untouched siblings.
-}
modifyAt : Pointer -> (Json -> Result String Json) -> Json -> Result String Json
modifyAt path change tree =
    case JsonPointer.tokens path of
        [] ->
            change tree

        key :: rest ->
            case tree of
                Object fields ->
                    Dict.get key fields
                        |> Result.fromMaybe ("Missing member: " ++ key)
                        |> Result.andThen (modifyAt (JsonPointer.fromTokens rest) change)
                        |> Result.map (\value -> Object (Dict.insert key value fields))

                Array items ->
                    resolveArrayPosition False (List.length items) key
                        |> Result.andThen
                            (\i ->
                                List.getAt i items
                                    |> Result.fromMaybe "Missing array element"
                                    |> Result.andThen (modifyAt (JsonPointer.fromTokens rest) change)
                                    |> Result.map (\value -> Array (List.setAt i value items))
                            )

                _ ->
                    Err "Cannot traverse a scalar"


{-| Add or remove a child; parents must already exist.
-}
editChildAt : Pointer -> Maybe Json -> Json -> Result String Json
editChildAt path value tree =
    case List.reverse (JsonPointer.tokens path) of
        [] ->
            Ok (Maybe.withDefault Null value)

        key :: parents ->
            modifyAt (JsonPointer.fromTokens (List.reverse parents))
                (\parent ->
                    case parent of
                        Object fields ->
                            case value of
                                Just child ->
                                    Ok (Object (Dict.insert key child fields))

                                Nothing ->
                                    if Dict.member key fields then
                                        Ok (Object (Dict.remove key fields))

                                    else
                                        Err ("Missing member: " ++ key)

                        Array items ->
                            resolveArrayPosition (value /= Nothing) (List.length items) key
                                |> Result.map
                                    (\i ->
                                        case value of
                                            Just child ->
                                                let
                                                    ( before, after ) =
                                                        List.splitAt i items
                                                in
                                                Array (before ++ (child :: after))

                                            Nothing ->
                                                Array (List.removeAt i items)
                                    )

                        _ ->
                            Err "Cannot edit a scalar container"
                )
                tree


{-| Apply an operation against the current document, including move-after-remove semantics.
-}
applyOperation : Operation -> Json -> Result String Json
applyOperation op tree =
    case op of
        Add path value ->
            editChildAt path (Just value) tree

        Remove path ->
            editChildAt path Nothing tree

        Replace path value ->
            modifyAt path (\_ -> Ok value) tree

        Copy from path ->
            getAt from tree |> Result.andThen (\value -> editChildAt path (Just value) tree)

        Move from path ->
            if JsonPointer.isStrictPrefixOf from path then
                Err "Cannot move into a descendant"

            else
                getAt from tree |> Result.andThen (\value -> editChildAt from Nothing tree |> Result.andThen (editChildAt path (Just value)))

        Test path expected ->
            getAt path tree
                |> Result.andThen
                    (\actual ->
                        if actual == expected then
                            Ok tree

                        else
                            Err "Test failed"
                    )
