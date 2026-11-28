module JsonPatch exposing (apply, applyBatch, Error, errorToString)

{-| Pure RFC 6902 patch application, supporting all six operations.
`JsonPointer` handles RFC 6901 pointer syntax and escaping; this module resolves
those pointers against documents, including array indices and insertion positions.
Patches and batches are atomic: failures return no partially modified document.

@docs apply, applyBatch, Error, errorToString

-}

import Dict exposing (Dict)
import Json.Decode as D
import Json.Encode as E
import JsonPointer exposing (Pointer)
import List.Extra as List
import Parser.Advanced as Parser exposing ((|.))


{-| A decoding or application failure. Application errors identify the zero-based
operation position across all patch documents in the batch.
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


{-| An operation with syntactically valid pointers, not yet resolved against a document.
-}
type Operation
    = Add Pointer Json
    | Remove Pointer
    | Replace Pointer Json
    | Move Pointer Pointer
    | Copy Pointer Pointer
    | Test Pointer Json


{-| Describe a decoding failure or an operation's position and cause.
-}
errorToString : Error -> String
errorToString error =
    case error of
        InvalidJson cause ->
            D.errorToString cause

        InvalidOperation position cause ->
            "Patch operation " ++ String.fromInt position ++ ": " ++ cause


{-| Apply a JSON array of patch operations to a document, supplied as the second
argument. Return the updated document only if every operation succeeds.
-}
apply : D.Value -> D.Value -> Result Error D.Value
apply patch =
    applyBatch [ patch ]


{-| Apply patch documents in order, converting the input document to an editable
tree only once. Each patch must be a JSON array of operations. The entire batch
succeeds or fails together; an empty batch preserves the document's JSON value.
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


{-| Decode a JSON value into the recursive tree used for edits and equality.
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


{-| Decode required operation members, delegating pointer syntax to `JsonPointer`.
Reject unknown operations before resolving any paths against the document.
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


{-| A numeric array position or JSON Patch's `-` append marker.
-}
type ArrayIndex
    = At Int
    | Append


{-| Interpret a decoded pointer token as an array position and check its bounds.
The first argument permits insertion at the end, including the `-` marker.
Object keys do not use these rules.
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


{-| Insert a value or remove a child at a pointer; parents must already exist.
At the root, replace the document with the supplied value or JSON null on removal.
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
