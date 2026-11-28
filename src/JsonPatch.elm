module JsonPatch exposing (Patch, decoder, apply, applyBatch, Error(..), OperationError(..), errorToString)

{-| Pure RFC 6902 patch application, supporting all six operations.

@docs Patch, decoder, apply, applyBatch, Error, OperationError, errorToString

-}

import Dict exposing (Dict)
import Json.Decode as D
import Json.Encode as E
import JsonPointer exposing (Pointer)
import List.Extra as List
import Parser.Advanced as Parser exposing ((|.))


{-| A document decoding or operation failure. Operation errors identify the
zero-based position across all patches in the batch.
-}
type Error
    = InvalidDocument D.Error
    | InvalidOperation Int OperationError


{-| Reasons an operation cannot be applied.

  - `InvalidArrayIndex`: the token is not a canonical decimal index or `-`.
  - `ArrayIndexOverflow`: the index exceeds the supported integer range.
  - `ArrayIndexOutOfBounds`: the position is outside the permitted array bounds.
  - `AppendNotAllowed`: `-` was used outside array insertion.
  - `MissingMember`: the named object member does not exist.
  - `MissingArrayElement`: the requested array element does not exist.
  - `CannotTraverseScalar`: a path continues through a scalar value.
  - `CannotEditScalar`: a child edit targets a scalar container.
  - `MoveIntoDescendant`: a move destination is inside its source.
  - `TestFailed`: the actual and expected JSON values differ.

-}
type OperationError
    = InvalidArrayIndex
    | ArrayIndexOverflow
    | ArrayIndexOutOfBounds
    | AppendNotAllowed
    | MissingMember String
    | MissingArrayElement
    | CannotTraverseScalar
    | CannotEditScalar
    | MoveIntoDescendant
    | TestFailed


{-| A decoded sequence of operations with validated fields and pointer syntax.
A patch can be applied to different documents without decoding it again.
-}
type Patch
    = Patch (List Operation)


{-| Decode a JSON array of patch operations. Reject unknown operations, missing or
invalid required fields, and malformed pointers. Paths are resolved only when the
patch is applied to a document.
-}
decoder : D.Decoder Patch
decoder =
    D.map Patch (D.list operationDecoder)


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


{-| Describe a document decoding failure or an operation's position and cause.
-}
errorToString : Error -> String
errorToString error =
    case error of
        InvalidDocument cause ->
            D.errorToString cause

        InvalidOperation position cause ->
            "Patch operation " ++ String.fromInt position ++ ": " ++ operationErrorToString cause


{-| Render an operation failure without its batch position.
-}
operationErrorToString : OperationError -> String
operationErrorToString error =
    case error of
        InvalidArrayIndex ->
            "Invalid array index"

        ArrayIndexOverflow ->
            "Array index exceeds supported integer range"

        ArrayIndexOutOfBounds ->
            "Array index out of bounds"

        AppendNotAllowed ->
            "Append marker requires array insertion"

        MissingMember key ->
            "Missing member: " ++ key

        MissingArrayElement ->
            "Missing array element"

        CannotTraverseScalar ->
            "Cannot traverse a scalar"

        CannotEditScalar ->
            "Cannot edit a scalar container"

        MoveIntoDescendant ->
            "Cannot move into a descendant"

        TestFailed ->
            "Test failed"


{-| Apply a decoded patch to a document, supplied as the second argument.
-}
apply : Patch -> D.Value -> Result Error D.Value
apply patch =
    applyBatch [ patch ]


{-| Apply decoded patches in order, converting the input document to an editable
tree only once. An empty batch preserves the document's JSON value.
-}
applyBatch : List Patch -> D.Value -> Result Error D.Value
applyBatch patches document =
    D.decodeValue jsonDecoder document
        |> Result.mapError InvalidDocument
        |> Result.andThen
            (\tree ->
                patches
                    |> List.concatMap (\(Patch operations) -> operations)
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


{-| Decode required operation members and validate pointer syntax.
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


{-| `ExistingElement` requires a present element; `InsertionPosition` also permits
the position after the final element.
-}
type PositionMode
    = ExistingElement
    | InsertionPosition


{-| Interpret a decoded pointer token as an array position and check its bounds.
Insertion positions include the `-` marker. Object keys do not use these rules.
-}
resolveArrayPosition : PositionMode -> Int -> String -> Result OperationError Int
resolveArrayPosition mode length token =
    Parser.run arrayIndex token
        |> Result.mapError (List.head >> Maybe.map .problem >> Maybe.withDefault InvalidArrayIndex)
        |> Result.andThen (resolveIndex mode length)


{-| Accept only a complete canonical decimal index or the append marker.
-}
arrayIndex : Parser.Parser () OperationError ArrayIndex
arrayIndex =
    Parser.oneOf
        [ Parser.succeed Append |. Parser.symbol (Parser.Token "-" InvalidArrayIndex)
        , decimalIndex
        ]
        |. Parser.end InvalidArrayIndex


{-| Parse `0` or a nonzero ASCII digit followed by zero or more ASCII digits.
-}
decimalIndex : Parser.Parser () OperationError ArrayIndex
decimalIndex =
    Parser.oneOf
        [ Parser.succeed "0" |. Parser.symbol (Parser.Token "0" InvalidArrayIndex)
        , Parser.getChompedString
            (Parser.chompIf (\char -> char >= '1' && char <= '9') InvalidArrayIndex
                |. Parser.chompWhile (\char -> char >= '0' && char <= '9')
            )
        ]
        |> Parser.andThen representableIndex


{-| Reject values beyond Elm's signed 32-bit integer range before numeric conversion.
The digits are canonical, so length and lexical comparison establish the bound.
-}
representableIndex : String -> Parser.Parser () OperationError ArrayIndex
representableIndex digits =
    if String.length digits > 10 || (String.length digits == 10 && digits > "2147483647") then
        Parser.problem ArrayIndexOverflow

    else
        case String.toInt digits of
            Just value ->
                Parser.succeed (At value)

            Nothing ->
                Parser.problem InvalidArrayIndex


{-| Only insertion may target the end of an array, numerically or through `-`.
-}
resolveIndex : PositionMode -> Int -> ArrayIndex -> Result OperationError Int
resolveIndex mode length parsed =
    case ( mode, parsed ) of
        ( InsertionPosition, Append ) ->
            Ok length

        ( ExistingElement, Append ) ->
            Err AppendNotAllowed

        ( _, At position ) ->
            if position < length || (mode == InsertionPosition && position == length) then
                Ok position

            else
                Err ArrayIndexOutOfBounds


{-| Look up an existing node, distinguishing missing members from JSON null.
-}
getAt : Pointer -> Json -> Result OperationError Json
getAt path tree =
    case JsonPointer.tokens path of
        [] ->
            Ok tree

        key :: rest ->
            case tree of
                Object fields ->
                    Dict.get key fields |> Result.fromMaybe (MissingMember key) |> Result.andThen (getAt (JsonPointer.fromTokens rest))

                Array items ->
                    resolveArrayPosition ExistingElement (List.length items) key |> Result.andThen (\i -> List.getAt i items |> Result.fromMaybe MissingArrayElement) |> Result.andThen (getAt (JsonPointer.fromTokens rest))

                _ ->
                    Err CannotTraverseScalar


{-| Edit an existing subtree while retaining all untouched siblings.
-}
modifyAt : Pointer -> (Json -> Result OperationError Json) -> Json -> Result OperationError Json
modifyAt path change tree =
    case JsonPointer.tokens path of
        [] ->
            change tree

        key :: rest ->
            case tree of
                Object fields ->
                    Dict.get key fields
                        |> Result.fromMaybe (MissingMember key)
                        |> Result.andThen (modifyAt (JsonPointer.fromTokens rest) change)
                        |> Result.map (\value -> Object (Dict.insert key value fields))

                Array items ->
                    resolveArrayPosition ExistingElement (List.length items) key
                        |> Result.andThen
                            (\i ->
                                List.getAt i items
                                    |> Result.fromMaybe MissingArrayElement
                                    |> Result.andThen (modifyAt (JsonPointer.fromTokens rest) change)
                                    |> Result.map (\value -> Array (List.setAt i value items))
                            )

                _ ->
                    Err CannotTraverseScalar


{-| `Insert` supplies a value for insertion or replacement; `Delete` removes the target.
-}
type ChildEdit
    = Insert Json
    | Delete


{-| Insert a value or remove a child at a pointer; parents must already exist.
At the root, replace the document with the supplied value or JSON null on removal.
-}
editChildAt : Pointer -> ChildEdit -> Json -> Result OperationError Json
editChildAt path edit tree =
    case List.reverse (JsonPointer.tokens path) of
        [] ->
            case edit of
                Insert value ->
                    Ok value

                Delete ->
                    Ok Null

        key :: parents ->
            modifyAt (JsonPointer.fromTokens (List.reverse parents))
                (\parent ->
                    case parent of
                        Object fields ->
                            case edit of
                                Insert child ->
                                    Ok (Object (Dict.insert key child fields))

                                Delete ->
                                    if Dict.member key fields then
                                        Ok (Object (Dict.remove key fields))

                                    else
                                        Err (MissingMember key)

                        Array items ->
                            let
                                mode =
                                    case edit of
                                        Insert _ ->
                                            InsertionPosition

                                        Delete ->
                                            ExistingElement
                            in
                            resolveArrayPosition mode (List.length items) key
                                |> Result.map
                                    (\i ->
                                        case edit of
                                            Insert child ->
                                                let
                                                    ( before, after ) =
                                                        List.splitAt i items
                                                in
                                                Array (before ++ (child :: after))

                                            Delete ->
                                                Array (List.removeAt i items)
                                    )

                        _ ->
                            Err CannotEditScalar
                )
                tree


{-| Apply an operation against the current document, including move-after-remove semantics.
-}
applyOperation : Operation -> Json -> Result OperationError Json
applyOperation op tree =
    case op of
        Add path value ->
            editChildAt path (Insert value) tree

        Remove path ->
            editChildAt path Delete tree

        Replace path value ->
            modifyAt path (\_ -> Ok value) tree

        Copy from path ->
            getAt from tree |> Result.andThen (\value -> editChildAt path (Insert value) tree)

        Move from path ->
            if JsonPointer.isStrictPrefixOf from path then
                Err MoveIntoDescendant

            else
                getAt from tree |> Result.andThen (\value -> editChildAt from Delete tree |> Result.andThen (editChildAt path (Insert value)))

        Test path expected ->
            getAt path tree
                |> Result.andThen
                    (\actual ->
                        if actual == expected then
                            Ok tree

                        else
                            Err TestFailed
                    )
