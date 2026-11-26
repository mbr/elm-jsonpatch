module JsonPatch exposing (Error, apply, applyBatch, errorToString)

{-| Pure RFC 6902 patch application. Supports all six operations and RFC 6901
pointer escaping. A batch is atomic: callers retain the old document on error.
No application schema, ports, clocks, or mutable JavaScript objects are involved.
-}

import Dict exposing (Dict)
import Json.Decode as D
import Json.Encode as E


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
    = Add (List String) Json
    | Remove (List String)
    | Replace (List String) Json
    | Move (List String) (List String)
    | Copy (List String) (List String)
    | Test (List String) Json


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
        (D.decodeValue json document |> Result.mapError InvalidJson)
        (List.foldr (\value rest -> Result.map2 (++) (D.decodeValue (D.list operation) value |> Result.mapError InvalidJson) rest) (Ok []) patches)
        |> Result.andThen
            (\( tree, operations ) ->
                operations
                    |> List.indexedMap Tuple.pair
                    |> List.foldl (\( position, op ) state -> state |> Result.andThen (operate op >> Result.mapError (InvalidOperation position))) (Ok tree)
            )
        |> Result.map encode


{-| Decode arbitrary JSON recursively without assuming a view schema.
-}
json : D.Decoder Json
json =
    D.oneOf
        [ D.null Null
        , D.map Boolean D.bool
        , D.map Number D.float
        , D.map Text D.string
        , D.map Array (D.list (D.lazy (\_ -> json)))
        , D.map Object (D.dict (D.lazy (\_ -> json)))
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
operation : D.Decoder Operation
operation =
    D.field "op" D.string
        |> D.andThen
            (\op ->
                let
                    path =
                        D.field "path" pointer

                    from =
                        D.field "from" pointer

                    value =
                        D.field "value" json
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


{-| Decode the empty root pointer or slash-separated, strictly escaped tokens.
-}
pointer : D.Decoder (List String)
pointer =
    D.string
        |> D.andThen
            (\path ->
                if path == "" then
                    D.succeed []

                else if String.startsWith "/" path then
                    String.dropLeft 1 path
                        |> String.split "/"
                        |> List.foldr (\token rest -> Result.map2 (::) (unescape (String.toList token)) rest) (Ok [])
                        |> Result.map D.succeed
                        |> Result.withDefault (D.fail "Invalid JSON Pointer escape")

                else
                    D.fail "JSON Pointer must be empty or start with /"
            )


{-| Decode escapes once, so `~01` means the literal token `~1`.
-}
unescape : List Char -> Result String String
unescape chars =
    case chars of
        [] ->
            Ok ""

        '~' :: '0' :: rest ->
            Result.map ((++) "~") (unescape rest)

        '~' :: '1' :: rest ->
            Result.map ((++) "/") (unescape rest)

        '~' :: _ ->
            Err "Invalid escape"

        char :: rest ->
            Result.map (String.cons char) (unescape rest)


{-| Parse a canonical array index bounded by the current container.
-}
index : Bool -> Int -> String -> Result String Int
index inserting length token =
    if inserting && token == "-" then
        Ok length

    else if token == "0" || (not (String.startsWith "0" token) && not (String.isEmpty token) && String.all Char.isDigit token) then
        case String.toInt token of
            Just n ->
                if n >= 0 && (n < length || (inserting && n == length)) then
                    Ok n

                else
                    Err "Array index out of bounds"

            Nothing ->
                Err "Invalid array index"

    else
        Err "Invalid array index"


{-| Look up an existing node, distinguishing missing members from JSON null.
-}
get : List String -> Json -> Result String Json
get path tree =
    case path of
        [] ->
            Ok tree

        key :: rest ->
            case tree of
                Object fields ->
                    Dict.get key fields |> Result.fromMaybe ("Missing member: " ++ key) |> Result.andThen (get rest)

                Array items ->
                    index False (List.length items) key |> Result.andThen (\i -> List.drop i items |> List.head |> Result.fromMaybe "Missing array element") |> Result.andThen (get rest)

                _ ->
                    Err "Cannot traverse a scalar"


{-| Edit an existing subtree while retaining all untouched siblings.
-}
at : List String -> (Json -> Result String Json) -> Json -> Result String Json
at path change tree =
    case path of
        [] ->
            change tree

        key :: rest ->
            case tree of
                Object fields ->
                    Dict.get key fields
                        |> Result.fromMaybe ("Missing member: " ++ key)
                        |> Result.andThen (at rest change)
                        |> Result.map (\value -> Object (Dict.insert key value fields))

                Array items ->
                    index False (List.length items) key
                        |> Result.andThen
                            (\i ->
                                List.drop i items
                                    |> List.head
                                    |> Result.fromMaybe "Missing array element"
                                    |> Result.andThen (at rest change)
                                    |> Result.map (\value -> Array (List.take i items ++ [ value ] ++ List.drop (i + 1) items))
                            )

                _ ->
                    Err "Cannot traverse a scalar"


{-| Add or remove a child; parents must already exist.
-}
edit : Maybe Json -> List String -> Json -> Result String Json
edit value path tree =
    case List.reverse path of
        [] ->
            Ok (Maybe.withDefault Null value)

        key :: parents ->
            at (List.reverse parents)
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
                            index (value /= Nothing) (List.length items) key
                                |> Result.map
                                    (\i ->
                                        Array
                                            (List.take i items
                                                ++ (case value of
                                                        Just child ->
                                                            child :: List.drop i items

                                                        Nothing ->
                                                            List.drop (i + 1) items
                                                   )
                                            )
                                    )

                        _ ->
                            Err "Cannot edit a scalar container"
                )
                tree


{-| Apply an operation against the current document, including move-after-remove semantics.
-}
operate : Operation -> Json -> Result String Json
operate op tree =
    case op of
        Add path value ->
            edit (Just value) path tree

        Remove path ->
            edit Nothing path tree

        Replace path value ->
            at path (\_ -> Ok value) tree

        Copy from path ->
            get from tree |> Result.andThen (\value -> edit (Just value) path tree)

        Move from path ->
            if from /= path && List.take (List.length from) path == from then
                Err "Cannot move into a descendant"

            else
                get from tree |> Result.andThen (\value -> edit Nothing from tree |> Result.andThen (edit (Just value) path))

        Test path expected ->
            get path tree
                |> Result.andThen
                    (\actual ->
                        if actual == expected then
                            Ok tree

                        else
                            Err "Test failed"
                    )
