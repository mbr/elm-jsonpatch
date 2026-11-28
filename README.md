# elm-jsonpatch

Pure [JSON Patch (RFC 6902)](https://www.rfc-editor.org/rfc/rfc6902) application and [JSON Pointer (RFC 6901)](https://www.rfc-editor.org/rfc/rfc6901) parsing for Elm.

## Applying patches

`JsonPatch.apply` takes a patch document and an existing JSON value. All six operations are supported: `add`, `remove`, `replace`, `move`, `copy`, and `test`. Application is atomic: a failure returns an error, not a partially modified document.

```elm
import Json.Encode as Encode
import JsonPatch

result =
    JsonPatch.apply
        (Encode.list identity
            [ Encode.object
                [ ( "op", Encode.string "replace" )
                , ( "path", Encode.string "/count" )
                , ( "value", Encode.int 2 )
                ]
            ]
        )
        (Encode.object [ ( "count", Encode.int 1 ) ])
```

`JsonPatch.applyBatch` applies a list of patch documents in order, converting the input JSON tree only once. The entire batch succeeds or fails together. Use `JsonPatch.errorToString` for diagnostics.

## JSON Pointers

`JsonPointer` parses string-form pointers into opaque, decoded tokens. It does not traverse documents or interpret tokens as array indices.

```elm
import JsonPointer

JsonPointer.parse "/a~1b/~0key"
    |> Result.map JsonPointer.tokens
-- Ok [ "a/b", "~key" ]

JsonPointer.fromTokens [ "a/b", "~key" ]
    |> JsonPointer.toString
-- "/a~1b/~0key"
```

The empty string identifies the root. Empty tokens are preserved, so `/` identifies an empty object key. `JsonPointer.decoder` decodes a JSON string containing a pointer. `isStrictPrefixOf` compares decoded tokens, excluding equal pointers.

URI-fragment pointers such as `#/a` are not supported. Malformed Unicode containing lone UTF-16 surrogates is not reliably handled by the underlying Elm string and parser operations. Array indices must fit Elm's nonnegative signed 32-bit integer range; JSON numbers use Elm's floating-point representation.

## Development

Use `direnv allow` or `nix develop`, then run `./check.sh`. This checks formatting, generates public API documentation, and runs the tests. `nix build` runs the same checks in a sandbox and packages the sources and documentation.

Run `./format.sh` to format Elm and Nix sources. After changing dependencies, run `./update-deps.sh` to refresh the Nix dependency snapshot. The package is private and has not been published to the Elm package registry.

Licensed under the MIT license; see `LICENSE`.
