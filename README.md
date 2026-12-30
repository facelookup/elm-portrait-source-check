# elm-portrait-source-check

Zero-dependency Elm package for validating public HTTP(S) visual-search source URLs, stripping tracking parameters, and classifying reverse image search candidate results.

Maintained by the [Face Lookup](https://facelookup.net/) team to share pure, client-side conventions for separating verifiable public source links from thumbnail-only or unreachable hits. Visual similarity scores never confirm identity on their own.

## Installation

```sh
elm install facelookup/elm-portrait-source-check
```

## Quick Start

```elm
import PortraitSourceCheck exposing (MatchInput, auditMatches, normalizePublicUrl)

cleaned =
    normalizePublicUrl "https://EXAMPLE.org/p/1?utm_source=demo&id=7#top"
-- Ok { url = "https://example.org/p/1?id=7", host = "example.org" }

summary =
    auditMatches
        [ { similarity = 0.91
          , sourceUrl = Just "https://example.org/p/1?ref=home"
          , thumbnailOk = True
          , httpStatus = Just 200
          }
        , { similarity = 0.74
          , sourceUrl = Nothing
          , thumbnailOk = True
          , httpStatus = Nothing
          }
        ]
```

## Safety & Error Handling

`normalizePublicUrl`, `classifyMatch`, and `auditMatches` return `Err String` for:

- Non-HTTP(S) schemes (`javascript:`, `data:`, `file:`)
- Private or local network hosts (`localhost`, `127.0.0.1`, `10.*`, `192.168.*`)
- Similarity scores outside `0.0..1.0` or `NaN`

## License

MIT
