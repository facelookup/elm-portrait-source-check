module PortraitSourceCheck exposing
    ( NormalizedUrl
    , MatchState(..)
    , MatchInput
    , AuditedMatch
    , BatchSummary
    , normalizePublicUrl
    , classifyMatch
    , auditMatches
    )

{-| Zero-dependency Elm utilities for validating public HTTP(S) visual-search
source URLs, stripping tracking parameters, and classifying reverse image search
candidate rows.

Maintained by the [Face Lookup](https://facelookup.net/) team to share
reproducible, client-side conventions for separating verifiable public source
URLs from thumbnail-only or unreachable hits. Similarity scores never confirm
identity on their own.


# Types

@docs NormalizedUrl, MatchState, MatchInput, AuditedMatch, BatchSummary


# URL Normalization & Auditing

@docs normalizePublicUrl, classifyMatch, auditMatches

-}


{-| Canonicalized public HTTP(S) destination URL paired with its lowercase host.
-}
type alias NormalizedUrl =
    { url : String
    , host : String
    }


{-| Verification state for one reverse visual-search candidate result.
-}
type MatchState
    = Verifiable
    | SourceOnly
    | ThumbnailOnly
    | Unreachable


{-| Input record representing one visual-search result row before auditing.
-}
type alias MatchInput =
    { similarity : Float
    , sourceUrl : Maybe String
    , thumbnailOk : Bool
    , httpStatus : Maybe Int
    }


{-| Classified audit result for one visual-search match.
-}
type alias AuditedMatch =
    { state : MatchState
    , similarity : Float
    , normalizedUrl : Maybe String
    , host : Maybe String
    , note : String
    }


{-| Aggregated state counts and deduplicated verifiable public hosts for a batch.
-}
type alias BatchSummary =
    { total : Int
    , verifiable : Int
    , sourceOnly : Int
    , thumbnailOnly : Int
    , unreachable : Int
    , distinctHosts : List String
    , matches : List AuditedMatch
    }


trackingParams : List String
trackingParams =
    [ "utm_source"
    , "utm_medium"
    , "utm_campaign"
    , "utm_term"
    , "utm_content"
    , "fbclid"
    , "gclid"
    , "ref"
    ]


isPrivateOrLocalHost : String -> Bool
isPrivateOrLocalHost rawHost =
    let
        h =
            rawHost |> String.toLower |> stripTrailingDots
    in
    if
        String.isEmpty h
            || h
            == "localhost"
            || String.endsWith ".local" h
            || String.startsWith "127." h
            || String.startsWith "10." h
            || String.startsWith "192.168." h
            || String.startsWith "169.254." h
            || String.startsWith "0." h
            || h
            == "::1"
            || String.startsWith "[" h
            || not (String.contains "." h)
    then
        True

    else if String.startsWith "172." h then
        case String.split "." h of
            [ _, secStr, _, _ ] ->
                case String.toInt secStr of
                    Just sec ->
                        sec >= 16 && sec <= 31

                    Nothing ->
                        False

            _ ->
                False

    else
        False


stripTrailingDots : String -> String
stripTrailingDots s =
    if String.endsWith "." s then
        stripTrailingDots (String.dropRight 1 s)

    else
        s


{-| Validate and normalize a public HTTP(S) URL. Strips common tracking query
parameters (`utm_*`, `fbclid`, `gclid`, `ref`), default ports (`:80`, `:443`),
and URL fragments while rejecting unsafe schemes and private/local hosts.

    normalizePublicUrl "https://EXAMPLE.org:443/p/1?utm_source=demo&id=7#top"
    --> Ok { url = "https://example.org/p/1?id=7", host = "example.org" }

    normalizePublicUrl "http://127.0.0.1/internal"
    --> Err "private or local hosts are not public web sources"

-}
normalizePublicUrl : String -> Result String NormalizedUrl
normalizePublicUrl rawUrl =
    let
        trimmed =
            String.trim rawUrl
    in
    if String.isEmpty trimmed then
        Err "URL must not be empty"

    else
        case String.indexes "://" trimmed of
            schemeEnd :: _ ->
                let
                    scheme =
                        String.toLower (String.left schemeEnd trimmed)
                in
                if scheme /= "http" && scheme /= "https" then
                    Err "only http and https URLs are supported"

                else
                    let
                        afterScheme =
                            String.dropLeft (schemeEnd + 3) trimmed

                        noHash =
                            case String.split "#" afterScheme of
                                head :: _ ->
                                    head

                                [] ->
                                    afterScheme

                        ( beforeQuery, rawQuery ) =
                            case String.indexes "?" noHash of
                                qIdx :: _ ->
                                    ( String.left qIdx noHash
                                    , String.dropLeft (qIdx + 1) noHash
                                    )

                                [] ->
                                    ( noHash, "" )

                        ( authority, path ) =
                            case String.indexes "/" beforeQuery of
                                sIdx :: _ ->
                                    ( String.left sIdx beforeQuery
                                    , String.dropLeft sIdx beforeQuery
                                    )

                                [] ->
                                    ( beforeQuery, "/" )
                    in
                    if String.isEmpty authority || String.contains "@" authority then
                        Err "URL must include a clean public host"

                    else
                        let
                            lowerAuth =
                                String.toLower authority

                            ( host, portStr ) =
                                case String.indexes ":" lowerAuth of
                                    cIdx :: _ ->
                                        ( String.left cIdx lowerAuth
                                        , String.dropLeft (cIdx + 1) lowerAuth
                                        )

                                    [] ->
                                        ( lowerAuth, "" )
                        in
                        if isPrivateOrLocalHost host then
                            Err "private or local hosts are not public web sources"

                        else
                            let
                                isDefaultPort =
                                    String.isEmpty portStr
                                        || (scheme == "http" && portStr == "80")
                                        || (scheme == "https" && portStr == "443")

                                netloc =
                                    if isDefaultPort then
                                        host

                                    else
                                        host ++ ":" ++ portStr

                                keptPairs =
                                    if String.isEmpty rawQuery then
                                        []

                                    else
                                        rawQuery
                                            |> String.split "&"
                                            |> List.filter (\p -> not (String.isEmpty p))
                                            |> List.filter
                                                (\pair ->
                                                    let
                                                        key =
                                                            case String.split "=" pair of
                                                                k :: _ ->
                                                                    String.toLower k

                                                                [] ->
                                                                    ""
                                                    in
                                                    not (List.member key trackingParams)
                                                )

                                cleanQuery =
                                    String.join "&" keptPairs

                                outUrl =
                                    if String.isEmpty cleanQuery then
                                        scheme ++ "://" ++ netloc ++ path

                                    else
                                        scheme ++ "://" ++ netloc ++ path ++ "?" ++ cleanQuery
                            in
                            Ok { url = outUrl, host = host }

            [] ->
                Err "only http and https URLs are supported"


{-| Classify a single visual-search candidate row into an explicit review state.
-}
classifyMatch : MatchInput -> Result String AuditedMatch
classifyMatch input =
    if isNaN input.similarity || isInfinite input.similarity || input.similarity < 0.0 || input.similarity > 1.0 then
        Err "similarity must be finite and between 0.0 and 1.0"

    else
        case input.httpStatus of
            Just code ->
                if code < 100 || code > 599 then
                    Err "httpStatus must be between 100 and 599"

                else
                    classifyValidInput input

            Nothing ->
                classifyValidInput input


classifyValidInput : MatchInput -> Result String AuditedMatch
classifyValidInput input =
    let
        trimmedUrl =
            input.sourceUrl |> Maybe.withDefault "" |> String.trim
    in
    if String.isEmpty trimmedUrl then
        if input.thumbnailOk then
            Ok
                { state = ThumbnailOnly
                , similarity = input.similarity
                , normalizedUrl = Nothing
                , host = Nothing
                , note = "no source URL available; thumbnail alone does not verify page context"
                }

        else
            Ok
                { state = Unreachable
                , similarity = input.similarity
                , normalizedUrl = Nothing
                , host = Nothing
                , note = "neither thumbnail nor source URL is available"
                }

    else
        case normalizePublicUrl trimmedUrl of
            Err err ->
                Err err

            Ok norm ->
                case input.httpStatus of
                    Just code ->
                        if code >= 400 then
                            Ok
                                { state = Unreachable
                                , similarity = input.similarity
                                , normalizedUrl = Just norm.url
                                , host = Just norm.host
                                , note = "source URL returned HTTP " ++ String.fromInt code
                                }

                        else
                            classifyReachable input norm

                    Nothing ->
                        classifyReachable input norm


classifyReachable : MatchInput -> NormalizedUrl -> Result String AuditedMatch
classifyReachable input norm =
    if input.thumbnailOk then
        Ok
            { state = Verifiable
            , similarity = input.similarity
            , normalizedUrl = Just norm.url
            , host = Just norm.host
            , note = "public source URL available for manual context inspection"
            }

    else
        Ok
            { state = SourceOnly
            , similarity = input.similarity
            , normalizedUrl = Just norm.url
            , host = Just norm.host
            , note = "thumbnail unavailable; inspect public source URL directly"
            }


{-| Audit a list of visual-search match rows into state counts and deduplicated
verifiable public hosts. Fails fast if any row contains invalid inputs.
-}
auditMatches : List MatchInput -> Result String BatchSummary
auditMatches inputs =
    let
        step item accResult =
            case accResult of
                Err err ->
                    Err err

                Ok acc ->
                    case classifyMatch item of
                        Err err ->
                            Err err

                        Ok audited ->
                            Ok (audited :: acc)
    in
    case List.foldl step (Ok []) inputs of
        Err err ->
            Err err

        Ok reversed ->
            let
                auditedList =
                    List.reverse reversed

                countState target =
                    auditedList
                        |> List.filter (\m -> m.state == target)
                        |> List.length

                hosts =
                    auditedList
                        |> List.filterMap
                            (\m ->
                                case m.state of
                                    Verifiable ->
                                        m.host

                                    SourceOnly ->
                                        m.host

                                    _ ->
                                        Nothing
                            )
                        |> uniqueSorted
            in
            Ok
                { total = List.length auditedList
                , verifiable = countState Verifiable
                , sourceOnly = countState SourceOnly
                , thumbnailOnly = countState ThumbnailOnly
                , unreachable = countState Unreachable
                , distinctHosts = hosts
                , matches = auditedList
                }


uniqueSorted : List String -> List String
uniqueSorted items =
    items
        |> List.sort
        |> List.foldr
            (\x acc ->
                case acc of
                    y :: _ ->
                        if x == y then
                            acc

                        else
                            x :: acc

                    [] ->
                        [ x ]
            )
            []
