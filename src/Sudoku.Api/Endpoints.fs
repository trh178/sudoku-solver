module Sudoku.Api.Endpoints

open System
open System.Text
open System.Text.Json
open Microsoft.AspNetCore.Http
open Sudoku.Core

let maxRequestBytes = 2048
let private strictUtf8 = UTF8Encoding(false, true)

let private jsonError (status: int) (code: string) (message: string) =
    Results.Json({| error = {| code = code; message = message |} |}, statusCode = Nullable status)

let private invalidRequest () =
    jsonError 400 "invalid_request" "Expected a JSON object containing exactly one string-valued puzzle property."

let private tooLarge () =
    jsonError 413 "payload_too_large" $"The JSON request must be at most {maxRequestBytes} bytes."

let private parsePuzzle (body: ReadOnlyMemory<byte>) =
    try
        // JsonDocument can defer string decoding. Validate the complete
        // byte sequence, then handle malformed escaped strings on access.
        strictUtf8.GetCharCount(body.Span) |> ignore
        use document = JsonDocument.Parse body
        let root = document.RootElement

        if root.ValueKind <> JsonValueKind.Object then
            Error (invalidRequest ())
        else
            let puzzles =
                root.EnumerateObject()
                |> Seq.filter (fun property -> property.NameEquals("puzzle"))
                |> Seq.toList

            match puzzles with
            | [property] when property.Value.ValueKind = JsonValueKind.String ->
                Ok (property.Value.GetString())
            | _ -> Error (invalidRequest ())
    with
    | :? JsonException
    | :? DecoderFallbackException
    | :? InvalidOperationException ->
        Error (jsonError 400 "invalid_json" "The request body is not valid JSON.")

// Read at most one byte past the limit, including when Content-Length is
// absent (for example, a streamed or chunked HTTP request).
let private readPuzzle (request: HttpRequest) = task {
    if request.ContentLength.GetValueOrDefault() > int64 maxRequestBytes then
        return Error (tooLarge ())
    elif not (request.HasJsonContentType()) then
        return Error (jsonError 415 "unsupported_media_type" "Use Content-Type: application/json.")
    else
        let buffer = Array.zeroCreate<byte> (maxRequestBytes + 1)
        let mutable length = 0
        let mutable ended = false

        while not ended && length < buffer.Length do
            let! count = request.Body.ReadAsync(buffer.AsMemory(length), request.HttpContext.RequestAborted)
            ended <- count = 0
            length <- length + count

        if length > maxRequestBytes then
            return Error (tooLarge ())
        else
            return parsePuzzle (ReadOnlyMemory(buffer, 0, length))
}

let private solveError error =
    match error with
    | InvalidInput _ -> jsonError 400 "invalid_puzzle" (ErrorMessages.solve error)
    | NoSolution -> jsonError 422 "no_solution" (ErrorMessages.solve error)
    | WorkLimitExceeded -> jsonError 503 "work_limit_exceeded" (ErrorMessages.solve error)

let solve workLimit (request: HttpRequest) = task {
    let! parsed = readPuzzle request

    return
        match parsed with
        | Error response -> response
        | Ok puzzle ->
            match Sudoku.solveWithLimit workLimit puzzle with
            | Ok solution -> Results.Json({| solution = solution |})
            | Error error -> solveError error
}

let hint workLimit (request: HttpRequest) = task {
    let! parsed = readPuzzle request

    return
        match parsed with
        | Error response -> response
        | Ok puzzle ->
            match Sudoku.hintWithLimit workLimit puzzle with
            | Ok hinted -> Results.Json({| puzzle = hinted |})
            | Error (HintSolveError error) -> solveError error
            | Error PuzzleAlreadySolved -> jsonError 422 "puzzle_already_solved" (ErrorMessages.hint PuzzleAlreadySolved)
            | Error NoHintAvailable -> jsonError 422 "no_hint_available" (ErrorMessages.hint NoHintAvailable)
}

let generate chooseIndex (pool: Result<string list, string>) (context: HttpContext) =
    context.Response.Headers.CacheControl <- "no-store"

    match pool |> Result.bind (PuzzlePool.generate chooseIndex >> Result.mapError ErrorMessages.pool) with
    | Ok puzzle -> Results.Json({| puzzle = puzzle |})
    | Error _ -> jsonError 503 "pool_unavailable" "The puzzle pool is temporarily unavailable."
