module Sudoku.Tests.ApiTests

open System
open System.Collections.Generic
open System.IO
open System.Net
open System.Net.Http
open System.Net.Http.Headers
open System.Text
open System.Text.Json
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.AspNetCore.TestHost
open Microsoft.Extensions.Configuration
open Sudoku.Api
open Sudoku.Core
open Sudoku.Tests.Fixtures
open Xunit

let private pool () = Ok [samplePuzzle 1; samplePuzzle 2]
let private chooseFirst _ = 0

let private withApi settings puzzles chooseIndex action = task {
    let builder = WebApplication.CreateBuilder([||])
    builder.WebHost.UseTestServer() |> ignore
    use app = Program.createApp builder settings puzzles chooseIndex
    do! app.StartAsync()
    use client = app.GetTestClient()
    do! action client
    do! app.StopAsync()
}

let private withDefaultApi action =
    withApi Program.defaultSettings (pool ()) chooseFirst action

let private solveBody puzzle =
    JsonSerializer.Serialize({| puzzle = puzzle |})

let private postJson (client: HttpClient) body = task {
    use content = new StringContent(body, Encoding.UTF8, "application/json")
    return! client.PostAsync("/solve", content)
}

let private readJson (response: HttpResponseMessage) = task {
    equal "application/json" response.Content.Headers.ContentType.MediaType
    let! body = response.Content.ReadAsStringAsync()
    return JsonDocument.Parse body
}

let private assertError status code (response: HttpResponseMessage) = task {
    equal status response.StatusCode
    use! json = readJson response
    let error = json.RootElement.GetProperty("error")
    equal code (error.GetProperty("code").GetString())
    Assert.False(String.IsNullOrWhiteSpace(error.GetProperty("message").GetString()))
}

[<Theory>]
[<InlineData(1)>]
[<InlineData(2)>]
[<InlineData(3)>]
[<InlineData(4)>]
[<InlineData(5)>]
[<InlineData(6)>]
let ``POST solve returns the exact original solution`` number =
    withDefaultApi (fun client -> task {
        let puzzle = samplePuzzle number
        use! response = postJson client (solveBody puzzle)
        equal HttpStatusCode.OK response.StatusCode
        use! json = readJson response
        let solution = json.RootElement.GetProperty("solution").GetString()
        equal (sampleSolution number) solution
        assertValidSolution puzzle solution
    })

[<Fact>]
let ``API work budget solves every puzzle in the original pool`` () =
    // The API uses a smaller bound than the CLI to protect Lambda invocations.
    let puzzles = poolLines () |> PuzzlePool.parse |> unwrap
    equal 244 puzzles.Length

    for puzzle in puzzles do
        let solution = Sudoku.solveWithLimit Program.defaultSettings.WorkLimit puzzle |> unwrap
        assertValidSolution puzzle solution

[<Theory>]
[<InlineData("{")>]
[<InlineData("")>]
[<InlineData("{\"puzzle\":}")>]
[<InlineData("{} {}")>]
let ``malformed JSON returns a structured bad request`` body =
    withDefaultApi (fun client -> task {
        use! response = postJson client body
        do! assertError HttpStatusCode.BadRequest "invalid_json" response
    })

[<Fact>]
let ``invalid UTF8 inside a JSON string returns bad request`` () =
    withDefaultApi (fun client -> task {
        let prefix = Encoding.UTF8.GetBytes("{\"puzzle\":\"")
        let suffix = Encoding.UTF8.GetBytes("\"}")
        let bytes = Array.concat [prefix; [| 0xFFuy |]; suffix]
        use content = new ByteArrayContent(bytes)
        content.Headers.ContentType <- MediaTypeHeaderValue("application/json")
        use! response = client.PostAsync("/solve", content)
        do! assertError HttpStatusCode.BadRequest "invalid_json" response
    })

[<Fact>]
let ``unpaired Unicode escape inside a JSON string returns bad request`` () =
    withDefaultApi (fun client -> task {
        use! response = postJson client "{\"puzzle\":\"\\ud800\"}"
        do! assertError HttpStatusCode.BadRequest "invalid_json" response
    })

[<Theory>]
[<InlineData("null")>]
[<InlineData("[]")>]
[<InlineData("{}")>]
[<InlineData("{\"puzzle\":null}")>]
[<InlineData("{\"puzzle\":123}")>]
[<InlineData("{\"puzzle\":[0,1]}")>]
[<InlineData("{\"puzzle\":\"123\",\"puzzle\":\"0\"}")>]
let ``wrong JSON shape returns a structured bad request`` body =
    withDefaultApi (fun client -> task {
        use! response = postJson client body
        do! assertError HttpStatusCode.BadRequest "invalid_request" response
    })

[<Theory>]
[<InlineData("")>]
[<InlineData("12")>]
let ``wrong puzzle length returns invalid puzzle`` puzzle =
    withDefaultApi (fun client -> task {
        use! response = postJson client (solveBody puzzle)
        do! assertError HttpStatusCode.BadRequest "invalid_puzzle" response
    })

[<Fact>]
let ``non ASCII digits and duplicate clues return invalid puzzle`` () =
    withDefaultApi (fun client -> task {
        for puzzle in [boardWithClues [30, '１']; boardWithClues [0, '2'; 8, '2']] do
            use! response = postJson client (solveBody puzzle)
            do! assertError HttpStatusCode.BadRequest "invalid_puzzle" response
    })

[<Fact>]
let ``unsolvable puzzle returns 422`` () =
    withDefaultApi (fun client -> task {
        let puzzle = "123456780000000009" + String.replicate 63 "0"
        use! response = postJson client (solveBody puzzle)
        do! assertError HttpStatusCode.UnprocessableEntity "no_solution" response
    })

[<Fact>]
let ``exhausted solver budget returns 503`` () =
    let settings = { Program.defaultSettings with WorkLimit = 1 }
    withApi settings (pool ()) chooseFirst (fun client -> task {
        use! response = postJson client (solveBody hardPuzzle)
        do! assertError HttpStatusCode.ServiceUnavailable "work_limit_exceeded" response
    })

[<Fact>]
let ``a non JSON media type is rejected`` () =
    withDefaultApi (fun client -> task {
        use content = new StringContent(solveBody (samplePuzzle 1), Encoding.UTF8, "text/plain")
        use! response = client.PostAsync("/solve", content)
        do! assertError HttpStatusCode.UnsupportedMediaType "unsupported_media_type" response
    })

[<Fact>]
let ``request size limit accepts the boundary and rejects a larger body`` () =
    withDefaultApi (fun client -> task {
        let body = solveBody (samplePuzzle 1)
        let atLimit = body.PadRight(Endpoints.maxRequestBytes)
        use! atBoundary = postJson client atLimit
        equal HttpStatusCode.OK atBoundary.StatusCode

        use! overBoundary = postJson client (atLimit + " ")
        do! assertError HttpStatusCode.RequestEntityTooLarge "payload_too_large" overBoundary
    })

type private StreamedContent(bytes: byte array) as this =
    inherit HttpContent()

    do this.Headers.ContentType <- MediaTypeHeaderValue("application/json")

    override _.TryComputeLength(length: byref<int64>) =
        length <- 0L
        false

    override _.SerializeToStreamAsync(stream, _) =
        stream.WriteAsync(bytes, 0, bytes.Length)

[<Fact>]
let ``streamed requests cannot bypass the body size limit`` () =
    withDefaultApi (fun client -> task {
        let validBody = solveBody (samplePuzzle 1)
        use content = new StreamedContent(Encoding.UTF8.GetBytes(validBody))
        Assert.False(content.Headers.ContentLength.HasValue)
        use! accepted = client.PostAsync("/solve", content)
        equal HttpStatusCode.OK accepted.StatusCode

        let overLimit = validBody.PadRight(Endpoints.maxRequestBytes + 1)
        use largeContent = new StreamedContent(Encoding.UTF8.GetBytes(overLimit))
        Assert.False(largeContent.Headers.ContentLength.HasValue)
        use! rejected = client.PostAsync("/solve", largeContent)
        do! assertError HttpStatusCode.RequestEntityTooLarge "payload_too_large" rejected
    })

[<Fact>]
let ``generate selects from the configured pool and prevents caching`` () =
    let puzzles = [samplePuzzle 1; samplePuzzle 2]
    let chooseLast count =
        equal 2 count
        count - 1

    withApi Program.defaultSettings (Ok puzzles) chooseLast (fun client -> task {
        use! response = client.GetAsync("/generate")
        equal HttpStatusCode.OK response.StatusCode
        Assert.True(response.Headers.CacheControl.NoStore)
        use! json = readJson response
        equal puzzles[1] (json.RootElement.GetProperty("puzzle").GetString())
    })

[<Fact>]
let ``missing puzzle pool returns a safe error and solve remains available`` () =
    let chooseIndex _ = failwith "A missing pool must not request a random index."
    withApi Program.defaultSettings (Error "Internal file details") chooseIndex (fun client -> task {
        use! response = client.GetAsync("/generate")
        do! assertError HttpStatusCode.ServiceUnavailable "pool_unavailable" response
        let! errorBody = response.Content.ReadAsStringAsync()
        Assert.DoesNotContain("Internal file details", errorBody)

        use! solve = postJson client (solveBody (samplePuzzle 1))
        equal HttpStatusCode.OK solve.StatusCode
    })

[<Fact>]
let ``unsupported routes and methods return the HTTP routing errors`` () =
    withDefaultApi (fun client -> task {
        use! missing = client.GetAsync("/unknown")
        equal HttpStatusCode.NotFound missing.StatusCode
        use! getSolve = client.GetAsync("/solve")
        equal HttpStatusCode.MethodNotAllowed getSolve.StatusCode
        use! postGenerate = client.PostAsync("/generate", null)
        equal HttpStatusCode.MethodNotAllowed postGenerate.StatusCode
    })

[<Fact>]
let ``SPA preflight permits configured browser origins`` () =
    let origin = "https://sudoku.example.com"
    let settings = { Program.defaultSettings with AllowedOrigins = [| origin |] }

    withApi settings (pool ()) chooseFirst (fun client -> task {
        use request = new HttpRequestMessage(HttpMethod.Options, "/solve")
        request.Headers.Add("Origin", origin)
        request.Headers.Add("Access-Control-Request-Method", "POST")
        request.Headers.Add("Access-Control-Request-Headers", "content-type")
        use! response = client.SendAsync request
        equal HttpStatusCode.NoContent response.StatusCode
        equal origin (response.Headers.GetValues("Access-Control-Allow-Origin") |> Seq.exactlyOne)
        Assert.Contains("POST", response.Headers.GetValues("Access-Control-Allow-Methods") |> String.concat ",")

        use actual = new HttpRequestMessage(HttpMethod.Get, "/generate")
        actual.Headers.Add("Origin", origin)
        use! actualResponse = client.SendAsync actual
        equal origin (actualResponse.Headers.GetValues("Access-Control-Allow-Origin") |> Seq.exactlyOne)
    })

[<Fact>]
let ``unconfigured origin does not receive CORS permission`` () =
    withDefaultApi (fun client -> task {
        use request = new HttpRequestMessage(HttpMethod.Get, "/generate")
        request.Headers.Add("Origin", "https://unconfigured.example.com")
        use! response = client.SendAsync request
        equal HttpStatusCode.OK response.StatusCode
        Assert.False(response.Headers.Contains("Access-Control-Allow-Origin"))
    })

[<Fact>]
let ``configuration selects browser origins and a bounded solve limit`` () =
    let defaults = ConfigurationBuilder().Build() |> Program.settingsFromConfiguration
    equal Program.defaultSettings defaults

    let entries =
        [KeyValuePair("Sudoku:WorkLimit", "25"); KeyValuePair("Sudoku:WebOrigin", "https://sudoku.example.com")]

    let settings = ConfigurationBuilder().AddInMemoryCollection(entries).Build() |> Program.settingsFromConfiguration
    equal 25 settings.WorkLimit
    Assert.Contains("http://localhost:5173", settings.AllowedOrigins)
    Assert.Contains("https://sudoku.example.com", settings.AllowedOrigins)

    let invalid = ConfigurationBuilder().AddInMemoryCollection([KeyValuePair("Sudoku:WorkLimit", "-1")]).Build()
    Assert.Throws<ArgumentException>(fun () -> Program.settingsFromConfiguration invalid |> ignore) |> ignore

[<Fact>]
let ``API reads the bundled puzzle pool and reports file errors`` () =
    let path = Path.Combine(puzzleDirectory, "puzzle-pool")
    equal 244 (Program.readPool path |> unwrap |> List.length)

    match Program.readPool (path + ".missing") with
    | Error message -> Assert.Contains("Unable to read puzzle pool", message)
    | Ok _ -> failwith "Missing pool must be reported."
