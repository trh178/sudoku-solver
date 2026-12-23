module Sudoku.Api.Program

open System
open System.IO
open System.Threading.Tasks
open Amazon.Lambda.AspNetCoreServer.Hosting
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Http
open Microsoft.Extensions.Configuration
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Logging
open Sudoku.Core

type ApiSettings =
    { WorkLimit: int
      AllowedOrigins: string array }

let defaultSettings =
    { WorkLimit = 1000
      AllowedOrigins = [| "http://localhost:5173"; "http://127.0.0.1:5173" |] }

let settingsFromConfiguration (configuration: IConfiguration) =
    let workLimit = configuration.GetValue<int>("Sudoku:WorkLimit", defaultSettings.WorkLimit)
    let webOrigin = configuration["Sudoku:WebOrigin"]

    if workLimit < 0 then
        invalidArg "Sudoku:WorkLimit" "Work limit must be nonnegative."

    let origins =
        if String.IsNullOrWhiteSpace webOrigin then defaultSettings.AllowedOrigins
        else Array.append defaultSettings.AllowedOrigins [| webOrigin |]

    { WorkLimit = workLimit; AllowedOrigins = origins }

let readPool path =
    try
        File.ReadLines path |> PuzzlePool.parse |> Result.mapError ErrorMessages.pool
    with
    | :? IOException as ex -> Error $"Unable to read puzzle pool: {ex.Message}"
    | :? UnauthorizedAccessException as ex -> Error $"Unable to read puzzle pool: {ex.Message}"

let createApp (builder: WebApplicationBuilder) settings (pool: Result<string list, string>) chooseIndex =
    builder.Services.AddAWSLambdaHosting(LambdaEventSource.HttpApi) |> ignore
    builder.Logging.AddFilter("Microsoft.AspNetCore", LogLevel.Warning) |> ignore

    builder.Services.AddCors(fun options ->
        options.AddDefaultPolicy(fun policy ->
            policy.WithOrigins(settings.AllowedOrigins)
                .WithMethods("GET", "POST")
                .WithHeaders("Content-Type")
                |> ignore))
    |> ignore

    let app = builder.Build()

    match pool with
    | Error message -> app.Logger.LogWarning("Puzzle pool unavailable: {PoolError}", box message)
    | Ok _ -> ()

    app.UseCors() |> ignore

    app.MapPost("/solve", Func<HttpRequest, Task<IResult>>(Endpoints.solve settings.WorkLimit)) |> ignore
    app.MapPost("/hint", Func<HttpRequest, Task<IResult>>(Endpoints.hint settings.WorkLimit)) |> ignore
    app.MapGet("/generate", Func<HttpContext, IResult>(Endpoints.generate chooseIndex pool)) |> ignore

    app

[<EntryPoint>]
let main args =
    let builder = WebApplication.CreateBuilder args
    let settings = settingsFromConfiguration builder.Configuration
    let poolPath = Path.Combine(AppContext.BaseDirectory, "puzzles", "puzzle-pool")
    let app = createApp builder settings (readPool poolPath) Random.Shared.Next
    app.Run()
    0
