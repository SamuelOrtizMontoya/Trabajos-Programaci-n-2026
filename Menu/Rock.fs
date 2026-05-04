module App.Rock
open System
open System.Threading
open App.Utils

type RockState =
| Falling
| Terminated

type State = {
    RockState: RockState
    X: int
    Y: int
    RedrawScreen: bool
    Tick: int
}

let initialState = {
    RockState = Falling
    X = Console.BufferWidth/2
    Y = 0
    RedrawScreen = true
    Tick = -1
}   

let updateTick state =
    {state with Tick = state.Tick + 1}

let redrawScreen state =
    if state.RedrawScreen then
        Console.Clear()
        displayMessage state.X state.Y ConsoleColor.Red "O"
        {state with RedrawScreen = false}
    else
        state


let updateRockKeyboard key state =
    let newState =
        match key with 
        | ConsoleKey.LeftArrow -> {state with X = max 0 (state.X-1)}
        | ConsoleKey.RightArrow -> {state with X = min (Console.BufferWidth-1) (state.X+1)}
        | ConsoleKey.Escape -> {state with RockState = Terminated}
        | _ -> state
    if newState <> state then
        {newState with RedrawScreen = true}
    else
        state

let processKeyboard state =
    if Console.KeyAvailable then
        let key = Console.ReadKey(true)
        state
        |> updateRockKeyboard key.Key
    else
        state

let updateRock state =
    let shouldMove = state.Tick <> 0 && state.Tick % 5 = 0
    if shouldMove then
        let newY = min (Console.BufferHeight - 1) (state.Y + 1)
        let newState = { state with Y = newY }
        let newState =
            if newY = Console.BufferHeight - 1 then
                { newState with RockState = Terminated; RedrawScreen = true }
            elif newState <> state then
                { newState with RedrawScreen = true }
            else
                state
        newState
    else
        state

let rec mainloop state = 
    if state.RockState = Terminated then
        state
    else
        let newState = state |> updateTick |> processKeyboard |> updateRock |> redrawScreen
        Thread.Sleep 25
        mainloop newState

let mostrarRoca() =
    let oldForeground = Console.ForegroundColor
    let oldCursor = Console.CursorVisible
    Console.CursorVisible <- false
    Console.Clear()

    let finalState = initialState |> mainloop

    Console.SetCursorPosition(0, Console.BufferHeight - 2)
    Console.ForegroundColor <- ConsoleColor.White
    Console.WriteLine("Simulacion finalizada. Presione cualquier tecla para volver...")
    Console.ReadKey(true) |> ignore

    Console.CursorVisible <- oldCursor
    Console.ForegroundColor <- oldForeground
    Console.Clear()