open System
open System.Threading
open App.Utils
open App.Menus

type ProgramState =
| Starting
| Running
| Terminated

type SpriteState =
| Alive
| Hit
| Dead

type Misil = {
    X: int
    Y: int
}

type State = {
    ProgramState: ProgramState
    AlienX: int
    AlienY: int
    AlienState: SpriteState
    AlienHits: int
    RedibujarPantalla: bool
    Tick: int
    Misiles: Misil list
    EnemigoX: int
    EnemigoY: int
    EnemigoDir: int
    EnemigoEstado: SpriteState
    MisilesEnemigos: Misil list
    ColisionAlien: int
    ColisionEnemigo: int
    UltimoDisparoAlien: int
}

let estadoInicial = {
    ProgramState = Starting
    AlienX = initialAlienX
    AlienY = initialAlienY
    AlienState = Alive
    AlienHits = 0
    RedibujarPantalla = true
    Tick = initialTick
    Misiles = []
    EnemigoX = initialEnemyX
    EnemigoY = initialEnemyY
    EnemigoDir = initialEnemyDir
    EnemigoEstado = Alive
    MisilesEnemigos = []
    ColisionAlien = 0
    ColisionEnemigo = 0
    UltimoDisparoAlien = -alienFireCooldownTicks
}

let dibujarAlien =
    dibujarSprite
        (fun s -> s.AlienX)
        (fun s -> s.AlienY)
        (fun s -> 
            match s.AlienState  with 
            | Alive -> "👽"
            | Hit -> "💥"
            | Dead -> "☠️")

let dibujarEnemigo =
    dibujarSprite
        (fun s -> s.EnemigoX)
        (fun s -> s.EnemigoY)
        (fun s -> 
            match s.EnemigoEstado with 
            | Alive -> "👾"
            | _ -> "💥")

let dibujarMisiles = dibujarMisilesCon (fun s -> s.Misiles) (fun misil -> misil.X) (fun misil -> misil.Y) ConsoleColor.Yellow "=>"
let dibujarMisilesEnemigos = dibujarMisilesCon (fun s -> s.MisilesEnemigos) (fun misil -> misil.X) (fun misil -> misil.Y) ConsoleColor.Red "<="

let redibujarPantalla state =
    if state.RedibujarPantalla then 
        Console.Clear()
        [|
            dibujarAlien
            dibujarMisiles
            dibujarEnemigo
            dibujarMisilesEnemigos
        |]
        |> Array.iter (fun f -> f state)
        {state with RedibujarPantalla=false}
    else
        state

let actualizarTick state =
    {state with Tick = state.Tick + tickIncrement}

let actualizarMisiles =
    actualizarLista
        (fun s -> s.Misiles)
        (fun s nuevos -> { s with Misiles = nuevos })
        (fun misil -> { misil with X = misil.X + alienMissileStep })
        (fun misil -> misil.X < rightBound)
        (fun s -> { s with RedibujarPantalla = true })

let actualizarMisilesEnemigos =
    actualizarLista
        (fun s -> s.MisilesEnemigos)
        (fun s nuevos -> { s with MisilesEnemigos = nuevos })
        (fun misil -> { misil with X = misil.X - enemyMissileStep })
        (fun misil -> misil.X >= leftBound)
        (fun s -> { s with RedibujarPantalla = true })

let actualizarDisparoEnemigo state =
    if state.EnemigoEstado = Alive && state.Tick % enemyFireTickInterval = 0 then 
        let nuevoMisil = {
            X = state.EnemigoX - enemyShootOffset
            Y = state.EnemigoY
        }
        {state with MisilesEnemigos = nuevoMisil :: state.MisilesEnemigos; RedibujarPantalla = true}
    else
        state
let actualizarEnemigo state =
    if state.EnemigoEstado = Alive && state.Tick % enemyMovementTickInterval = 0 then 
        let nuevaY = state.EnemigoY + state.EnemigoDir * enemyMoveStep
        match nuevaY with 
        | y when y > bottomBound -> bottomBound, -enemyMoveStep
        | y when y < topBound -> topBound, enemyMoveStep
        | y -> y, state.EnemigoDir
        |> fun (y,dir) ->
            {state with EnemigoY=y;EnemigoDir=dir;RedibujarPantalla=true}
    else
        state

let detectarColisionConAlien =
    detectarColision
        (fun s -> s.MisilesEnemigos)
        (fun state misil -> misil.X = state.AlienX + 1 && misil.Y = state.AlienY)
        (fun state nuevosMisiles -> { state with AlienState = Hit; MisilesEnemigos = nuevosMisiles; ColisionAlien = state.Tick; AlienHits = state.AlienHits + 1 })
        (fun s -> { s with RedibujarPantalla = true })

let detectarColisionConEnemigo =
    detectarColision
        (fun s -> s.Misiles)
        (fun state misil -> misil.X = state.EnemigoX - 1 && misil.Y = state.EnemigoY)
        (fun state nuevosMisiles -> { state with EnemigoEstado = Hit; Misiles = nuevosMisiles; ColisionEnemigo = state.Tick })
        (fun s -> { s with RedibujarPantalla = true })

let resetAlien =
    resetHitSprite
        (fun s -> s.AlienState = Hit)
        (fun s -> { s with AlienState = Alive })
        (fun s -> s.ColisionAlien)
        (fun s -> s.Tick)
        (fun s -> { s with RedibujarPantalla = true })

let resetEnemigo =
    resetHitSprite
        (fun s -> s.EnemigoEstado = Hit)
        (fun s -> { s with EnemigoEstado = Alive })
        (fun s -> s.ColisionEnemigo)
        (fun s -> s.Tick)
        (fun s -> { s with RedibujarPantalla = true })

let detectarMuerte state =
    if state.AlienHits >= maxAlienHits then
        { state with AlienState = Dead; ProgramState = Terminated; RedibujarPantalla = true }
    else
        state
let procesarTecladoApp key state =
    match key with 
    | ConsoleKey.Escape ->
        match mostrarMenuPausa () with
        | Resume -> {state with RedibujarPantalla = true}
        | Menu -> { estadoInicial with ProgramState = Starting }
    | _ -> state
let procesarTecladoAlien key state =
    if state.AlienState = Alive then 
        match key with 
        | ConsoleKey.Spacebar when state.Tick - state.UltimoDisparoAlien >= alienFireCooldownTicks ->
            let nuevoMisil = {
                X = state.AlienX + alienShootOffset
                Y = state.AlienY
            }
            {state with Misiles = nuevoMisil :: state.Misiles; UltimoDisparoAlien = state.Tick}
        | ConsoleKey.UpArrow ->
            {state with AlienY = max topBound (state.AlienY - alienMoveStep)}
        | ConsoleKey.DownArrow ->
            {state with AlienY = min bottomBound (state.AlienY + alienMoveStep)}
        | ConsoleKey.LeftArrow ->
            {state with AlienX = max leftBound (state.AlienX - alienMoveStep)}
        | ConsoleKey.RightArrow ->
            {state with AlienX = min rightBound (state.AlienX + alienMoveStep)}
        | _ -> state
        |> fun nuevoEstado ->
            if nuevoEstado <> state then 
                {nuevoEstado with RedibujarPantalla=true}
            else
                state
    else
        state

let procesarTeclado state =
    if Console.KeyAvailable then 
        let k = Console.ReadKey true
        
        // Vaciamos el buffer de teclas pendientes para evitar que se acumulen 
        // disparos si el jugador mantiene presionada la barra espaciadora.
        while Console.KeyAvailable do Console.ReadKey true |> ignore

        state
        |> procesarTecladoApp k.Key
        |> procesarTecladoAlien k.Key
    else
        state

let rec mainLoop state =
    state
    |> actualizarTick
    |> actualizarMisiles
    |> actualizarEnemigo
    |> actualizarDisparoEnemigo
    |> actualizarMisilesEnemigos
    |> detectarColisionConAlien
    |> detectarMuerte
    |> detectarColisionConEnemigo
    |> resetAlien
    |> resetEnemigo
    |> procesarTeclado
    |> redibujarPantalla
    |> fun nuevoEstado ->
        match nuevoEstado.ProgramState with
        | Terminated
        | Starting ->
            nuevoEstado
        | _ ->
            Thread.Sleep gameLoopDelayMs
            nuevoEstado |> mainLoop

let iniciarDesdeMenu state =
    match state.ProgramState with
    | Starting ->
        match mostrarMenuPrincipal () with
        | CargarPartida -> { estadoInicial with ProgramState = Running }
        | PartidaNueva -> { estadoInicial with ProgramState = Running }
        | Salir -> { state with ProgramState = Terminated }
    | _ -> state

let rec iniciarJuego state =
    let estadoInicialMenu = iniciarDesdeMenu state
    if estadoInicialMenu.ProgramState = Terminated then
        ()
    else
        let finalState = mainLoop estadoInicialMenu
        if finalState.AlienState = Dead then
            match mostrarMenuGameOver () with
            | Retry -> iniciarJuego estadoInicial
            | MainMenu -> iniciarJuego { estadoInicial with ProgramState = Starting }
        else
            match finalState.ProgramState with
            | Starting -> iniciarJuego { estadoInicial with ProgramState = Starting }
            | _ -> ()

Console.Clear()
Console.CursorVisible <- false

iniciarJuego estadoInicial

Console.Clear()
Console.CursorVisible <- true
