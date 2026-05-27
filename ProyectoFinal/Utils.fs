module App.Utils

open System

let mostrarMensaje x y color (msg:string) =
    Console.SetCursorPosition(x,y)
    Console.ForegroundColor <- color
    msg |> Console.Write

let maxAlienHits = 3
let hitResetDelayTicks = 50
let enemyMovementTickInterval = 4
let alienFireCooldownTicks = 12
let enemyFireTickInterval = 10
let gameLoopDelayMs = 25
let tickIncrement = 1
let alienMoveStep = 1
let enemyMoveStep = 1
let alienMissileStep = 1
let enemyMissileStep = 1
let initialTick = -1
let initialAlienX = Console.BufferWidth / 2
let initialAlienY = Console.BufferHeight / 2
let initialEnemyX = Console.BufferWidth - 2
let initialEnemyY = 0
let initialEnemyDir = 1
let alienShootOffset = 2
let enemyShootOffset = 2

let rightBound = Console.BufferWidth - 2
let bottomBound = Console.BufferHeight - 1
let leftBound = 0
let topBound = 0

let dibujarSprite getX getY getSprite state =
    mostrarMensaje (getX state) (getY state) ConsoleColor.Yellow (getSprite state)

let dibujarMisilesCon getMisiles getX getY color sprite state =
    state
    |> getMisiles
    |> List.iter (fun misil -> mostrarMensaje (getX misil) (getY misil) color sprite)

let actualizarLista<'state,'item when 'item : equality> (getItems: 'state -> 'item list) (setItems: 'state -> 'item list -> 'state) (transform: 'item -> 'item) (keep: 'item -> bool) (markDirty: 'state -> 'state) (state: 'state) : 'state =
    let items = getItems state
    if items = [] then state
    else
        let nuevos =
            items
            |> List.map transform
            |> List.filter keep
        setItems (markDirty state) nuevos

let detectarColision<'state,'item> (getMisiles: 'state -> 'item list) (hitCondition: 'state -> 'item -> bool) (onHit: 'state -> 'item list -> 'state) (markDirty: 'state -> 'state) (state: 'state) : 'state =
    let misiles = getMisiles state
    let nuevosMisiles = misiles |> List.filter (fun misil -> not (hitCondition state misil))
    if nuevosMisiles.Length <> misiles.Length then
        onHit state nuevosMisiles
        |> markDirty
    else
        state

let resetHitSprite isHit setSpriteState getColision getTick markDirty state =
    if isHit state then 
        let tiempo = getTick state - getColision state
        if tiempo >= hitResetDelayTicks then 
            state
            |> setSpriteState
            |> markDirty
        else
            state
    else
        state
