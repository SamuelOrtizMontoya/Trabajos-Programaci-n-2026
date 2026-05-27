module App.Menus

open System
open App.Utils

type MainMenuChoice =
    | CargarPartida
    | PartidaNueva
    | Salir

type PauseMenuChoice =
    | Resume
    | Menu

type GameOverChoice =
    | Retry
    | MainMenu

let private opcionTextoMain = function
    | CargarPartida -> "                   Cargar partida"
    | PartidaNueva -> "                   Partida Nueva"
    | Salir -> "                   Salir"

let private opcionTextoGameOver = function
    | Retry -> "                    Volver a intentarlo"
    | MainMenu -> "                    Menu Principal"

let private opcionTextoPausa = function
    | Resume -> "                    Volver a la partida"
    | Menu -> "                    Menu"

let private dibujarMenu (titulo: string) (opciones: 'a list) (opcionATexto: 'a -> string) (seleccion: int) =
    Console.Clear()
    Console.CursorVisible <- false
    Console.ForegroundColor <- ConsoleColor.White
    Console.WriteLine($"                   ╔════════════════════════╗")
    Console.WriteLine($"                   ║      {titulo.PadRight(18).Substring(0,18)}║")
    Console.WriteLine($"                   ╚════════════════════════╝")
    Console.WriteLine()
    Console.WriteLine("               Usa ↑ ↓ y Enter para seleccionar")
    Console.WriteLine()
    opciones
    |> List.iteri (fun i (opcion: 'a) ->
        if i = seleccion then
            Console.ForegroundColor <- ConsoleColor.Green
            Console.WriteLine($"▶ {opcionATexto opcion}")
        else
            Console.ForegroundColor <- ConsoleColor.DarkGray
            Console.WriteLine($"  {opcionATexto opcion}"))
    Console.ResetColor()


let private mostrarMenu (titulo: string) (opciones: 'a list) (opcionATexto: 'a -> string) : 'a =
    let rec loop (seleccion: int) =
        dibujarMenu titulo opciones opcionATexto seleccion
        match Console.ReadKey true with
        | key when key.Key = ConsoleKey.UpArrow ->
            loop ((seleccion + opciones.Length - 1) % opciones.Length)
        | key when key.Key = ConsoleKey.DownArrow ->
            loop ((seleccion + 1) % opciones.Length)
        | key when key.Key = ConsoleKey.Enter ->
            opciones.[seleccion] // Devuelve la opción seleccionada
        | _ ->
            loop seleccion
    loop 0

let mostrarMenuPrincipal () =
    mostrarMenu "MENU PRINCIPAL" [ CargarPartida; PartidaNueva; Salir ] opcionTextoMain

let mostrarMenuGameOver () =
    mostrarMenu "GAME OVER" [ Retry; MainMenu ] opcionTextoGameOver

let mostrarMenuPausa () =
    mostrarMenu "PAUSA" [ Resume; Menu ] opcionTextoPausa
