// Задание 1. Вариант 7.
// Сформировать список из чисел, обратных вводимым значениям

open System

/// Рекурсивно строит список обратных чисел
/// count - сколько чисел ещё нужно ввести
/// acc - уже собранные обратные значения
/// Возвращает список float в порядке ввода
let rec build count (acc: float list) =
    if count <= 0 then
        acc
    else
        printf "Введите число: "
        let input = Console.ReadLine()
        match Double.TryParse input with
        | true, x when x <> 0.0 ->
            // Корректный ненулевой ввод – добавляем обратное значение
            let newAcc = acc @ [1.0 / x]
            build (count - 1) newAcc
        | true, 0.0 ->
            printfn "Ошибка: ноль не имеет обратного. Повторите ввод."
            build count acc
        | false, _ ->
            printfn "Ошибка: требуется число. Повторите ввод."
            build count acc

[<EntryPoint>]
let main args =
    printf "Введите количество чисел: "
    match Int32.TryParse (Console.ReadLine()) with
    | true, count when count > 0 ->
        let result = build count []
        printfn "Список обратных чисел: %A" result
    | true, _ ->
        printfn "Количество должно быть положительным числом."
    | false, _ ->
        printfn "Некорректный ввод количества."

    0