// Задание 2. Вариант 7.
// Найти количество чётных цифр в записи натурального числа

open System

/// Возвращает количество чётных цифр в десятичной записи числа
/// n - натуральное число
/// Возвращает: количество чётных цифр (int)
let rec Digits n acc =
    if n = 0 then acc
    else
        let lastDigit = n % 10
        let newAcc = if lastDigit % 2 = 0 then acc + 1 else acc
        Digits (n / 10) newAcc

[<EntryPoint>]
let main args =
    printf "Введите натуральное число: "
    let input = Console.ReadLine()

    match Int32.TryParse input with
    | true, number when number > 0 ->
        let result = Digits number 0
        printfn "Количество чётных цифр: %d" result
    | true, _ ->
        printfn "Ошибка: число должно быть натуральным (положительным)."
    | false, _ ->
        printfn "Ошибка: введите корректное целое число."

    0