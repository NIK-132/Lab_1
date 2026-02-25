// Задание 3. Вариант 7.
// Реализация основных операций над комплексными числами

open System

/// Комплексное число в виде действительной и мнимой частей.
type Complex = { Re: float; Im: float }

/// Создаёт комплексное число из действительной и мнимой частей.
let mkComplex re im = { Re = re; Im = im }

/// Сложение комплексных чисел.
/// (a + bi) + (c + di) = (a + c) + (b + d)i
let add (z1: Complex) (z2: Complex) =
    { Re = z1.Re + z2.Re; Im = z1.Im + z2.Im }

/// Вычитание комплексных чисел.
/// (a + bi) - (c + di) = (a - c) + (b - d)i
let sub (z1: Complex) (z2: Complex) =
    { Re = z1.Re - z2.Re; Im = z1.Im - z2.Im }

/// Умножение комплексных чисел.
/// (a + bi)(c + di) = (ac - bd) + (ad + bc)i
let mult (z1: Complex) (z2: Complex) =
    { Re = z1.Re * z2.Re - z1.Im * z2.Im
      Im = z1.Re * z2.Im + z1.Im * z2.Re }

/// Деление комплексных чисел.
/// (a + bi) / (c + di) = ( (a + bi)(c - di) ) / (c^2 + d^2)
/// Возвращает Option, т.к. возможно деление на ноль.
let divide (z1: Complex) (z2: Complex) =
    let denominator = z2.Re * z2.Re + z2.Im * z2.Im
    if denominator = 0.0 then
        None
    else
        let re = (z1.Re * z2.Re + z1.Im * z2.Im) / denominator
        let im = (z1.Im * z2.Re - z1.Re * z2.Im) / denominator
        Some { Re = re; Im = im }

/// Возведение комплексного числа в целую неотрицательную степень.
/// Для нечётного n: z^n = z * z^(n-1) (здесь n-1 становится чётным)
/// Для чётного n: z^n = (z^2)^(n/2)
/// Возвращает Option, т.к. степень должна быть >= 0.
let pow (z: Complex) (n: int) =
    if n < 0 then
        None
    else
        let rec loop (baseZ: Complex) (exp: int) (acc: Complex) =
            if exp = 0 then
                acc
            elif exp % 2 = 1 then
                loop baseZ (exp - 1) (mult acc baseZ)
            else
                loop (mult baseZ baseZ) (exp / 2) acc
        let one = { Re = 1.0; Im = 0.0 }
        Some (loop z n one)

/// Форматирует комплексное число для вывода.
let formatComplex (z: Complex) =
    let sign = if z.Im >= 0.0 then "+" else ""
    $"{z.Re:F2} {sign}{z.Im:F2}i"

/// Чтение вещественного числа с повторением при ошибке.
let rec readFloat prompt =
    printf "%s" prompt
    let input = Console.ReadLine()
    match Double.TryParse input with
    | true, value -> value
    | _ ->
        printfn "Ошибка: введите число (разделитель ',')."
        readFloat prompt

/// Чтение целого числа с повторением при ошибке.
let rec readInt prompt =
    printf "%s" prompt
    let input = Console.ReadLine()
    match Int32.TryParse input with
    | true, value -> value
    | _ ->
        printfn "Ошибка: введите целое число."
        readInt prompt

/// Ввод комплексного числа.
let readComplex (name: string) =
    printfn "Введите комплексное число %s (действительная и мнимая части):" name
    let re = readFloat "  Действительная часть: "
    let im = readFloat "  Мнимая часть: "
    mkComplex re im

/// Вывод меню операций и получение выбора.
let rec chooseOperation () =
    printfn "\nВыберите операцию:"
    printfn "  1 - Сложение"
    printfn "  2 - Вычитание"
    printfn "  3 - Умножение"
    printfn "  4 - Деление"
    printfn "  5 - Возведение в степень"
    printfn "  0 - Выход"
    printf "Ваш выбор: "
    let input = Console.ReadLine()
    match input with
    | "1" -> Some 1
    | "2" -> Some 2
    | "3" -> Some 3
    | "4" -> Some 4
    | "5" -> Some 5
    | "0" -> None
    | _ ->
        printfn "Неверный выбор. Попробуйте снова."
        chooseOperation ()

[<EntryPoint>]
let main args =
    printfn "=== Калькулятор комплексных чисел ===\n"

    let rec mainLoop () =
        match chooseOperation () with
        | None -> printfn "Выход из программы."
        | Some op ->
            match op with
            | 1 -> // сложение
                let a = readComplex "A"
                let b = readComplex "B"
                let result = add a b
                printfn "\n%s + %s = %s" (formatComplex a) (formatComplex b) (formatComplex result)
                mainLoop ()
            | 2 -> // вычитание
                let a = readComplex "A"
                let b = readComplex "B"
                let result = sub a b
                printfn "\n%s - %s = %s" (formatComplex a) (formatComplex b) (formatComplex result)
                mainLoop ()
            | 3 -> // умножение
                let a = readComplex "A"
                let b = readComplex "B"
                let result = mult a b
                printfn "\n%s * %s = %s" (formatComplex a) (formatComplex b) (formatComplex result)
                mainLoop ()
            | 4 -> // деление
                let a = readComplex "A"
                let b = readComplex "B"
                match divide a b with
                | Some result ->
                    printfn "\n%s / %s = %s" (formatComplex a) (formatComplex b) (formatComplex result)
                | None ->
                    printfn "\nОшибка: деление на ноль (комплексное число B имеет нулевые части)."
                mainLoop ()
            | 5 -> // возведение в степень
                printfn "Возведение в степень (число ^ целая неотрицательная степень)."
                let a = readComplex "A"
                let exponent = readInt "Показатель степени (целое неотрицательное число): "
                match pow a exponent with
                | Some result ->
                    printfn "\n%s^%d = %s" (formatComplex a) exponent (formatComplex result)
                | None ->
                    printfn "\nОшибка: показатель степени должен быть неотрицательным."
                mainLoop ()
            | _ -> mainLoop ()

    mainLoop ()
    0