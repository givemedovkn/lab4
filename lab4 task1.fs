//Дерево содержит целые числа. К каждому числу приписать заданную цифру в начало
open System

type BinTree =
    Node of int * BinTree * BinTree
    | Nil

//Функция ввода количества элементов
let rec inputNatNum() : int =
    let input = Console.ReadLine()
    let succes, n = Int32.TryParse(input)
    if succes && n > 0 then
        n
    else
        printfn "Число не натуральное! Повторите ввод: "
        inputNatNum()

//Функция ввода цифры
let rec inputDigit() : int =
    let input = Console.ReadLine()
    let succes, digit = Int32.TryParse(input)
    if succes && digit >= 0 && digit <=9 then
        digit
    else
        printfn "Введена не цифра! Повторите ввод: "
        inputDigit()

//Функция вставки в дерево
let rec insert tree num =
    match tree with
    | Nil -> Node(num, Nil, Nil)
    | Node(value, left, right) -> 
        if num < value then 
            Node(value, insert left num, right)
        else 
            Node(value, left, insert right num)


//Определяет обход
let infix root left right = (right(); root(); left())

let trav strategy action tree =
    let rec walk curTree depth =
        match curTree with
        | Node (value, left, right) -> 
            strategy (fun () -> action value depth)
                     (fun () -> walk left (depth + 1))
                     (fun () -> walk right (depth + 1))
        | Nil -> ()

    walk tree 0

let spaces n = String.replicate n "  "

//Главная функция вывода
let printTree T = 
    trav infix (fun x dep -> printfn "%s%A" (spaces dep) x) T

//Функция добавления цифры
let rec addDigit digit tree =
    match tree with
    | Nil -> Nil
    | Node (value, left, right) -> 
        let sign = 
            if value < 0 then 
                "-" 
            else 
                ""
        let combStr = string digit + string (abs value)
        let newValue = int (sign + combStr)

        Node (newValue, addDigit digit left, addDigit digit right)

[<EntryPoint>]
let main _ = 
    let listValue =
        [
            printf "Введите количество чисел: "
            let n = inputNatNum()
            let rand = new Random()
            for i in 1..n do
                yield rand.Next(-300, 300)
        ]
    printfn "Исходный список %A" listValue
    let btree = List.fold insert Nil listValue
    printfn "Структура дерева: "
    printTree btree
    printf "Введите цифру: "
    let digit = inputDigit()
    let newBTree = addDigit digit btree
    printfn "Новое дерево: "
    printTree newBTree
    0
