//Сколько в дереве, содержащем натуральные числа, элементов заданной значности (например, трёхзначных)? Значность задается.
open System

type BinTree =
    Node of int * BinTree * BinTree
    | Nil

//Функция ввода нат числа
let rec inputNatNum() : int =
    let input = Console.ReadLine()
    let succes, n = Int32.TryParse(input)
    if succes && n > 0 then
        n
    else
        printfn "Число не натуральное! Повторите ввод: "
        inputNatNum()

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
let printTree tree = 
    trav infix (fun x dep -> printfn "%s%A" (spaces dep) x) tree

//Функция подсчета чисел
let rec countNumbers tarDigits tree : int=
    match tree with
    | Nil -> 0
    | Node (value, left, right) -> 
        let res = 
            if (value/tarDigits) > 0 && (value/tarDigits) < 10 then 
                1 
            else 
                0
        res + countNumbers tarDigits left + countNumbers tarDigits right

[<EntryPoint>]
let main _ = 
    let listValue =
        [
            printf "Введите количество чисел: "
            let n = inputNatNum()
            let rand = new Random()
            for i in 1..n do
                yield rand.Next(1, 1000)
        ]
    printfn "Исходный список %A" listValue
    let btree = List.fold insert Nil listValue
    printfn "Структура дерева: "
    printTree btree
    printf "Введите значность: "
    let znach = inputNatNum()
    let countDig = int(10. ** float(znach-1))
    let numTree = countNumbers countDig btree
    printfn "Количество чисел со значимостью %i в дереве %i" znach numTree
    0
