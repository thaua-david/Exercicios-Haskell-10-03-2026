module Exercicios where


    --1--

    --definição do tipo pergunta--
    data Pergunta = Sim|Não deriving Show

 -- Função pergNum: converte uma Pergunta em 1 (Sim) ou 0 (Nao)
    pergNum :: Pergunta -> Int
    pergNum Sim = 1
    pergNum Não = 0


    -- Função listPergs: converte uma lista de Perguntas em uma lista de 0s e 1s
    listPergs :: [Pergunta] -> [Int]
    listPergs [] = [] 
    listPergs (x:xs) = pergNum x : listPergs xs


    --Função and' usa a regra and para receber sims e nãos e retornar sim ou não com base na regra and
    and' :: Pergunta -> Pergunta -> Pergunta
    and' Sim Sim = Sim
    and' _ _ = Não

    --Função or' usa a regra or para receber sims e nãos e retornar sim ou não com base na regra or
    or' :: Pergunta -> Pergunta -> Pergunta
    or' Sim Sim = Sim
    or' Sim Não = Sim
    or' Não Sim = Sim
    or' Não Não = Não

    --Função not' idem aos anteriores, mas, usando o not lógico.
    not' :: Pergunta -> Pergunta
    not' Sim = Não 
    not' Não = Sim





    --8--
    funcao :: [Int] -> [Int]
    funcao xs = reverse (filter (\x -> x >= 0 && odd x && x `mod` 7 /= 0) xs)




    --12--
    data Binario = Um|Zero deriving Show

 --Usando List comprehension para converter uma lista de binários em uma lista de Ints
    binList :: [Binario] -> [Int]
    binList xs = [case x of Um -> 1; Zero -> 0 | x <- xs]





    --16--
    -- Definição do tipo Numero com dois value constructors: Ok (valor) e Erro (mensagem)
    data Numero = Ok Double | Erro String deriving Show

    -- Função dividir: recebe dois Double e retorna Numero
    -- Caso o divisor seja 0, retorna Erro com mensagem apropriada
    dividir :: Double -> Double -> Numero
    dividir _ 0 = Erro "Divisão por zero"
    dividir x y = Ok (x / y)





    --21--

 --Supondo que o tipo Moeda já esteja definido como:
    data Moeda = Moeda Double TipoMoeda
    data TipoMoeda = Real | Dollar | Euro deriving Show

    --Função maxMoeda: recebe uma lista de moedas e retorna o maior valor absoluto
    maxMoeda :: [Moeda] -> Double
    maxMoeda xs = maximum [v | Moeda v _ <- xs]




