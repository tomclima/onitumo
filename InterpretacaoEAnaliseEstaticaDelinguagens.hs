{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Redundant bracket" #-}
{-# HLINT ignore "Use :" #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
module InterpretacaoEAnaliseEstaticaDelinguagens where



-- Interpretadores recebem programas como entrada. Strings como
--
-- "def inc = (lambda x . + x 1); def v = + 3 2; def resultado = inc v"
--
-- são dadas como entrada, e a saída é o resultado da execução.
--
-- Para interpretar programas, precisamos representr os programas de forma
-- abstrata, como uma árvore resultante do processo de parsing. Para
-- representar os programas de uma linguagem funcional simples,
-- temos o seguinte (identificador, número, lambda exp, aplicação, definição
-- e programa).

type Id = String
type Numero = Double

-- Nas linguagens com atribuição (o valor de uma variável pode mudar ao
-- longo da execução), precisamos lidar com a noção de estado. Além do
-- ambiente contendo definições imutáveis, precisamos de uma noção de estado, ou
-- memória, para armazenar os valores das variáveis em um determinado ponto da
-- execução. A função de interpretação não só recebe o estado como parâmetro.
-- Ela também retorna como resultado o valor da interpretação e o novo estado,
-- contendo as alterações nos valores das variáveis.

-- Para simplifcar, temos apenas termos na linguagem, incluindo atribuições
-- (que podem representar tanto definições no sentido do interpretador anterior
-- quanto mudanças nos valores de variáveis) e composição sequencial (como o ";"
-- em Java, que entre outras coisas faz o papel da lista de definições da linguagem
-- anterior). Representamos, por simplicidade, soma como um termo específico da
-- linguagem.


data Termo = Var          Id -- variavel
           | Lit          Numero -- numero
           | Som          Termo Termo -- soma
           | Lam          Id Termo -- definição de função lambda
           | Apl          Termo Termo -- aplicação de função
           | Atr          Id Termo -- atribuição 
           | Seq          Termo Termo -- sequencia de termos
           | ClassDecl    Id (Maybe Id) Termo -- declaração de classe com possibilidade de herança
           | New          Id -- instanciamento de objeto
           | GetField     Termo Id -- chamamento de método
           | SetField     Termo Id Termo
           | InstanceOf   Termo Id
           | If           Termo Termo Termo
           | Eq           Termo Termo
           | Not          Termo
           | While        Termo Termo
           | For          Termo Termo Termo Termo 
           | Nop





-- A aplicação "(lambda x . + x 2) 3" seria
termo1 = (Apl (Lam "x" (Som (Var "x") (Lit 2))) (Lit 3))

-- A aplicação "(lambda x . + x y) 3" seria
termo2 = (Apl (Lam "x" (Som (Var "x") (Var "y"))) (Lit 3))

-- A composição sequencial "y := (lambda x . + x y) 3 ; (lambda x . + x y) 3" seria
termo3 = (Seq (Atr "y" termo2) termo2)

-- A composição sequencial "y := 3 ; (lambda x . + x y) 3" seria
sq1 = (Seq (Atr "y" (Lit 3)) termo2)

-- A composição sequencial "y := 3 ; y := (lambda x . + x y) 3 ; (lambda x . + x y) 3" seria
sq2 = (Seq (Atr "y" (Lit 3)) termo3)

-- A composição sequencial "y := (z := 5) + z ; y := (lambda x . + x y) 3 ; (lambda x . + x y) 3" seria
sq3 = (Seq (Atr "y" (Som (Atr "z" (Lit 5)) (Var "z"))) termo3)



data Valor = Num Double
           | Boole Bool
           | Obj Estado
           | ObjReference Id
           | ClassDef Estado
           | Fun (Valor -> Estado -> (Valor,Estado))
           | Erro

type Estado = [(Id,Valor)]


int :: [(Id, Valor)] -> Termo -> [(Id, Valor)] -> (Valor, [(Id, Valor)])
int a (Var x) e = (search x (a ++ e), e)

int a (Lit n) e = (Num n, e)

int a (Som t u) e = (somaVal v1 v2, e2)
                    where (v1,e1) = int a t e
                          (v2,e2) = int a u e1


int a (Lam x t) e = (Fun (\v e' -> int ((x,v):a) t e'), e) -- funções agora armazeam o estado do momento em que foram declaradas

int a (Apl t u) e = app v1 v2 e2
                    where (v1,e1) = int a t e
                          (v2,e2) = int a u e1

int a (Atr x t) e = (v1, wr (x, v1) e1)
  where (v1, e1) = int a t e


int a (Seq t u) e = int a u e1
                    where (_,e1) = int a t e

int a (ClassDecl n Nothing s) e = (ClassDef e1, storeClass (n, ClassDef e1) e)
  where (_, e1) = int a s []

-- class declaration
int a (ClassDecl n (Just super) s) e = 

  let 
    superVal = searchClass super e

    superstate = 
      case superVal of       
        ClassDef st -> st
        _ -> error ("Superclass " ++ super ++ " not found or is not a class.")

    (_, e1) = int a s superstate

  in 
    (ClassDef e1, storeClass (n, ClassDef e1) e)

-- Class instantiation
int a (New classname) e =

  case searchClass classname e of

    ClassDef classState ->

      let 
        i = countInstances classname e
        objName = "@obj_" ++ classname ++ "_" ++ show i

        selfclassState = ("self", ObjReference objName) : classState
        obj = Obj selfclassState
        newState = wr (objName, obj) e

        in (ObjReference objName, newState)

    _ -> (Erro, e)

-- object attribute access
int a (GetField t x) e =

  let 
    (v1, e1) = int a t e

    objVal = getObjectState v1 e1

  in 
    case (v1, objVal) of
       
       (ObjReference ref, Obj o) ->
         case search x o of

           Fun f ->
             let f' arg mem = f arg ((("self", ObjReference ref) : a) ++ mem)
             in (Fun f', e1)

           other -> (other, e1)

       _ -> (Erro, e1)


-- object attribute mutation
int a (SetField t x t') e =

  case v1 of
    ObjReference ref ->
      case objVal of

        Obj objState ->
          let 
            (newVal, e2) = int a t' e1
            updatedObj = Obj (wr (x, newVal) objState)
            newState = wr (ref, updatedObj) e2

          in (newVal, newState)

        _ -> (Erro, e1)

    _ -> (Erro, e)

  where
    (v1, e1) = int a t e
    objVal = getObjectState v1 e1


-- InstanceOf function
int a (InstanceOf t x) e =

  let (v1, e1) = int a t e in
    case v1 of
      ObjReference o ->
        case extractClassName o of
          Just i ->
            if i == x
              then (Boole True, e1)
              else (Boole False, e1)
          _ -> (Erro, e1)
      _ -> (Erro, e1)

-- if statement
int a (If cond t1 t2) e =
  let
    (vc, ec) = int a cond e
    (v1, e1) = int a t1 ec
    (v2, e2) = int a t2 ec
    in
      case vc of
        Boole True -> (v1, e1)
        Boole False -> (v2, e2)
        _ -> (Erro, ec)

-- Eq operator 
int a (Eq t1 t2) e =
  let
    (v1, e1) = int a t1 e
    (v2, e2) = int a t2 e1
    in
      if v1 == v2
        then (Boole True, e2)
        else (Boole False, e2)

-- not operator 
int a (Not t) e =
  let (v1, e1) = int a t e in
    case v1 of
      Boole b -> (Boole (not b), e1)
      _ -> (Erro, e)

-- while statement
int a (While cond t) e =
  let
    (v1, e1) = int a cond e
    (v2, e2) = int a t e1
    in
      case v1 of
        Boole True -> int a (While cond t) e2
        Boole False -> (v1, e1)
        _ -> (Erro, e)

int a (For init cond inc t) e =
  let 
    (_, e1) = int a init e
    in int a (While cond (Seq t inc)) e1

int a (Nop) e = (Boole True, e)



extractClassName :: Id -> Maybe Id
extractClassName s =
  case drop (length "@obj_") s of
    rest@(_:_) -> Just (takeWhile (/= '_') rest)
    _ -> Nothing


searchClass :: Eq Id => Id -> Estado -> Valor
searchClass nome = search ("@classe_" ++ nome)

storeClass :: Eq Id => (Id, t) -> [(Id, t)] -> [(Id, t)]
storeClass (i, v) = wr ("@classe_" ++ i, v)


countInstances :: Id -> Estado -> Int
countInstances classname estado = length (filter matchObj estado)
  where
    matchObj (id, Obj _) = ("@obj_" ++ classname ++ "_") `prefixOf` id
    matchObj _ = False

    prefixOf :: String -> String -> Bool
    prefixOf prefix str = take (length prefix) str == prefix


getObjectState :: Valor -> Estado -> Valor
getObjectState (ObjReference ref) e =
  case search ref e of
    Obj objState -> Obj objState
    _ -> Erro
getObjectState _ _ = Erro


search :: Eq Id => Id -> Estado -> Valor
search _ [] = Erro
search i ((j,v):l) = if i == j then v else search i l




somaVal :: Valor -> Valor -> Valor

somaVal (Num x) (Num y) = Num (x+y)
somaVal _ _ = Erro

app :: Valor -> Valor -> Estado -> (Valor, Estado)
app (Fun f) v e = f v e
app _ _ e = (Erro, e)

wr :: Eq a => (a, t) -> [(a, t)] -> [(a, t)]
wr (i,v) [] = [(i,v)]
wr (i,v) ((j,u):l) = if (i == j) then (j,v):l else (j,u) : (wr (i,v) l)


-- Chamando o interpretador com o ambiente e a memória vazios.

at :: Termo -> (Valor, [(Id, Valor)])
at t = int [] t []

-- Se soma não fosse um termo específico da linguagem:
-- at t = int [("+",Fun (\x -> \e -> (Fun (\y -> \e2 -> (somaVal x y,e2),e)))] t []

instance Eq Valor where
  (Num x) == (Num y) = x == y
  (Boole b1) == (Boole b2) = b1 == b2
  (Obj e1) == (Obj e2) = e1 == e2
  (ObjReference id1) == (ObjReference id2) = id1 == id2
  (ClassDef e1) == (ClassDef e2) = e1 == e2
  (Erro) == (Erro) = True
  (Fun _) == (Fun _) = False  -- functions can’t be compared for equality
  _ == _ = False



instance Show Valor where
   show (Num x) = show x
   show Erro = "Erro"
   show (Fun f) = "funcao"
   show (ClassDef c) = show c
   show (Obj o) = show o
   show (ObjReference ref) = "ref"
   show (Boole b) = show b
