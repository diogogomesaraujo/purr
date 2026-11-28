open Common

module Type = struct
  type t = Var of id
         | List of t
         | Arr of t * t

  let (@->) t t' = Arr (t, t')

end

module Term = struct
  type const = Int of int
                | Float of float
                | Bool  of bool
                | List  of t list

  and op = Add
          | Sub
          | Div
          | Mul
          | And
          | Or
          | Gt
          | Gteq
          | Lt
          | Lteq
          | Eq
          | Neq
          | Cons

  and t = Var     of id
        | Const   of const
        | Lambda  of id list * t
        | TLambda of id list * Type.t
        | App     of t * t
        | If      of t * t * t
        | Let     of id * id list * t * t
        | TLet    of id * id list * Type.t * t * t
        | Fix     of t
        | Op      of op

  let (#@) t t' = App (t, t')

  let op o t t' = (Op o) #@ t #@ t'

  let (#+)  = op Add
  let (#-)  = op Sub
  let (#*)  = op Mul
  let (#/)  = op Div
  let (#&&) = op And
  let (#||) = op Or
  let (#<)  = op Lt
  let (#<=) = op Lteq
  let (#>)  = op Gt
  let (#>=) = op Gteq
  let (#==) = op Eq
  let (#!=) = op Neq
  let (#::) = op Cons

end
