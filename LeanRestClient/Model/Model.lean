inductive Method where
  | get
  | post
  | put
  | patch
  | delete
  deriving Repr

structure Request where
  method : Method
  url : String
  headers : List (String × String)
  body : Option String
  deriving Repr
