Traditional Syntax GADTs
=========================

.. author:: Viktor WW
.. date-accepted:: 
.. ticket-url:: 
.. implemented:: 
.. highlight:: haskell
.. header:: This proposal is `discussed at this pull request <https://github.com/ghc-proposals/ghc-proposals/pull/784>`_.
.. sectnum::
.. contents::

We propose allowing traditional-like syntax for declaring GADTs in ``GADTs`` extension.

Motivation
----------

For a long time, GADT syntax (syntax through signatures) was the only way to declare GADTs in GHC.

The GADT syntax was introduced to GHC (not to Haskell itself) 
as "another syntax" to traditional syntax!
Neither the Haskell98 nor Haskell2010 language standard specification supports 
GADT syntax (syntax through signatures)!
New syntax was designed because "with traditional syntax it is not possible to express GADT"!

The result type annotations were added to Haskell itself with Proposal 228.

Traditional syntax for data declaration is still widely used.
And it would be fair to support traditional-like syntax.
It is possible to declare any data with a traditional-like syntax, except GADTs.

And now it becomes possible to express GADTs using traditional-like syntax 
in a convenient, intuitive, understandable way with result type annotations.

This step closes the last gap between traditional / GADT syntax for data declaration!
And this makes traditional syntax for data declarations fully isomorphic to GADT Syntax!

So, in summary, "That's one small change for GADTs, one giant leap for unification 
traditional-like syntax and syntax through signatures for data declarations!" [modified citation]

GADTs are different from ordinary ADTs in one way -
GADTs have specialized result types at least for one or more data constructors, 
while ordinary ADTs have one common most generalized result type for each data constructor.

This proposal suggests changes in data declarations with traditional syntax and the ``GADTs`` extension.
It allows adding result type annotations after Data fields (or Record fields) in the LHS part of the declaration.
It also allows writing result type annotations with more specialized result types, specifying type variables.
And this "converts" an ADT to a GADT!

So, with this proposal, we allow explicitly writing return type annotations 
(and make return types more specialized)
to any data constructor after data or record fields after the ``::`` signature separator
in traditional-like syntax for data declarations.
::
    -- we ignore here ``<forallsj> <contextj>`` before each Data Constructor
    data DataType <params>
       = DataConstr1 <args> :: r1 -- r1 is a result type
       | DataConstr2 <args> :: r2
         ...
       | DataConstrN <args> :: rN

For example :
::

    data MyMaybe a
       = Nothing
       | JustInt  Int  :: MyMaybe Int
       | JustBool Bool :: MyMaybe Bool
       | JustChar Char :: MyMaybe Char
       | Just a

Is just the same as with GADT Syntax(syntax through signatures):
::

    data MyMaybe a where
         Nothing  :: MyMaybe a
         JustInt  :: Int -> MyMaybe Int
         JustBool :: Bool -> MyMaybe Bool
         JustChar :: Char -> MyMaybe Char
         Just     :: a -> MyMaybe a

Additionally, traditional-like syntax becomes handy when less then half of 
data constructors have specialized return types.
::

    data MyData a 
          = Constr1 a
          | Constr2 a a
          | Constr3 (MyData a)
          | ...
          | ConstrN Int :: MyData Int


Proposed Change Specification
-----------------------------

This proposal suggests changing the ``GADTs`` extension and does not introduce a new extension.

With this change, we could explicitly write a more specialized return type 
to any data constructor with data fields (or record fields) after the ``::`` signature separator
in traditional syntax for ``data`` / ``type data`` / ``data instance`` 
GADTs declarations.

Result type annotations allow writing more specialized result types 
than a most generalized one. That "converts" an ADT into a GADT.

Syntax
~~~~~~~~~~~~

The formal grammar changes for traditional Syntax GADTs:

.. code:: abnf

    topdecl ::= ……
              | 'data' [ context '=> ] simpletype [ '=' constrs | 'where' datasigs ] [ deriving ]
              | ……

    constrs ::= constrDecl1 { '|' constrDeclN } 

    constrDecl ::= [ foralls ] [ context '=>' ] constr [ '::' atype ]      ;-- upd


Sure, the traditional-like syntax "viewer of data declarations" for ``:info`` and error messaging 
is also required to be updated to show the result type annotation if it is needed 
(when the result type differs from that declared in LHS).

Examples
--------

GADT example with traditional syntax:
::

    data Expr a
       =  LitInt Int   :: Expr Int
       | LitBool Bool  :: Expr Bool
       | Add (Expr Int)  (Expr Int)  :: Expr Int
       | If  (Expr Bool) (Expr a) (Expr a)

    eval :: Expr a -> a
    eval (LitInt n)  = n
    eval (LitBool b) = b
    eval (Add x y)   = eval x + eval y
    eval (If c t e)  = if eval c then eval t else eval e

which it could be written with GADT syntax:
::

    data Expr a where 
         LitInt  :: Int -> Expr Int
         LitBool :: Bool -> Expr Bool
         Add     :: Expr Int -> Expr Int -> Expr Int
         If      :: Expr Bool -> Expr a -> Expr a -> Expr a

Records could be used for declaration too:
::
    data Expr a
        = LitInt  { intVal  :: Int }  :: Expr Int
        | LitBool { boolVal :: Bool } :: Expr Bool
        | Pair    { fstExpr :: Expr a, sndExpr :: Expr b } :: Expr (a, b)

which is equivalent in GADT syntax:
::
    data Expr a where
        LitInt  :: { intVal  :: Int } -> Expr Int
        LitBool :: { boolVal :: Bool } -> Expr Bool
        Pair    :: { fstExpr :: Expr a, sndExpr :: Expr b } -> Expr (a, b)
	
	
There is a minimal difference between syntaxes sometimes
::

    data U a = MkU :: U ()
	
    data F x y = MkF y :: F (Maybe z) y
	
    data IndexKind i =
         ByName   :: IndexKind String
       | ByNumber :: IndexKind Int

An example with ``data instance`` :
::

    data family G a b
	
    data instance G [a] b =
          G1 c  :: G [Int] b
        | G2    :: G [a] Bool


Several examples with Constraints and existential:
::

  data TE a = 
       forall b. MkTE b (b -> a)
     | forall b. MkTEInt b (b -> Int) :: TE Int

  data MyGADT a =
       MyGADT1 Int      :: MyGADT Int
     | Eq a => MyGADT2 a

Effect and Interactions
-----------------------

Extension implies ``TypeFamilies``, ``TypeData`` extensions.


Costs and Drawbacks
-------------------

We expect the implementation and maintenance costs of separator change has low difficulty.


Backward Compatibility
----------------------

No breakage, as the new syntax is only enabled with the extension.


Alternatives
------------

The primary alternative is "status quo".

It is not necessary to change ``GADTs`` extension.
It could be included into a new extension ``TraditionalSyntaxGADTs``.

Unresolved Questions
--------------------

None.


Implementation Plan
-------------------

Unclear. The author cannot implement this proposal.


Acknowledgments
---------------


Endorsements
-------------
