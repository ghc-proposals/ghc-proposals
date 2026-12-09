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

We propose allowing traditional-like syntax for declaring GADTs.

Motivation
----------

For a long time, GADT syntax (syntax through signatures) was the only way to declare GADTs in GHC.
The GADT syntax was introduced to GHC (not to Haskell itself) 
as "another syntax" to traditional syntax!
Neither the Haskell98 nor Haskell2010 language standard specification supports 
GADT syntax (syntax through signatures)!
It was designed because "with traditional syntax it is not possible to express GADT"!
So, GHC forbids using traditional-like syntax for GADT declarations for unclear reasons.

But it is possible to express GADT using traditional-like syntax 
in a convenient, intuitive, understandable way.
Hopefully, traditional-like syntax can express GADTs!

And for a long time, in many cases, traditional syntax 
is very useful for data declarations.

This would also be fair to support traditional-like syntax.
This also makes traditional-like syntax more consistent and universal.
Because right now, with a traditional-like syntax, it is possible to declare
any data declaration, except GADTs.
This proposal suggests closing this gap: traditional-like syntax for data declaration
will have the same features as a GADT syntax (syntax through signatures) has!

So, with this proposal, we allow explicitly writing a return type
to any data constructor with fields after the ``::`` signature separator
in traditional syntax for data declarations for GADTs.

For example :
::

    data MyMaybe a =
         Nothing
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
data constructors are specialized.
::

    data MyData a = Constr1 a
                  | Constr2 a a
                  | Constr3 (MyData a)
                  | ...
                  | ConstrN Int :: MyData Int


Proposed Change Specification
-----------------------------

Introduce a new extension ``TraditionalSyntaxGADTs``.

With this extension, we could explicitly write a return type 
to any data constructor with fields after the ``::`` signature separator
in traditional syntax for ``data`` / ``type data`` / ``data instance`` 
GADTs declarations.

Syntax
~~~~~~~~~~~~

The formal grammar changes for traditional Syntax GADTs:

.. code:: abnf

    topdecl ::= 'type' simpletype '=' type
              | 'data' [ context '=> ] simpletype [ '=' constrs | 'where' datasigs ] [ deriving ]
              | ……

    constrs ::= constrDecl1 { '|' constrDeclN } 

    constrDecl ::= [ foralls ] [ context '=>' ] constr [ '::' atype ]      ;-- upd


Examples
--------

GADT example with traditional syntax:
::

    data Expr a = 
         LitInt Int    :: Expr Int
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

It is not necessary to add a new extension ``TraditionalSyntaxGADTs``, 
it could be included into ``GADTs`` extension.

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
