Constraint Synonyms in Instance Head
=========================================

.. author:: Grigorii Gerasev, Viktor WW
.. date-accepted:: 
.. ticket-url:: 
.. implemented:: 
.. highlight:: haskell
.. header:: This proposal is `discussed at this pull request <https://github.com/ghc-proposals/ghc-proposals/pull/788>`_.
.. sectnum::
.. contents::

This proposal allows constraint synonyms 
in the deriving instance head and class instance head.
It also allows using uncurried constraint synonyms
in the data/newtype deriving clauses.

Motivation
------------

Most Haskell projects do a lot of ``stock`` and ``anyclass`` 
deriving for the same list of common classes. 
This involves a lot of code duplication. 
Such a use case would be naturally covered by defining 
type synonym for a tuple of such reused classes. 
The examples section has a code sample showing how this could look.

GHC does not support constraint synonyms for instance head 
neither for typeclass instance nor for deriving instance. 
This behavior is inconsistent and may be unexpected for users, 
because both of these constructs are supported in the context 
of an instance, but not in the head of an instance.

For example, in an instance looking like ``instance Context MyData => Head MyData`` , 
``Context`` can be a synonym for a tuple of constraints, while ``Head`` cannot.

Another use case is typeclasses, which are semantically 
same as composition of multiple classes. 
They too could be replaced by constraint synonym instances. 


Proposed Change Specification
------------------------------

Introduce a new extension ``ConstraintSynonymInstances``.

The proposal requires a new declaration to be allowed 
in the head of class instances and deriving instances: constraint synonyms.

The case of constraint synonyms in instance heads worked at some point in time, 
but was disabled due to wrong user-facing error messages in some cases. 
The reasoning for that is covered in Note "Instances and constraint synonyms" 
and `issue 13267 instance head <https://gitlab.haskell.org/ghc/ghc/-/issues/13267>`_ .

New semantics can be described by two purely syntactic rewrites, 
translating all new constructions away from instance declarations:

#. Apply all constraint synonyms in class or deriving instance declaration. 

#. Do this recursively until no constraint synonym remains.

This should work the same for any instances:

- User-defined class instances
- Standalone derived instances
- Non-standalone deriving with uncurried parameter

Thus, the proposal does not introduce any changes to instance semantics, 
only the allowed syntax and error messages would be improved.


Examples
---------

Example with simple constraint synonyms:
::

    type Ring = Num
    
    newtype MyInt = MkInt Int
    
    -- with this proposal
    instance Ring MyInt where
        (+) = ...

    -- same as
    instance Num MyInt where
        (+) = ...

Example with more complicated constraint synonyms:
::

    type ShowF a = Show (a -> Bool)

    -- with this proposal
    instance ShowF Int where
        show _ = "Fun"

    -- same as
    instance Show (Int -> Bool) where
        show _ = "Fun"

Example with constraint tuple synonyms:
::

    type ShowRead a = (Show a, Read a)

    newtype MyInt = MkInt Int
    
    -- with this proposal
    instance ShowRead MyInt where
        show = ...
        read = ...

    -- same as (with Constraint Tuple In Instances)
    instance (Show MyInt, Read MyInt) where
        show = ...
        read = ...

Example with nested synonyms
::

    type Num x = (Arithm x, Abs x)
    type Arithm x = (Add x, Sub x, Mult x)

    data MyData

    instance Num MyData where
        (+) = ...
        (-) = ...
        (*) = ...
        abs = ...

    -- same as (with Constraint Tuple In Instances)
    instance Arithm MyData | (Abs MyData) where ...
    instance Abs MyData    | (Arithm MyData) where ...

    -- same as
    instance (Add MyData, Sub MyData, Mult MyData) | (Abs MyData) where ...
    instance Abs MyData | (Add MyData, Sub MyData, Mult MyData) where ...

    -- same as
    instance Add MyData  | (Abs MyData, Sub MyData, Mult MyData) where ...
    instance Sub MyData  | (Abs MyData, Add MyData, Mult MyData) where ...
    instance Mult MyData | (Abs MyData, Add MyData, Sub  MyData) where ...
    instance Abs MyData  | (Add MyData, Sub MyData, Mult MyData) where ...

Common derived instances use case
::

    type ToFromJSON x = (ToJSON x, FromJSON x)

    -- with this proposal
    data MyData = MkMyData deriving ToFromJSON

    --  also with this proposal
    -- same as (with Standalone Deriving)
    deriving instance ... => ToFromJSON MyData

    -- same as (with Standalone Deriving and Constraint Tuple Deriving)
    deriving instance ... => (ToJSON MyData, FromJSON MyData)


Non-standalone instances do not have explicit params; 
therefore, rewriting their implementation may be slightly different. 
However, they have just the same semantics as standalone instances with holes, 
covered by examples before, and could therefore be handled the same.

Effect and Interactions
-------------------------

We already have the ``TypeSynonymInstances`` extension, 
but it does not cover the constraint synonym case. 

It may be that some linters depend on current syntactic restrictions, 
the authors, however, are not aware of any specific cases.

This extension has **maximum effect** when it is used together 
with the ``ConstraintTupleInstances`` and ``ConstraintTupleDeriving`` extensions.

Costs and Drawbacks
---------------------

The primary concern is that rewriting implementations may make errors less clear. 
The authors propose to mitigate this by adding context to errors 
in cases where this might happen. 
The same is already done for instances resolving today.


Backward Compatibility
-------------------------

No breakage. Part of this even used to work in the past.

Alternatives
-------------

The primary alternative is the "status quo".

Unresolved Questions
----------------------

The only question is which implementation approach to use.

The authors do not believe the question of implementation to be blocking, 
because all implementation paths lead to the same semantics. 
A potential difference in implementation paths could lead 
to slightly sub-optimal error messages. 
Also, implementation paths are similar and may be switched later.


Implementation Plan
--------------------

Unclear. The author cannot implement this proposal.

Acknowledgments
---------------

There is already existing SA question, asking about GHC proposal 
with similar scope and use case (was provided by @yaitskov).

Thanks to all contributors to original proposal 597 
`Allow constraint tuples and synonyms in typeclass instance head 
<https://github.com/ghc-proposals/ghc-proposals/pull/597>`_


Endorsements
-------------
