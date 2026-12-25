Multi-Headed Instances
==============================

.. author:: Viktor WW
.. date-accepted:: 
.. ticket-url:: 
.. implemented:: 
.. highlight:: haskell
.. header:: This proposal is `discussed at this pull request <https://github.com/ghc-proposals/ghc-proposals/pull/786>`_.
.. sectnum::
.. contents::


This proposal allows using a constraint tuple in the class instance head.
It also allows using constraint dependencies in the class instances.

Motivation
------------

Most Haskell projects often have rewritten/changed classes.
But refactoring classes requires fully rewriting and splitting instances.

This proposal suggests changing just the head of such instances.
Most of the time, class method composition is better than their integration.
::

    class Show a where
        show :: a -> String

    class Read a where
        read :: a -> String

    instance (Show SomeData, Read SomeData) where
        show = ...
        read = ...

Sometimes, if ``LiberalConstraintSynonyms`` is used, then
you don't need to rewrite instances at all!
::

    type ShowRead a = (Show a, Read a)

    -- with LiberalConstraintSynonyms extension
    instance ShowRead SomeData where
        show = ...
        read = ...

*Note: similar feature is already partly implemented on MicroHS*
`Instance declarations for Set of Classes 
<https://github.com/augustss/MicroHs/pull/519>`_
*and it is a part of* ``MultiClassInstances`` *extension now.*


Proposed Change Specification
------------------------------

Introduce a new extension ``MultiHeadedInstances``.

With this extension, we could explicitly write:

- Constraint Tuple in the class instance head (including nested ones)

- Constraint Tuple Dependency after the ``if`` separator, after the class instance head


With this extension, we add:

- Desugaring rules for instances with a constraint Tuple in the head

- Checking rules for instances with constraint dependency


Desugaring rules
~~~~~~~~~~~~~~~~~~~~

Desugaring rules for instances with a constraint Tuple in the head:

#. An instance with a constraint tuple in the head is desugared to
   multiple Instances (one for each constraint) with that one constraint
   and with constraint dependency - constraint tuple without that one constraint.
   ::
   
       instance (Show SomeData, Read SomeData, Eq SomeData) where
          (==) = ...
          show = ...
          read = ...

       -- desugaring
       ---
       instance Show SomeData | (Read SomeData, Eq SomeData) where
          (==) = ...
          show = ...
          read = ...

       instance Read SomeData | (Show SomeData, Eq SomeData) where
          (==) = ...
          show = ...
          read = ...

       instance Eq SomeData   | (Show SomeData, Read SomeData) where
          (==) = ...
          show = ...
          read = ...

#. If an instance with a constraint tuple in the head already has a constraint dependency,
   then both tuples become united in a constraint dependency during desugaring.
   ::
   
       instance (Show SomeData, Read SomeData) | (Eq SomeData, Ord SomeData) where
          (==) = ...
          (<=) = ...
          show = ...
          read = ...

       -- desugaring
       ---
       instance Show SomeData | (Eq SomeData, Ord SomeData, Read SomeData) where
          (==) = ...
          (<=) = ...
          show = ...
          read = ...

       instance Read SomeData | (Eq SomeData, Ord SomeData, Show SomeData) where
          (==) = ...
          (<=) = ...
          show = ...
          read = ...

#. If an instance with a constraint tuple in the head has a context,
   then this context is repeated during desugaring.
   ::
   
       instance (C1 SomeData, C2 SomeData) => (Show SomeData, Read SomeData) where
          show = ...
          read = ...

       -- desugaring
       ---
       instance (C1 SomeData, C2 SomeData) => Show SomeData | (Read SomeData) where
          show = ...
          read = ...

       instance (C1 SomeData, C2 SomeData) => Read SomeData | (Show SomeData) where
          show = ...
          read = ...

#. After desugaring, there are no instances with a constraint tuple in the head,
   but there could be instances with constraint dependency.


Checking rules
~~~~~~~~~~~~~~~~~~~~

**Checking rules** for instances with constraint dependency:

#. If there is the same constraint name in the head as in any of the dependencies
   OR there is the same constraint name in the dependency, then this causes an error.
   ::

       -- ERROR: same constraint name in both head & dependency   
       instance Eq SomeData | (Eq [SomeData]) where ...

       -- ERROR: same constraint name in dependency 
       instance Eq SomeData | (Ord SomeData, Ord [SomeData]) where ...

       -- OK 
       instance Eq SomeData | (Ord AnotherData) where ...

#. If the method name (qualified enough) or associated type/data does not belong 
   to any class - neither for the headed one, nor for each from dependency, 
   then this causes an error.
   ::

       -- ERROR: method not found
       instance Eq SomeData | (Ord SomeData) where
           show = ...

       -- ERROR: wrong qualified method name
       instance ME.Eq SomeData | (MO.Ord SomeData) where ...
           (==) = ...
           (<=) = ...

       -- OK 
       instance ME.Eq SomeData | (MO.Ord SomeData) where ...
           ME.(==) = ...
           MO.(<=) = ...

#. If the method name (qualified enough) or associated type/data 
   belongs to the headed class and there exists the same qualified method name 
   for any class from the dependency, then this causes an error.
   ::

       -- ERROR: same method name
       instance Eq SomeData | (MyEq SomeData) where ...
           (==) = ...
           
       -- OK
       instance ME1.Eq SomeData | (ME2.MyEq SomeData) where ...
           ME1.(==) = ...
           ME2.(==) = ...

       -- OK
       instance Eq SomeData | (ME.MyEq SomeData) where ...
              (==) = ...
           ME.(==) = ...

#. If the method name (qualified enough) or associated type/data 
   does not belong to the headed class,
   but belongs to any class from the dependency, 
   then this method is marked as dead code and fully ignored.
   ::

       -- OK: the (<=) method is fully ignored
       instance Eq SomeData | (Ord SomeData) where ...
           (<=) = ...

#. Otherwise: if the method name (qualified enough) or associated type/data 
   belongs to the headed class and does not belong to any class from dependency, 
   then this method is checked as a method without a constraint dependency.
   ::

       -- OK: the (==) method is checked like there are no dependency
       instance Eq SomeData | (Ord SomeData) where ...
           (==) = ...

Syntax
~~~~~~~~~~~~

The formal grammar changes for instances are:

.. code:: abnf

    topdecl  ::= 'type' simpletype '=' type
               | 'instance' [scontext '=>'] cnstrany ['|' qconstrs] ['where' idecls]   ;-- upd
               | ……
   
    cnstrany ::= qcnstr | qconstrs                  ;-- new

    qconstrs ::= '(' cnstrany {',' cnstrany} ')'    ;-- new

    qcnstr   ::= qtycls inst                        ;-- upd


Examples
---------

Common instances use case
::

    class Add a where
        (+) :: a -> a -> a

    class Sub a where
        (-) :: a -> a -> a

    class Mult a where
        (*) :: a -> a -> a

    class FromInteger a where
        fromInteger :: Integer -> a

    data MyData = MkMyData

    -- with this proposal
    instance context => (Add MyData, Sub MyData, Mult MyData, FromInteger MyData) where
        (+) = ...
        (-) = ...
        (*) = ...
        fromInteger = ...


    -- same as (desugaring)
    instance context => Add MyData  | (Sub MyData, Mult MyData, FromInteger MyData) where
        (+) = ...
        (-) = ...
        (*) = ...
        fromInteger = ...

    instance context => Sub MyData  | (Add MyData, Mult MyData, FromInteger MyData) where
        (+) = ...
        (-) = ...
        (*) = ...
        fromInteger = ...

    instance context => Mult MyData | (Add MyData, Sub MyData, FromInteger MyData) where
        (+) = ...
        (-) = ...
        (*) = ...
        fromInteger = ...

    instance context => FromInteger MyData | (Add MyData, Sub MyData, Mult MyData) where
        (+) = ...
        (-) = ...
        (*) = ...
        fromInteger = ...

Example with a constraint tuple in instance Head and with constraint dependency.
::

    -- same as
    instance (Add MyData, Sub MyData, Mult MyData) | (Abs MyData, Negate MyData) where ...

    -- same as
    instance Add  MyData | (Abs MyData, Negate MyData, Sub MyData, Mult MyData) where ...
    instance Sub  MyData | (Abs MyData, Negate MyData, Add MyData, Mult MyData) where ...
    instance Mult MyData | (Abs MyData, Negate MyData, Add MyData, Sub  MyData) where ...


Effect and Interactions
-------------------------

This extension indirectly affects ``TypeFamilies`` , 
allowing checking occurence of associated type/data.

This extension has **maximum effect** when it is used together 
with the ``LiberalConstraintSynonyms`` extension.


Costs and Drawbacks
---------------------

We expect the implementation and maintenance costs 
has average difficulty.


Backward Compatibility
-------------------------

No breakage.


Alternatives
-------------

The primary alternative is the "status quo".

Alternative separator
~~~~~~~~~~~~~~~~~~~~~~

We could use the word ``if`` instead of a separator ``|``

We prefer ``|-`` separator instead form ``|`` 
(which "should" be reused for instance guards, like in closed proposal 56
`Instance apartness guards
<https://github.com/ghc-proposals/ghc-proposals/pull/56>`_
).

The ``|-`` separator for classes is discussed in the proposal 767 
`Improved syntax for Pattern Synonyms Signatures
<https://github.com/ghc-proposals/ghc-proposals/pull/767>`_ .
And if the proposal would be accepted, then it is better to reuse the separator here.

We could also use other separator, like ``||-``, ``?``, ...
We could also use other keyword, like ``hiding``, ``if`` , ...

Unresolved Questions
----------------------

None.


Implementation Plan
--------------------

Unclear. The author cannot implement this proposal.


Acknowledgments
---------------

Thanks to all contributors to original proposal 597 
`Allow constraint tuples and synonyms in typeclass instance head 
<https://github.com/ghc-proposals/ghc-proposals/pull/597>`_

Thanks to MicroHs extension `Instance declarations for Set of Classes 
<https://github.com/augustss/MicroHs/pull/519>`_


Endorsements
-------------
