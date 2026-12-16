Named Default Instances
==============================

.. author:: Viktor WW
.. date-accepted:: 
.. ticket-url:: 
.. implemented:: 
.. highlight:: haskell
.. header:: This proposal is `discussed at this pull request <https://github.com/ghc-proposals/ghc-proposals/pull/789>`_.
.. sectnum::
.. contents::


This proposal allows declaring named default instances,
which could be used in deriving and instances.

Motivation
------------

Most Haskell projects prefer bodiless instances and the deriving mechanism.

But due to easy overlapping and limited overlapping resolution tools, most
Haskell libraries use very limited realizations of instances.

Additionally, the ``DefaultSignatures`` extension was added, which allows 
define default realizations.
But this extension also has limitations: just 1 realization per method.
Usually it is occupied by ``Generic`` or ``Data`` class realization.

This proposal suggests a more flexible tool - named default instances.
It allows writing as many variants of realization as possible,
as overlapping as possible, as undecidable as possible.

These named default instances could be used for deriving or in bodiless instances.

Named default instances are useful for 

- default multiple realizations for SuperClasses

- default multiple realizations for class methods

- alternative to newtype instances, which could be as flexible as possible

- partial alternative to library overlapping

- nested named default instances from other named default instances

Example:
::

    class Functor (f :: Type -> Type) where ...
    class Functor f => Applicative (f :: Type -> Type) where ...
    class Applicative m => Monad (m :: Type -> Type) where ...
    
    class Foldable (t :: Type -> Type) where ...
    class (Functor t, Foldable t) => Traversable (t :: Type -> Type) where ...

    -- a declaration, not a realization
    instance class FunctorTrav f = (Traversable f) => Functor f where
        fmap = fmapDefault
  
    -- a declaration, not a realization
    instance class Functor4mMonad f = (Monad f) => Functor f where
        fmap = liftM

    data Tree a = ...
    
    -- realization
    instance (Traversable Tree) => FunctorTrav Tree   -- we write EITHER this realization
    -- or
    instance (Monad Tree) => FunctorMonad Tree        -- OR we write this realization, but not both


Proposed Change Specification
------------------------------

Introduce a new extension ``NamedInstances``.

With this extension, we could define named default instances.

Syntax
~~~~~~~~

The syntax for is similar to class instance syntax

.. code:: none

    instance class <NewClassName> <params> = <context> => <ClassName> <params> where
        <method_i> = <erxr_i>
        ...
        <method_j> = <erxr_j>

Rules
~~~~~~

In the rules, we use the abbreviation NDI for Named Default Instance.

#. The Name of an NDI belongs to the ClassNames, and it is unique.

#. NDI is an **declaration** (like a typeclass), not a **realization** (like an instance)

#. Params in the NDI head should be substitutable into Params from the descended NDI/Class head.

#. NDI override method(s) from Class OR from another NDI from which it is descended

#. It is possible to write bodiless NDI, but with unclear benefits

#. Class instances and deriving could be descended from NDI

Grammar
~~~~~~~~

The formal grammar changes for instances are:

.. code:: abnf

    topdecl  ::= 'instance' [scontext '=>'] qtycls inst ['where' idecls]
               | 'instance' ['class' qtycls inst '=']                      ;-- new
                            [scontext '=>'] qtycls inst ['where' idecls]   ;-- new
               | ……

Examples
----------

SuperClasses deriving
~~~~~~~~~~~~~~~~~~~~~~~

For example, alternative to way to define ``(==)`` (it is not the most efficient way)
::

    class Eq a where ...
    
    class (Eq a) => Ord a where ...

    instance class EqOrd a = (Ord a) => Eq a where
        a == b = a <= b && a >= b

Alternative to DefaultSignatures
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``DefaultSignatures`` extension allows a default realization
::

    class Enum a where
        enum :: [a]
        default enum :: (Generic a, GEnum (Rep a)) => [a]
        enum = map to genum

This proposal suggest to write a lot of default realization, which could overlap without any negative effects.
::

    class Enum a where
        enum :: [a]
  
    instance class EnumGenum a = (Generic a, GEnum (Rep a)) => Enum a where
        enum = map to genum
  
Alternative to Librarian Overlapping
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Librarian functions:
::

    -- Lib0
    class C a b where ...
    
    -- Lib1
    instance class CL1 a = C a Bool where ...
    
    -- Lib2
    instance class CL2 b = C [Int] b where ...
    
    -- Lib3
    instance class CL3 a b = C a b where ...
    
    -- user
    instance {-# OVERLAPING  #-} CL1 a
    instance                     CL2 b
    instance {-# OVERLAPABLE #-} CL3 a b

Alternative to newtype instances
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~	

It is not forbidden to write named instances for alternative behavior
::

    instance class ApplicativeDual f  = Applicative f where ...

    instance class ApplicativeFirst f = Applicative f where ...

    instance class ApplicativeLast f  = Applicative f where ...

    instance class ApplicativeDown f  = Applicative f where ...


Effect and Interactions
-------------------------

This extension do not contradict ``DefaultSignatures`` extension.

This extension affects all ``Derive*`` extensions.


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


Unresolved Questions
----------------------

None.


Implementation Plan
--------------------

Unclear. The author cannot implement this proposal.


Acknowledgments
----------------

Thanks to proposal 734
`Deriving Superclasses 
<https://github.com/ghc-proposals/ghc-proposals/pull/734>`_

Thanks to proposal 593
`Hybrid class-instances and instance-classes
<https://github.com/ghc-proposals/ghc-proposals/pull/593>`_

Thanks to proposal 757
`Class Associated Instances
<https://github.com/ghc-proposals/ghc-proposals/pull/757>`_


Endorsements
-------------
