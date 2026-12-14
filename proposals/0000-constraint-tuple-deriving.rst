Constraint Tuple Deriving
===========================

.. author:: Grigorii Gerasev, Viktor WW
.. date-accepted:: 
.. ticket-url:: 
.. implemented:: 
.. highlight:: haskell
.. header:: This proposal is `discussed at this pull request <https://github.com/ghc-proposals/ghc-proposals/pull/787>`_.
.. sectnum::
.. contents::

This proposal allows a constraint tuple in the deriving instance head.
It also allows using tuples with uncurried constraints 
in the data/newtype deriving clauses.

Motivation
------------

Most Haskell projects do a lot of ``stock`` and ``anyclass`` 
deriving for the same list of common classes. 
This involves a lot of code duplication. 

We wish to group some of the constraints in tuples and use them
directly in the data/newtype deriving clause and 
by standalone deriving instances.
::
   
    data SomeData
         deriving instance ((Show, Read), (Eq, Ord))

Or the same with ``StandaloneDeriving`` extension
::
   
    data SomeData
   
    deriving instance ((Show SomeData, Read SomeData), (Eq SomeData, Ord SomeData))


Proposed Change Specification
------------------------------

Introduce a new extension ``ConstraintTupleDeriving`` .

With this extension, we could explicitly write:

- Constraint Tuple (including nested ones) 
  in the deriving instance head 
  for ``StandaloneDeriving`` extension

- Tuples with Uncurried Constraints (including nested ones) 
  in the data/newtype deriving

With this extension, we add Desugaring rules.

#. Deriving Instance for ``StandaloneDeriving`` extension
   A constraint tuple in the head is desugared to
   multiple Instances (one for each constraint) with that one constraint.
   ::
   
       data SomeData
   
       deriving instance context => (Show SomeData, Read SomeData, Eq SomeData)
   
       -- desugaring
       ---
       deriving instance context => Show SomeData

       deriving instance context => Read SomeData

       deriving instance context => Eq SomeData

#. Data Deriving Clause (together with ``DerivingStrategies`` or not) 
   with tuples with Uncurried Constraints are desugared 
   to multiple Instances (one for each constraint) 
   with that one constraint.
   ::
   
       data SomeData deriving (Eq, (Show, Read))
   
       -- desugaring to
       ---
       deriving instance Eq SomeData
       deriving instance (Show SomeData, Read SomeData)
   
       -- desugaring again to
       ---
       deriving instance Eq SomeData
       deriving instance Show SomeData
       deriving instance Read SomeData

#. Newtype Deriving for ``GeneralisedNewtypeDeriving`` extension
   with tuples with Uncurried Constraints 
   are desugared to multiple Instances (one for each constraint) 
   with that one constraint.
   ::
   
       newtype AnotherData = MkAnotherData SomeData 
               deriving (Eq, (Show, Read))
   
       -- desugaring to
       ---
       deriving instance Eq AnotherData
       deriving instance (Show AnotherData, Read AnotherData)
   
       -- desugaring again to
       ---
       deriving instance Eq AnotherData
       deriving instance Show AnotherData
       deriving instance Read AnotherData
   
Syntax
~~~~~~~~~~~~

The formal grammar changes for deriving are:

.. code:: abnf

    deriving  ::= 'deriving' '(' dcnstrany {',' dcnstrany} ')'     ;-- upd

    dcnstrany ::= qtycls | dconstrs                   ;-- new

    dconstrs  ::= '(' dcnstrany {',' dcnstrany} ')'   ;-- new


The formal grammar changes for deriving instances (for ``StandaloneDeriving`` extension) are:

.. code:: abnf

    topdecl ::= 'type' simpletype '=' type
              | 'deriving' 'instance' [scontext '=>'] qcnstrany    ;-- upd
              | ……

    qcnstrany ::= qcnstr | qconstrs                   ;-- new

    qconstrs ::= '(' qcnstrany {',' qcnstrany} ')'    ;-- new

    qcnstr ::= qtycls inst                            ;-- upd


Examples
---------

Examples with ``StandaloneDeriving`` derived instances	
::

    data MyData = MkMyData

    -- with Stanalone Deriving
    deriving instance ... => (ToJSON MyData, FromJSON MyData)

    -- desugaring
    deriving instance ... => ToJSON MyData
    deriving instance ... => FromJSON MyData

Same examples with common deriving usecase
::

    data MyData = MkMyData 
         -- This is OK to have tuples with this proposal
         deriving (Eq, Ord, (ToJSON, FromJSON))

    -- desugaring as (with Stanalone Deriving)
    deriving instance Eq MyData
    deriving instance Ord MyData
    deriving instance (ToJSON MyData, FromJSON MyData)


Effect and Interactions
-------------------------

This extension directly affects ``StandaloneDeriving``, 
allowing a constraint tuple in the head of deriving instances.

This extension directly affects ``GeneralisedNewtypeDeriving``
and ``DerivingStrategies``, allowing tuples with 
uncurried constraints in the deriving clause.

This extension has **maximum effect** when it is used together 
with ``ConstraintSynonymInInstances`` extension.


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
---------------

Thanks to all contributors to original proposal 597 
`Allow constraint tuples and synonyms in typeclass instance head 
<https://github.com/ghc-proposals/ghc-proposals/pull/597>`_


Endorsements
-------------
