New syntax for Visible ForAll
=============================

.. author:: Viktor WW
.. date-accepted::
.. ticket-url:: 
.. implemented::
.. highlight:: haskell
.. header:: This proposal is `discussed at this pull request <https://github.com/ghc-proposals/ghc-proposals/pull/729>`_.
.. sectnum::
.. contents::


This proposal introduces a syntax for visible forall type variables.

Motivation
----------

The Visible ForAll awesome feature was added to GHC as an extension with ... an initial pre-proposal syntax.

In first glance this syntax looks genius.
If and only if there is just one type variable and it is first argument,
then ``forall`` looks fine.
But, further it goes, it starts look less appealing.
   
#. Visible ``Forall`` arguments start shift right and it is much harder to count type variables.
   ::

      foo  :: forall a -> a -> forall b -> b -> forall c -> (a, b, c)

#. More Visible ``Forall`` arguments makes signature more and more verbose and longer.

#. The main feature, the arrow ``->`` is not necessary means amount of visible arguments,
   because the syntax allows writing several type arguments in one visible ``forall``.
   ::
   
      foo' :: forall a b c -> a -> b -> (a, b, c)
	  
#. However, that syntax becomes look unappealing when visible ``forall`` is written
   together with Constraints.
   It looks like Constraints are attached to next argument or even to return type!
   ::

      bar :: forall a -> C a => a -> a
	  
      baz :: forall a -> (C a, D a) => Int

#. Furthermore, parentheses with ``forall`` and Constraints make syntax even worse.
   It looks like Constraints are independent from ``forall``!
   ::

      bar' :: forall a -> ((C a) => a -> a)
	  
      baz' :: forall a -> ((C a, D a) => Int)

#. Finally, having 2 different (but specialized) universal quantifiers to represent 
   just one "∀" quantifier the current syntax is a bad design.
   ::
   
      nee :: forall a. forall b -> a -> b -> Either a b


Since the ``RequiredTypeArguments`` extension is an Experimental extension and the syntax is not widespread yet, it is not too late to make some changes to the syntax. 
It is better to make this syntax more optimal **as soon as possible**, before it gets "locked in" and gives backwards-maintainability headaches.

This Proposal suggests adding a new syntax for visible type variables and deprecating the use of the old one.
::

  foo2  :: forall @a @b @c. (type a) -> a -> (type b) -> b -> (type c) -> c -> (a, b, c)
  
  nee'' :: forall a @b. (type b) -> a -> b -> Either a b


  bar'' :: forall @a. (type a |- C a) -> a -> a
  
  baz'' :: forall @a. (type a |- (C a, D a)) -> Int

  
  foo'' :: forall @a @b @c. (type (a, b, c)) -> a -> b -> c -> (a, b, c)


Proposed Change Specification
-----------------------------

#. New syntax instead of ``forall a ->`` we replace to ``forall @a. (type a) ->`` 
   in ``RequiredTypeArguments`` extension, where ``forall @a.`` is a binder 
   and ``(type a)`` is a binder delegation.

#. Make the word ``type`` as keyword in types in ``RequiredTypeArguments`` extension.

#. Make the type variable binder ``@a`` in ``forall`` out of order of the rest binders.

#. Visible ``forall @a.`` binders could be written implicit and could be inferred from delegations  ``(type a) ->``.

#. Visible ``forall @a.`` binders without delegations ``(type a) ->`` cause an error.

#. New syntax for Constraints with delegations  ``(type a |- constraints) ->`` in ``RequiredTypeArguments`` extension.

#. Make the separator ``|-`` as keyword in types in ``RequiredTypeArguments`` extension.

#. New syntax instead of ``foreach a.`` we replace to ``forall ~a.``.

#. New syntax instead of ``foreach a ->`` we replace to ``forall ~@a. (type a) ->``.

#. Make the syntax ``forall a ->`` Deprecated and lately it could be removed.

#. Make the syntax ``foreach a.`` Deprecated and lately it could be removed.

#. Make the syntax ``foreach a ->`` Deprecated and lately it could be removed.

We remain just one forall "∀" quantifier for all 3 roles: 

- as Invisible forall ``forall a.``
- as Visible forall ``forall @a. (type a) ->``
- as Invisible foreach ``forall ~a.``
- as Visible foreach ``forall ~@a. (type a) ->``

We make forall binders optionally implicit:
::

  id :: a -> a
  id x = x

  idt :: (type a) -> a -> a
  idt a x = x

We make grammar similar to both ``TypeAbstraction`` and ``ExplicitNamespaces``:
::

  id' :: forall a. a -> a
  id' @a x = x

  idt' :: forall @a. (type a) -> a -> a
  idt' (type a) x = x

  idt'' :: forall @a. (type a) -> a -> a
  idt'' a x = x

Binders for visible ``forall`` is out of order, but they are checked if binding is delegated:
::

  -- ERROR: type variable @b is bounded by forall, but is unused
  maa :: forall a @b. a -> a
  maa @a x = x
  
  -- visible binders do not affect the signature
  foo :: forall a b c @a' @b' @c'. a -> ...
  foo :: forall @a' @b' @c' a b c. a -> ...
  foo :: forall a @a' b @b' c @c'. a -> ...
  foo :: forall @a' a @b' b @c' c. a -> ...
  foo :: forall a b c @c' @b' @a'. a -> ...
  foo :: forall @c' @b' @a' a b c. a -> ...
  foo :: forall a @b' @c' @a' b c. a -> ...

Constraints are attached to delegations after type variable and before the ``->`` arrow.
::

  show' :: forall @a. (type a |- Show a) -> a -> String
  
  reread :: forall @a. (type a |- (Show a, Read a)) -> a -> a

In Stage 1 just 1  "naked" type variable are allowed in ``(type tyvar) ->`` arguments.
::

  foo2  :: forall @a @b @c. (type a) -> a -> (type b) -> b -> (type c) -> c -> (a, b, c)
  
In Stage 2 composed type, including several type variable are allowed in ``(type type) ->`` arguments.
Type variables are extracted and decomposed.
::

  foo3  :: forall @a @b @c. (type (a, b, c)) -> a -> b -> c -> (a, b, c)
  
  foo4  :: forall @a. (type (Maybe a)) -> a -> a
  
  foo5  :: forall @t @a. (type (t a)) -> a -> t a -> t a

Syntax
~~~~~~~~

The formal grammar changes for visible ``forall``:

.. code:: abnf

    foralls ::= 'forall' tvbndrs [ '::' ktype ] '.'      ;-- upd
              ;-- | 'forall' tvbndrs '->'                ;-- remove
              | <empty>

    tvbndrs ::= tvbndr1 { tv_bndr1 }

    tvbndr1 ::= [ '@' ] tyvar                            ;-- upd
              | [ '@' ] '(' tyvar '::' ktype ')'         ;-- upd
              | [ '@' ] '{' tyvar [ '::' ktype ] '}'     ;-- upd

The formal grammar changes for delegations of visible ``forall`` (stage 1):

.. code:: abnf

    atype ::= gtycon
            | ……
            | '(' 'type' tyvar [ '|-' context ] ')'      ;-- new


Examples
--------

Sure, we could write the signature with implicit ``forall`` :
::

  idt :: (type a) -> a -> a
  idt (type a) x = x

Examples with several tyvars:
::

  toTuple :: forall @a @b. (type (a, b)) -> a -> b -> (b, a) 
  
  baz :: forall a b @c @d. (Read a, Show b) => a -> b -> (type c |- Read c) -> c -> (type d |- Show d) -> d -> ((a, c), (b, d))

Examples with equalities:
::

   class Bits b where
     bitSize :: (type a |- a ~ b) -> Int 


   as :: forall a @b. a -> (type b |- a ~ b) -> b
   x `as` _ = x
   

   (===) :: a :~: b -> (type c |- b ~ c ) -> a :~: c
   (===) Refl _ = Refl
   
   beginProof :: (type a) -> a :~: a
   beginProof _ = Refl


Effect and Interactions
-----------------------

None is known, except the ``RequiredTypeArguments`` extension.


Costs and Drawbacks
-------------------

We expect the implementation and maintenance costs to be average difficulty.


Backward Compatibility
----------------------

This proposal is fully backward compatible.


Alternatives
------------

The main alternative is "status quo" - to remain as it is.


Unresolved Questions
--------------------

None at this time.


Implementation Plan
-------------------

It is unclear.

Endorsements
-------------

Acknowledgments
---------------
