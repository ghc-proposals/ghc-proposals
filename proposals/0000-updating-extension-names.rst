Updating Extension Names
============================

.. author:: Viktor WW
.. date-accepted:: 
.. ticket-url:: 
.. implemented:: 
.. highlight:: haskell
.. header:: This proposal is `discussed at this pull request <https://github.com/ghc-proposals/ghc-proposals/pull/791>`_.
.. sectnum::
.. contents::

We suggest to update some Extension Names - add new, more meaningful ones,
and make the current ones synonyms.

Motivation
----------

The new 10th anniversary version of GHC becomes available.

So, it is the right time to update Extension Names!

GHC supports 136 extensions (which are described in 
`Overview of all language extensions
<https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/table.html>`__ )

6 additional extensions are already accepted, but not implemented yet:

- ``ExtraCommas``
- ``ImportShadowing``
- ``LazyFieldAnnotations``
- ``MeaningfulMainReturn``
- ``QualifiedStrings``
- ``StringInterpolation``

Hopefully, most extension names are meaningful! About 2/3 of all extension names.
If someone wakes me up at 3 AM and asks me what extension ``ApplicativeDo`` means,
I reply that it allows a ``do`` syntax for ``Applicative``, not for ``Monad``.

But some extension names are meaningless!
If someone awakes me up at 3 AM and asks me what the extension ``TypeAbstractions`` means,
I reply that it is "some abstraction" over type, so maybe this is about **Kinds**.
And what about ``TransformListComp``?

Confusingly, some extension names are duplicated!
What is the difference between ``DisambiguateRecordFields`` and ``DuplicateRecordFields``?

Even worse, some extension names have broken terminology, which pollutes all the documentation!
Types are not linear in the ``LinearTypes`` extension!
There are no logical guards in the ``PatternGuards`` extension!
There is no existential quantifier ``exists a.`` / ``∃a.`` in the ``ExistentialQuantification`` extension!
And it is not about synonyms of patterns in the ``PatternSynonyms`` extension.

Unfortunately, some related extensions look unrelated!
Is ``BangPatterns`` retated to ``Strict`` or not?
And what about ``ImplicitStagePersistence`` and ``ExplicitLevelImports``?

And vice versa, some unrelated extensions look related!
For example ``OverloadedRecordDot`` and ``OverloadedStrings`` and many otheres.

Most people just use mnemonics to remember all the names of extensions.
But it is too many of them nowdays to remember well every name.

The time comes to make all extension names meaningful! To avoid confusion 
for newcomers and make extensions navigation easier for skilled Haskellers.

Even though this proposal looks controversial at first glance, it is quite minimalistic.


Proposed Change Specification
-----------------------------

We introduce new extension names, which become synonyms to the current extension names.

Lightweight changes in GHC
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

In fresh implemented or not-yet-implemented extensions
old names are replaced with new ones without a synonym.

But what to do with stable long-supported names?

Not everyone knows, but ``GeneralizedNewtypeDeriving`` extension 
has not one, but two names:

- US-spelling with "Z" ``GeneralizedNewtypeDeriving`` since GHC 6.8.1.
- British-spelling with "S" ``GeneralisedNewtypeDeriving`` since GHC 8.6.1.

This is because the British variant is not an additional extension, but
it is **an alternate name** of US variant language extension.

Adding an alternate name means adding literally just 1 line of code in GHC.
It is a change of ``extensionAlternateNames`` function from ``compiler/GHC/Driver/Flags.hs``

This proposal suggests adding extension alternate names to current names for 
GHC 9.+ and 10.+ versions.

And for GHC 10.+ versions in Stage 2, old and new names will be swapped,
old names will become alternate names to new names.

User Guide Documentation Cleaning
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

User Guide Documentation should be cleaned from old names 
(and sometimes from old terminology).

And we should replace old extension names to new extension names in GHC documentaion.

The only place in the documentation where old names are used is 
in the description of such an extension as a synonym.

Table of current and new names
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Reasons why the name is changed and why a new specific name is chosen 
are described further.

The table of new and current extension names in alphabetical order:

.. _table:

===========================  ================================== ================
Current Extension name       New Extension name                 Reason number
===========================  ================================== ================
AllowAmbiguousTypes          AmbiguousTypes                     rn-1_
BangPatterns                 StrictPatterns                     rn-2 (*see* rn-35_)
DataKinds                    DataKindPromotion                  rn-3_
DefaultSignatures            DefaultedClassMethods              rn-4_
DisambiguateRecordFields     HomoTypedDuplicateRecFields        rn-5_
DuplicateRecordFields        HeteroTypedDuplicateRecFields      rn-6 (*see* rn-5_)
ExistentialQuantification    ExistentialForAll                  rn-7_
ExtendedDefaultRules         LiberalDefaultDecls                rn-8_
ExtendedLiterals             SuffixedLiterals                   rn-9_
FieldSelectors               RecordFieldSelectors               rn-10_
ForeignFunctionInterface     FFI                                rn-11_
FunctionalDependencies       ClassFunDependencies               rn-12_
GADTSyntax                   SignaturedDataDecls                rn-13_
ImplicitParams               ContextLiftedFunctions             rn-14_
ImplicitStagePersistence     ImplicitMixedLevelsPersistence     rn-15_
ImportShadowing              ImplicitShadowableImport           rn-16_
InstanceSigs                 InstanceMethodSignatures           rn-17_
KindSignatures               KindAnnotations                    rn-18_
LazyFieldAnnotations         ExplicitLazyDataFields             rn-19 (*see* rn-35_)
LinearTypes                  LinearConsumption                  rn-20_
MagicHash                    HashSuffixedNames                  rn-21_
MeaningfulMainReturn         ExitCodedMainReturn                rn-22_
NamedDefaults                ClassSpecializedDefaultDecls       rn-23_
NamedFieldPuns               RecordFieldsPuns                   rn-24_
NumDecimals                  RealLookingIntegers                rn-25_
OverloadedRecordDot          RecordDotSelect                    rn-26_
OverloadedRecordUpdate       RecordDotUpdate                    rn-27 (*see* rn-26_)
PatternGuards                CasePatterns                       rn-28_
PatternSynonyms              DataLikePatterns                   rn-29_
PolyKinds                    ImplicitPolyKinds                  rn-30_
RebindableSyntax             ImplicitUnPreludedOverloading      rn-31_
RequiredTypeArguments        RequiredTypeParameters             rn-32_
Safe                         SafeModuleGuarantee                rn-33_
StandaloneKindSignatures     ExplicitKindSignatures             rn-34_
Strict                       ImplicitStrictParameters           rn-35_
StrictData                   ImplicitStrictDataFields           rn-36 (*see* rn-35_)
TemplateHaskell              Templates                          rn-37_
TemplateHaskellQuotes        QuasiQuotedTemplates               rn-38 (*see* rn-37_)
TraditionalRecordSyntax      Records                            rn-39_
TransformListComp            SQLLikeListComp                    rn-40_
Trustworthy                  TrustedModuleGuarantee             rn-41 (*see* rn-33_)
TypeAbstractions             ExplicitTypeParemeters             rn-42_
TypeApplications             ExplicitTypeArguments              rn-43 (*see* rn-42_)
TypeData                     DataLikeKindDecls                  rn-44 (*see* rn-3_)
TypeSynonymInstances         InstanceUseTypeSynonyms            rn-45_
Unsafe                       UnsafeModuleGuarantee              rn-46 (*see* rn-33_)
===========================  ================================== ================

This is 46 new extension names. Which is about 32% of all names.


Reasons for renaming
~~~~~~~~~~~~~~~~~~~~~~

   .. _rn-1:

#. *Current name:* ``AllowAmbiguousTypes``

   Most extensions 
   have a description, which starts with "Allow ...",
   so the "allow" word is redundant here.
   
   So, **the new name** ``AmbiguousTypes`` **is chosen.**

   (go to table_)

#. see (rn-35_) for ``BangPatterns``

   .. _rn-3:
   
#. *Current names:* ``DataKinds`` and ``TypeData``

   Both ``DataKinds`` and ``TypeData`` have unclear meanings and
   they overlap a bit with each other.
   They also look unrelated by kinds.
   
   ``DataKinds`` is about promotion ``data`` to kinds.

   So, **the new name** ``DataKindPromotion`` **is chosen.**

   ``TypeData`` is about declaring kinds the same way as ``data``.

   So, **the new name** ``DataLikeKindDecls`` **is chosen.**

   (go to table_)

   .. _rn-4:

#. *Current name:* ``DefaultSignatures``

   It is not about signatures of ``default`` declarations.
   
   It is about the default realization of a class method, 
   with specific signatures, marked with the ``default`` keyword.

   So, **the new name** ``DefaultedClassMethods`` **is chosen.**

   .. _rn-5:

#. *Current names:* ``DisambiguateRecordFields`` and ``DuplicateRecordFields``

   Both ``DuplicateRecordFields`` and ``DisambiguateRecordFields`` 
   have tautological meanings, and they overlap a bit with each other.
   
   ``DuplicateRecordFields`` is about using duplicate record fields,
   which has different types.

   So, **the new name** ``HeteroTypedDuplicateRecFields`` **is chosen.**

   ``DisambiguateRecordFields`` is about limited use of duplicate record fields,
   which have the same types.

   So, **the new name** ``HomoTypedDuplicateRecFields`` **is chosen.**

   (go to table_)

#. see (rn-5_) for ``DuplicateRecordFields``

   .. _rn-7:

#. *Current name:* ``ExistentialQuantification``

   It is not about 
   existential quantifier ``exists a.`` / ``∃a.``.
   
   It is about universal quantifier ``forall a.`` / ``∀a.`` , 
   which is used in an existential role.

   So, **the new name** ``ExistentialForAll`` **is chosen.**

   .. _rn-8:

#. *Current name:* ``ExtendedDefaultRules`` 

   It has a relative name and unclear meaning. 
   Extended relative to what? And which Rules are mentioned here?
   
   The extension is about Default Declarations, 
   which has liberal limitations relative to H98 limitations.

   So, **the new name** ``LiberalDefaultDecls`` **is chosen.**

   .. _rn-9:

#. *Current name:* ``ExtendedLiterals`` 

   It has a relative name. 
   Extended relative to what?
   
   It is about Literals with suffixes, 
   which specify the type and a bit-size of the literals.

   So, **the new name** ``SuffixedLiterals`` **is chosen.**

   .. _rn-10:

#. *Current name:* ``FieldSelectors`` 

   It is a good name.
   But it looks unrelated to ``Record*`` extensions.

   So, **the new name** ``RecordFieldSelectors`` **is chosen.**

   (go to table_)

   .. _rn-11:
   
#. *Current name:* ``ForeignFunctionInterface`` 

   It is a good name.
   But similar extensions have the abbreviation "FFI"
   in their names: ``InterruptibleFFI``, ``UnliftedFFITypes``

   So, **the new name** ``FFI`` **is chosen.**

   .. _rn-12:

#. *Current name:* ``FunctionalDependencies`` 

   It is a good name.
   But there already exists an extension ``TypeFamilyDependencies``,
   and we need to clarify which dependencies are meant.

   So, **the new name** ``ClassFunDependencies`` **is chosen.**

   .. _rn-13:

#. *Current name:* ``GADTSyntax`` 

   The name is memorable, but not self-explanatory.
   It has a relative name and self-recursive. What syntax is for GADTs?
   
   The extension is about using type signatures for data and newtype declarations.

   So, **the new name** ``SignaturedDataDecls`` **is chosen.**

   (go to table_)

   .. _rn-14:

#. *Current name:* ``ImplicitParams`` 

   It has very broken terminology.
   And the extension is neither about implicit rules nor about params.
   
   It is about specially marked functions.
   Such functions could be explicitly or implicitly contexted, and they look
   like constraints.
   Being contexted, such functions are used as implicit parameters.

   But also such functions have properties of ordinary functions:
   they could be explicitly defined, shadowed and
   used as arguments.
   
   So, **the new name** ``ContextLiftedFunctions`` **is chosen.**

   .. _rn-15:

#. *Current name:* ``ImplicitStagePersistence`` 

   It has very broken terminology.
   In the extension, there are levels and stages.
   There is also a persistence, which is (?)always
   cross-staged:  path-based and serialization-based.
   
   Which one is for this extension?
   
   Also, this extension looks unrelated to 
   ``ExplicitLevelImports`` extension.
   
   The extension is about path-based persistence of stage,
   which looks like mixing levels (separately positive ones and negative ones).

   So, **the new name** ``ImplicitMixedLevelsPersistence`` **is chosen.**

   (go to table_)

   .. _rn-16:

#. *Current name:* ``ImportShadowing`` 

   It is a partial name.
   It is about Imports and about Shadowing,
   but it is not about allowing them.
 
   It is about implicit rules, 
   which forcefully make names from imports shadowable.

   So, **the new name** ``ImplicitShadowableImport`` **is chosen.**
  
   .. _rn-17:

#. *Current name:* ``InstanceSigs`` 

   It is not about 
   signatures of instances.
   
   It is about allowing explicit signatures for methods inside instances.

   So, **the new name** ``InstanceMethodSignatures`` **is chosen.**

   .. _rn-18:

#. *Current name:* ``KindSignatures`` 

   It is not about 
   signatures of kinds.
   
   It is about allowing kind annotations for 
   some type parameters and arguments.

   So, **the new name** ``KindAnnotations`` **is chosen.**

   (go to table_)

#. see (rn-35_) for ``LazyFieldAnnotations``

   .. _rn-20:

#. *Current name:* ``LinearTypes`` 

   It is not about linear types. Types are not "linear" in this extension.
   
   It is about linear consumption of functional parameters.

   So, **the new name** ``LinearConsumption`` **is chosen.**

   .. _rn-21:

#. *Current name:* ``MagicHash`` 

   It has a relative name and magical. How magical is Hash?
   
   It is about using Hash as a suffix in identifers/names.

   So, **the new name** ``HashSuffixedNames`` **is chosen.**

   .. _rn-22:

#. *Current name:* ``MeaningfulMainReturn`` 

   It has a relative name. How meaningful?
   
   It is about action after finishing the ``main`` function, 
   which terminates evaluation with the exit code.

   So, **the new name** ``ExitCodedMainReturn`` **is chosen.**

   (go to table_)

   .. _rn-23:

#. *Current name:* ``NamedDefaults`` 

   It has an unclear which default?
   
   It is about allowing specialized by a classnames default declarations.

   So, **the new name** ``ClassSpecializedDefaultDecls`` **is chosen.**

   .. _rn-24:

#. *Current name:* ``NamedFieldPuns`` 

   It has an outdated terminology. Which field is named?
   
   The extesion is about punning record fields.

   So, **the new name** ``RecordFieldsPuns`` **is chosen.**

   (go to table_)

   .. _rn-25:

#. *Current name:* ``NumDecimals`` 

   It has unclear meanings, even though it is described quite directly, about "Num" class overloading.
   
   The extension is about parsing Real-Looking literals in Scientific notation as Integers.

   So, **the new name** ``RealLookingIntegers`` **is chosen.**
   
   .. _rn-26:

#. *Current names:* ``OverloadedRecordDot`` and ``OverloadedRecordUpdate``

   Both ``OverloadedRecordDot`` and ``OverloadedRecordUpdate`` 
   have unclear meanings and
   they overlap a bit with each other.
   Additionally, they have nothing in common with "overloading",
   like ``OverloadedStrings``, ``OverloadedLists`` and ``OverloadedLabels``.
   
   ``OverloadedRecordDot`` is about using a tight dot as a record selector.

   So, **the new name** ``RecordDotSelect`` **is chosen.**

   ``OverloadedRecordUpdate`` is about using a tight dot 
   as a record field selector for updating.

   So, **the new name** ``RecordDotUpdate`` **is chosen.**

   (go to table_)

#. see (rn-26_) for ``OverloadedRecordUpdate``

   .. _rn-28:

#. *Current name:* ``PatternGuards`` 

   It has nothing common with guards (boolean-like expressions).
   
   It is about allowing transformation before pattern-mathcing in case altenatives.

   So, **the new name** ``CasePatterns`` **is chosen.**

   .. _rn-29:

#. *Current name:* ``PatternSynonyms`` 

   It has very broken terminology.
   It is not about synonyms of patterns.
   
   It is about patterns, usually form data constructors, 
   which look like data constructors.

   So, **the new name** ``DataLikePatterns`` **is chosen.**

   .. _rn-30:

#. *Current name:* ``PolyKinds`` 

   It is a partial name.
   It is about kinds and about polymorphism,
   but it is not about polymorphic kinds.
 
   It is about implicit rules, 
   which forcefully make kinds to be polymorphic during inferring.

   So, **the new name** ``ImplicitPolyKinds`` **is chosen.**

   (go to table_)

   .. _rn-31:

#. *Current name:* ``RebindableSyntax`` 

   It is not about syntax. 
   And it is unclear which specific binding it means.
   
   It is about implicit rules,
   which disqualify overloading function names from Prelude.

   So, **the new name** ``ImplicitUnPreludedOverloading`` **is chosen.**

   .. _rn-32:
  
#. *Current name:* ``RequiredTypeArguments`` 

   It is not about arguments.  ::
   
      --  parameters
      --  | | |
      --  v v v
      foo x y z = bar z y x
      --              ^ ^ ^
      --              | | |
      --           arguments
	  
   A mnemonic says "(P)Parameters are for (P)Placeholders, 
   (A)Arguments are for (A)Actual use."
   
   Extension is about parameters,
   which could be a requested type.

   So, **the new name** ``RequiredTypeParameters`` **is chosen.**
   
   (see Alternative for ``DelegatedTypeParameters`` )

   (go to table_)

   .. _rn-33:

#. *Current names:* ``Safe``, ``Trustworthy`` and ``Unsafe``

   All 3 names are short, but they looks unrelated with unclear meaning.
   What is safe or unsafe, and what is trustworthy?
   
   ``Safe`` is about "Safe" level module guarantee.

   So, **the new name** ``SafeModuleGuarantee`` **is chosen.**

   ``Trustworthy`` is about "Trusted" level module guarantee.

   So, **the new name** ``TrustedModuleGuarantee`` **is chosen.**

   ``Unsafe`` is about "Unsafe" level module guarantee.

   So, **the new name** ``UnsafeModuleGuarantee`` **is chosen.**

   (go to table_)

   .. _rn-34:

#. *Current name:* ``StandaloneKindSignatures`` 

   It has a unclear name. Does exist Non-Standalone Kind Signatures?
   
   The extesion is about explicit writing Kind Signatures. 
   The better name would be a ``KindSignatures``, but it is already used name.

   So, **the new name** ``ExplicitKindSignatures`` **is chosen.**

   .. _rn-35:

#. *Current names:* ``Strict``, ``StrictData``, ``BangPatterns`` and ``LazyFieldAnnotations``

   Both ``Strict`` and ``StrictData`` 
   have wrong meanings.
   ``Strict`` is not about allowing strict evaluation.
   But ``BangPatterns`` force it!
   And ``StrictData`` is not about data.
   
   ``BangPatterns`` is a good name, but it looks 
   unrelated to ``Strict*`` extensions.
   It marks values, which should be evaluated strictly.

   So, **the new name** ``StrictPatterns`` **is chosen.**
   
   ``Strict`` is about implicit making function parameters to be strict.

   So, **the new name** ``ImplicitStrictParameters`` **is chosen.**

   ``StrictData`` is about implicit making data fields strict in parameters.

   So, **the new name** ``ImplicitStrictDataFields`` **is chosen.**

   ``LazyFieldAnnotations`` is a good name, but it looks 
   unrelated to ``StrictData`` extensions.
   It marks data fields, which should be evaluated lazily.

   So, **the new name** ``ExplicitLazyDataFields`` **is chosen.**

   (go to table_)

#. see (rn-35_) for ``StrictData``

   .. _rn-37:

#. *Current names:* ``TemplateHaskell`` and ``TemplateHaskellQuotes``

   Both ``TemplateHaskell`` and ``TemplateHaskellQuotes`` 
   have good names, but outdated, and
   they overlap a bit with each other.
   
   ``TemplateHaskell`` is about allowing templates.

   So, **the new name** ``Templates`` **is chosen.**

   ``TemplateHaskellQuotes`` is about using quasi-qoutes for quote-templates.

   So, **the new name** ``QuasiQuotedTemplates`` **is chosen.**

   (go to table_)

#. see (rn-37_) for ``TemplateHaskellQuotes``

   .. _rn-39:

#. *Current name:* ``TraditionalRecordSyntax`` 

   It has a unclear name. Does exist Non-Traditional Record Syntax?
   
   The extesion is about allowing Records: to define and to use.

   So, **the new name** ``Records`` **is chosen.**

   .. _rn-40:

#. *Current name:* ``TransformListComp`` 

   It has a relative name. 
   How are list comprehensions transformed?
   
   It is about adding a special syntax inside the list comprehensions,
   which looks like SQL syntax.

   So, **the new name** ``SQLLikeListComp`` **is chosen.**

   (go to table_)

#. see (rn-33_) for ``Trustworthy``

   .. _rn-42:
 
#. *Current names:* ``TypeAbstractions`` and ``TypeApplications``

   Both ``TypeAbstractions`` and ``TypeApplications`` 
   have unclear meanings and
   they overlap a bit with each other.
   Additionally, it is unclear what "abstractions" means.
   
   ``TypeAbstractions`` is about explicit writing types 
   as function parameters.

   So, **the new name** ``ExplicitTypeParemeters`` **is chosen.**

   ``TypeApplications``  is about explicit writing types 
   as function arguments.

   So, **the new name** ``ExplicitTypeArguments`` **is chosen.**

   (go to table_)

#. see (rn-42_) for ``TypeApplications``

#. see (rn-3_) for ``TypeData``

   .. _rn-45:

#. *Current name:* ``TypeSynonymInstances`` 

   It has multiple meanings
   and it is unclear which meaning is the right one:
   either about typing synonym of instances or 
   about instances with the synonym-of-types property 
   or something else.
   
   Additionally, they have a name which is similar to
   other extensions, which have nothing in common 
   with "instance properties",
   like ``UndecidableInstances``, ``FlexibleInstances`` 
   or ``IncoherentInstances``, ``OverlappingInstances``.
   
   Extension is about using type synonyms in instances.

   So, **the new name** ``InstanceUseTypeSynonyms`` **is chosen.**

   (go to table_)
   
#. see (rn-33_) for ``Unsafe``

Examples
--------

This extension allows writing more meaningful extension names in
LANGUAGE pragma.
::

    {-# LANGUGE FFI #-}
    {-# LANGUGE SafeModuleGuarantee      #-}
    {-# LANGUGE ImplicitStrictParameters #-}
    {-# LANGUGE ImplicitStrictDataFields #-}
    {-# LANGUGE StrictPatterns           #-}
    {-# LANGUGE KindAnnotations          #-}
    {-# LANGUGE ExistentialForAll        #-}
    {-# LANGUGE ExplicitTypeParemeters   #-}
    {-# LANGUGE ExplicitTypeArguments    #-}
    {-# LANGUGE DataLikeKindDecls        #-}
    {-# LANGUGE RequiredTypeParameters   #-}
    {-# LANGUGE RealLookingIntegers      #-}
    {-# LANGUGE ExitCodedMainReturn      #-}
	
    main :: IO ()
    main = pure ()

The meanings of the new language extensions are understood from the meaningful new names.


Costs and Drawbacks
-------------------

We expect the implementation and maintenance costs
has low difficulty.

Additional cost is to change the documentation.


Backward Compatibility
----------------------

No breakage. Old names remain valid and not even deprecated.


Alternatives
------------

The primary alternative is "status quo".

Alternative names for extensions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Some additional extension names could be renamed too.

Some extension names are good enough and should not be renamed.

Some extension names could be renamed to names other than the proposed ones.

For example:

- ``DelegatedTypeParameters`` is a better name then a ``RequiredTypeParameters``,
  but it requires changing the terminology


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
