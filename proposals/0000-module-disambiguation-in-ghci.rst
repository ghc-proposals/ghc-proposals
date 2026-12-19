=============================
Module Disambiguation in GHCi
=============================

.. author:: Wolfgang Jeltsch, Hannes Siebenhandel
.. date-accepted:: […]
.. ticket-url:: https://gitlab.haskell.org/ghc/ghc/-/work_items/28122
.. implemented:: […]
.. highlight:: haskell
.. header:: This proposal is discussed at `pull request #785 <https://github.com/ghc-proposals/ghc-proposals/pull/785>`_.
.. sectnum::
.. contents::


Modules can be referenced in GHCi commands by their names only. However,
module names can be ambiguous, for example when a GHCi session involves
independently developed libraries that have module names in common or
multiple executables, each of which has a module named ``Main``. We want
to enable GHCi users to amend any ambiguous module name with a
specification of where the desired module may come from in order to make
module referencing unambiguous.


Background
==========

Module names are intended to unambigously identify modules. Therefore,
import declarations use module names for referencing the modules that
shall be imported. [#package-imports]_ However, GHC as well as Cabal
(which we use for motivating this proposal) can tolerate module name
ambiguity to some degree. This ability is closely linked to how these
tools handle groups of modules.


GHC
---

GHC organizes code into *units*. A unit is a group of modules that has
been or is being compiled. There may be more than one unit for a certain
group of modules, because compilation settings may differ. These
settings include the choice of other units for satisfying dependencies.
There are two kinds of units involved in a compilation session or
interactive session:

* *Home units* are those units that are being compiled or, in the case
  of an interactive session, have been compiled for use in this session.

* *External units* are those units that have been compiled earlier and
  are now used to satisfy dependencies.

A module in some home unit can only import modules that are part of this
home unit or of a unit that is used to satisfy this home unit’s
dependencies. A module name in an import declaration must be unambiguous
across these units but can be ambiguous globally. This makes it
possible, for example, to have a session where each of several
independent home units contains a ``Main`` module or where modules from
different external units have the same name but no two of these external
units are used by a single home unit.

Each unit is identified by a *unit ID*, which is a string. Internally,
GHC references each module by a pair of its name and the ID of the unit
that contains it.


Cabal
-----

Cabal organizes code into *packages*, each of which is identified by a
name and a version. A package consists of *components*, which in turn
contain modules. Each component has a package-local name and is of one
of the following types:

* Library
* Executable
* Test suite
* Benchmark

Often, a package contains a single library or executable and no other
components. In such a situation, the single component is typically left
unnamed by the developer, in which case Cabal uses the package name as
the name of the component.

When Cabal invokes GHC, the components that shall be compiled become the
home units of the GHC session, and further components that are used to
satisfy dependencies become the external units. The ID of any
Cabal-built unit is chosen by Cabal. It contains the name and version of
the package and the type and name of the component as well as other
information, often a hash.


Motivation
==========

There are several GHCi commands that accept module names in their
argument lists. However, a module name may not unambiguously identify a
module. This may happen in particular when using multiple home units. As
an example, take the following session:

.. code-block:: none

    $ mkdir /tmp/ambiguity
    $ cd /tmp/ambiguity
    $ cabal init --non-interactive --libandexe --tests
    $ cabal repl --enable-multi-repl --enable-tests all
    ghci> :module + Main

This results in the following error message:

.. code-block:: none

    <interactive>: error: [GHCi-59019]
        Module name ‘Main’ is ambiguous
        - Main:ambiguity-0.1.0.0-inplace-ambiguity
        - Main:ambiguity-0.1.0.0-inplace-ambiguity-test

When modules with the same name come from different packages and the
task is to import one of them, ``import`` declarations using the
``PackageImports`` extension can be used also in GHCi. However, this
approach is of no help in situations like the above one, where the
modules in question come from different components of the *same*
package. It also fails when an action other than a module import is to
be performed. In these cases, GHCi provides no way to reference a module
whose name is ambiguous.

To solve this problem, users should get the opportunity to amend any
ambiguous module name with a constraint on which units may provide the
desired module. A straightforward approach would be to permit the
notation *module_name*\ ``:``\ *unit_ID* in place of *module_name* to
restrict the module search to a single unit, which would necessarily
make the module reference unambiguous. This notation is already used in
GHCi output, as can be seen from the above error message. Since unit IDs
are cumbersome to deal with, more convenient means for disambiguation
should be supported as well.


Proposed Change Specification
=============================

We propose to make GHCi commands accept *module references* instead of
module names, where a module reference is either a module name or a
combination of a module name and a *unit constraint*. The presence of a
unit constraint shall indicate that the referenced module may come only
from the units that satisfy this constraint.

For supporting unit constraints, GHCi shall accept, via a new command
line flag, associations between units and *unit specifiers*. A unit
specifier is a list of colon-separated fields. The general intention is
that each field specifies a particular attribute of the associated unit,
for example its package name or component type. Unit specifiers are only
transient: they are not stored outside of the session context, in
particular not in the package database.

The unit constraints that GHCi shall support are the following ones:

Unit IDs
    Unit IDs are what GHC uses to identify units. When treated as a
    constraint, a unit ID shall be satisfied only by the unit that it
    identifies. This necessarily leads to unambiguous module references.
    The downside of using unit IDs is that they are inconvenient, as
    they are long and may contain hashes.

Unit ranges
    Unit ranges shall follow the same syntax as unit specifiers. A unit
    range constraint shall be satisfied by a unit exactly if the unit
    range is equal to or a prefix [#prefix]_ of one of the unit
    specifiers associated with this unit. A unit range that covers
    several units is allowed in a module reference if the module
    reference is unambiguous, that is, only one of the covered units
    contains a module with the stated name.

The syntax of module references and related constructions is defined by
the following grammar:

|  *module_reference*
|    ⟶ *module_name*\ [``:``\ *unit_constraint*\ ]
|  *unit_constraint*
|    ⟶ *unit_ID* \| *unit_range*
|  *unit_range*
|    ⟶ *unit_range_field*\ (``:``\ *unit_range_field*\ )\*
|  *unit_range_field*
|    ⟶ ⟨a sequence of printable, non-whitespace, non-colon characters⟩
|  *unit_specifier*
|    ⟶ *unit_range*


Suggested Changes to Cabal
==========================

Unit range constraints are intended to be primarily used with
``cabal repl``. We suggest that ``cabal repl`` passes to GHCi unit
specifiers of the following forms for every home unit and every external
unit that any home unit depends on:

* *package_name*\ ``-``\ *package_version*\ ``:``\ *component_type*\ ``:``\ *component_name*
* *package_name*\ ``:``\ *component_type*\ ``:``\ *component_name*

For component types, `Cabal’s short component type identifiers
<https://github.com/haskell/cabal/blob/80822e4f8146a5e19bf6651680e880feb396f054/Cabal/src/Distribution/Simple/BuildTarget.hs#L593-L598>`_
should be used, which are the following:

* ``lib``
* ``exe``
* ``test``
* ``bench``

The suggested behavior of ``cabal repl`` would allow its users to employ
unit ranges that refer to Cabal concepts, like component type and
component name, while GHCi would stay ignorant about these concepts, as
it would receive the ready-made unit specifiers of a session’s units
from ``cabal repl``.

Using the above two forms of unit specifiers has a few interesting
consequences:

* The familiar syntax *package_name*\ ``-``\ *package_version* can be
  used in unit ranges. This is because unit specifiers of the first form
  do not have two separate fields for the package name and the package
  version but rather a single field that contains both, separated by a
  dash.

* Unit ranges may exclude the package version but include the component
  type and perhaps even the component name, when otherwise attributes
  can only be dropped from the end. This is made possible through the
  version-less unit specifier form.

* Using a unit specifier with a version specification as a unit range
  unambiguously identifies the component of the unit associated with the
  specifier. This is because of the following circumstances:

  - Package name, package version, component type, and component name
    together identify a component.

  - A unit specifier with a version specification cannot accidentally be
    the same as a version-less unit specifier, given Cabal’s syntax for
    package names.

  - No unit specifier can be a prefix of another, because all unit
    specifiers have the same number of fields (three).

  That said, unit IDs may still be necessary for disambiguation, because
  a single component may be present in different compiled forms.

* Unit ranges of certain forms can also be used as arguments of GHC’s
  ``-package`` option or as ``cabal`` targets:

  =======================================   =================================   ============================
  Unit range form                           Usable for ``-package`` arguments   Usable for ``cabal`` targets
  =======================================   =================================   ============================
  *package_name*                            ✓                                   ✓
  *package_name*\ ``-``\ *version*          ✓                                   ✗
  *package_name*\ ``:``\ *component_type*   ✗                                   ✓
  =======================================   =================================   ============================


Examples
========

In this section, we are concerned with examples of module references, as
their syntax and semantics are probably the most complex part of this
proposal. The examples that we show here illustrate *typical* use cases.
They all assume that the unit specifiers are those chosen by ``cabal
repl`` as suggested in `the previous section
<#suggested-changes-to-cabal>`_.


Determining Component Types
---------------------------

`The motivational section <#motivation>`_ presents a common source of
module name ambiguity: the use of the name ``Main`` for the respective
main modules of an executable and a test. As argued in that section, it
is currently impossible to refer to either of these modules in GHCi.
With module references as proposed here, it can be done. Obviously, one
could pick the unit IDs from the error messages shown in the
motivational section and amend the module name ``Main`` with them:

.. code-block:: none

    ghci> :module + Main:ambiguity-0.1.0.0-inplace-ambiguity
    ghci> :module + Main:ambiguity-0.1.0.0-inplace-ambiguity-test

However, using module ranges, a more obvious and concise notation is
possible:

.. code-block:: none

    ghci> :module + Main:ambiguity:exe
    ghci> :module + Main:ambiguity:test

Note that the package name cannot be left out, since it precedes the
component type in every unit specifier. That said, the package version
and the component name can be omitted, the former because of the
version-less unit specifier form, the latter because of the placement of
the component name after the component type in all unit specifiers.


Determining Package Names
-------------------------

Another cause of module name ambiguity is different packages providing
similar functionality via identically named modules. This happens, for
example, with ``mtl`` and ``monads-tf``. If a project employs both of
these packages, module name disambiguation may be necessary.

Say, for example, that a user wants to import ``Control.Monad.Reader``
from ``monads-tf`` into a GHCi session. Using just the module name as a
reference is not possible here, but the user can employ a unit range as
follows:

.. code-block:: none

    ghci> :module + Control.Monad.Reader:monads-tf

Using a unit ID would be possible as well. However, unit IDs of external
packages contain hashes, which are difficult for a user to determine.
The easiest way would likely be to rely on auto-completion. The above
unit range, on the other hand, can be figured out without feedback from
the computer.

Since, in this use case, knowing the name of the package is enough to
disambiguate the module name, a package import would also do the trick:

.. code-block:: none

    ghci> :set -XPackageImports
    ghci> import "monads-tf" Control.Monad.Reader

However, as soon as the task is not *importing* the module, package
imports are of no use. If, for example, the user just wants to browse
the module, a unit constraint must be employed, possibly as follows:

.. code-block:: none

    ghci> :browse Control.Monad.Reader:monads-tf

Also, removing the module from the session requires a unit constraint:

.. code-block:: none

    ghci> :module - Control.Monad.Reader:monads-tf


Determining Package Versions
----------------------------

It can also happen that different versions of a package appear within a
single project. As an example, let us assume that ``containers`` appears
in versions ``0.8`` and ``0.8.1``. Now say that the user wants to import
``Data.Set`` from version ``0.8.1``. This can be done with the following
command:

.. code-block:: none

    ghci> :module + Data.Set:containers-0.8.1


Effect and Interactions
=======================

With this proposal being implemented, any module can be referenced
unambiguously by combining the module’s name with the ID of the unit
that contains the module. In usual scenarios, more user-friendly module
references can also be used, as we have illustrated in `the previous
section <#examples>`_.

A GHCi that requires module references in place of module names, accepts
all commands that the current GHCi accepts, since module names are also
module references. The additional syntax for module references with unit
constraints does not clash with existing GHCi command syntax, because of
the following:

* A module reference with unit constraints contains at least one colon
  and can therefore not be interpreted as a module name.

* While the commands ``:module``, ``:break``, and ``:list`` accept other
  arguments beyond module references, any such other argument can only
  be ``+``, ``-``, or a number, none of which is a module reference with
  a unit constraint, and so ambiguity cannot occur.

Since associations between units and unit specifiers are passed to GHCi
via a new flag, there is no conflict with existing command line argument
syntax.


Costs and Drawbacks
===================

We tentatively estimate the amount of full time work needed to implement
this proposal and the suggested changes to ``cabal`` to be as follows:

==================================   ================   ===============
Feature                              Changed software   Number of weeks
==================================   ================   ===============
Module references with unit IDs      GHCi               2
Module references with unit ranges   GHCi               3
Module references with unit ranges   ``cabal``          3
==================================   ================   ===============

We expect the follow-up maintenance cost to be low, since these new
features should be largely independent of other features.

A drawback of the unit range feature is that it requires changes to
``cabal`` to reach its full potential.

Support for unit constraints may make learning GHCi more challenging.
However, this effect may be small, for the following reasons:

* In many situations, unit constraints are not needed.

* The unit range syntax is rather intuitive, especially with the
  suggested unit specifiers from ``cabal repl``.

* The unit ID syntax is rarely needed.


Backward Compatibility
======================

Implementing this proposal leads to a GHCi that is fully backward
compatible with the previous one, as already set forth under `“Effect
and Interactions” <#effect-and-interactions>`_.


Alternatives
============

We have considered a few alternatives to the design proposed above.


Unit IDs Only
-------------

One alternative is to support only unit IDs as unit constraints, not
unit ranges.

There are the following advantages of this alternative:

* There is no need for having ``cabal repl`` pass extra information to
  GHCi.

* Implementation is easier and does not involve changing ``cabal``.

There is also the following disadvantage:

* Working with unit ranges is inconvenient, because unit IDs are
  cumbersome to deal with. In the case of external units, they are even
  difficult for the user to determine, since they contain hashes.


Direct Communication of Component Types and Names
-------------------------------------------------

Another alternative is to let ``cabal repl`` pass component names and
component types instead of unit specifiers to GHCi, using two dedicated
flags.

There is the following advantage of this alternative:

* The solution avoids the rather abstract concepts of unit specifiers
  and unit ranges and might therefore be easier to understand.

There are also the following disadvantages:

* The separation between code compilation and interpretation on the one
  side and package management on the other is watered down, because GHCi
  has to deal with the notions of component type and component name,
  which belong to Cabal.

* Two flags instead of one have to be added to GHCi.


Possibility to Drop Arbitrary Fields
------------------------------------

Yet another alternative is to not require that fields are dropped from
the end when constructing unit ranges from unit specifiers but to allow
dropping arbitrary fields.

There is the following advantage of this alternative:

* Sometimes, shorter unit ranges can be used. For instance, when
  determining component types, like in `the first of the above examples
  <#determining-component-types>`_, just stating the component types
  suffices.

There are also the following disadvantages:

* Module references that are unambiguous with the present proposal may
  be ambiguous with this alternative solution, for example, because a
  unit range ``test`` may refer to a package ``test`` or the component
  type ``test``.

* Implementation is harder.


Unresolved Questions
====================

At this point, there are no unresolved questions.


Implementation Plan
===================

`The section “Costs and Drawbacks” <#costs-and-drawbacks>`_ already lays
out a three-steps plan for implementing this proposal and the suggested
changes to ``cabal``. An implementer does not have to commit to
performing all three steps. It is reasonable to tackle the first only,
with the option that the remaining two are carried out later, possibly
by other implementers.


Endorsements
=============

No endorsements have been voiced officially so far.


Acknowledgments
===============

Writing this proposal has been funded by Well-Typed and Mercury.


.. rubric:: Footnotes

.. [#package-imports] GHC supports the ``PackageImports`` extension,
     which allows for module references that do not consist of module
     names only. However, this extension was introduced only as a
     preliminary solution to some particular issue, is not recommended
     for general use, and may be deprecated in the future.

.. [#prefix] When using the term “prefix”, we refer to the view of unit
     ranges and specifiers as lists of fields, not lists of characters.
     Therefore, we do not consider ``fit`` a prefix of ``fittest`` but
     do consider it a prefix of ``fit:test``.
