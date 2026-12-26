# MagicELISP — Putting the Programmer Back in the Driver’s Seat

*What if the most interesting thing about large language models is neither
their ability to write programs nor their ability to operate computers, but the
fact that they give us a fundamentally new kind of computation to program
with?*

Much of the excitement surrounding artificial intelligence in software
development rests on the assumption that the natural conclusion of increasingly
capable language models is the gradual disappearance of the programmer.

First came autocomplete. Then came chat interfaces that could write functions.
Then coding agents that could implement entire features, operate development
environments, run tests and correct their own mistakes. Eventually, presumably,
one would simply describe a desired piece of software in natural language and
wait for it to materialize.

MagicELISP explores a rather different possibility.

**What if the arrival of large language models makes programming considerably
more interesting, more powerful and, in some respects, more demanding than it
has ever been before?**

What if we have just acquired a new computational primitive, comparable in its
implications for the design of programming languages to some of the most
consequential developments in the history of computing, and have spent much of
our time trying to get it to write JavaScript?

## Another generation of programming languages

Consider, for a moment, a somewhat simplified history of programming.

Assembly languages allowed programmers to reason about symbolic instructions,
registers, addresses and labels without having to encode every machine
instruction by hand.

C allowed programmers to reason about functions, variables, structures,
pointers and control flow while retaining remarkably direct access to the
underlying machine.

Dynamic programming and scripting languages subsequently made it possible to
express increasingly sophisticated computations in terms of dictionaries,
lists, strings, regular expressions, closures and an enormous repertoire of
higher-level operations, without having to concern oneself with the
representation and lifetime of every individual object in memory.

Each of these developments changed the economics of programming. Problems that
had previously been impractical to solve, or simply too tedious to justify
solving, became routine exercises. Entirely new classes of software emerged
because the cost of expressing certain computations had fallen dramatically.

They also changed the way programmers thought.

A programmer working in Python does not ordinarily begin the design of a
program by considering the memory layout of a hash table. A C programmer does
not ordinarily begin by allocating registers. Both remain perfectly free to
investigate those details when circumstances demand it.

The interesting property of a successful abstraction is that it eventually
becomes so familiar that programmers cease to regard it as an abstraction at
all.

Now consider the following operations.

- Determine whether two passages of text contradict one another.
- Identify the person who has assumed responsibility for a particular task.
- Determine whether a proposed modification addresses the substance of a bug
  report.
- Find the passage in a manual that explains a concept described in entirely
  different terminology.
- Distinguish a promise from a prediction, a suggestion or a statement of fact.
- Rewrite a paragraph for a different audience while preserving its
  substantive qualifications.
- Determine which pieces of information are missing from an otherwise complete
  application.

For most of the history of general-purpose programming, these were rather
extraordinary things to expect a computer to do.

A programmer might spend months developing a specialized system capable of
performing one of them with tolerable accuracy within a narrowly defined
domain. More commonly, the programmer would simply design the software around
the assumption that a human being would have to perform that part of the
computation.

Today, many of these operations can be performed reasonably well by a
comparatively inexpensive inference call.

That is a rather extraordinary change in the computational resources available
to an ordinary programmer.

Where are the programming languages designed around it?

## The missing instruction

Imagine writing a small program to process the minutes of a meeting.

You have no difficulty opening the file, splitting it into sections,
identifying the participants, constructing a table, sorting its contents,
displaying the results or exporting them to another application.

Then you encounter a seemingly innocent requirement.

> For every commitment made during the meeting, determine who agreed to do
> what.

Until quite recently, this was approximately where your pleasant little
afternoon programming project ended and your research career in computational
linguistics began.

Today, you might send the entire document to a language model and ask it to
produce a table of commitments.

That works surprisingly well.

But suppose you would like to do something a little more interesting.

You would like to compare those commitments with the commitments made at the
previous meeting. Identify which ones have subsequently been fulfilled, which
have been superseded, which appear to have been forgotten and which are
genuinely new. Consult the relevant correspondence where the minutes are
ambiguous. Distinguish an actual deadline from a tentative estimate. Ask for
clarification where necessary. Preserve the original evidence. Update an
existing project management system according to rules you have already
implemented.

At what point did we decide that the appropriate way to build this program was
to explain the entire undertaking to an autonomous agent and hope that it would
arrive at a satisfactory implementation of our intentions?

We already have an exceptionally powerful technology for expressing complicated
procedures, maintaining state, manipulating data, controlling execution,
handling errors and composing smaller operations into larger ones.

It is called a programming language.

What it has traditionally lacked is a convenient way of expressing the
individual operations that require an understanding of meaning.

**MagicELISP introduces semantic computation as a fundamental building block
of ordinary programming.**

## From algorithms to semantic computation

Classical programming requires the programmer to specify a procedure for
obtaining a result.

Given a list of integers, a programmer can specify precisely how to determine
the largest one. Given a string, a programmer can specify precisely how to
determine whether it contains a particular sequence of characters.

Given a paragraph, how does one specify a procedure for determining whether its
author is making a sincere apology, conceding a point under protest or politely
telling the reader to go to hell?

One can describe the distinction quite readily. One may even be able to provide
excellent examples, qualifications and criteria for resolving difficult cases.
Producing an algorithm that implements that understanding is another matter
entirely.

Language models have made it possible to describe certain computations in
terms of their intended meaning and obtain useful results without first
discovering an explicit algorithm for performing them.

MagicELISP calls these **semantic computations**.

They have rather different properties from the computations programmers are
accustomed to. They may be expensive, slow, uncertain, sensitive to context and
occasionally spectacularly wrong. Their behavior can change with the model, its
configuration, the wording of an instruction or the information supplied to
it.

These properties make the design of the surrounding program particularly
important.

Fortunately, there is no requirement that a program consist exclusively of one
kind of computation.

A perfectly ordinary procedural program can move back and forth between
algorithmic and semantic computation hundreds of times during its execution.

An algorithm determines what information is relevant to a particular semantic
operation. The result of that operation determines which branch of the
algorithm is executed next. That branch may retrieve additional information,
perform a calculation, invoke another semantic operation or terminate the
program altogether.

A semantic operation may even determine how a subsequent semantic operation
should be performed.

The possibilities become considerably more interesting once inference is
available at the same conceptual level as the other operations from which
programs are constructed.

## Atoms, Molecules and Spells

MagicELISP is built around a small number of fairly simple ideas.

The most fundamental of these is the **Atom**.

An Atom describes an individual semantic operation. It has a name, a template
and a set of named inputs called *Holes*. When invoked, those Holes are filled
with values supplied by the program, the resulting request is submitted for
inference and the result becomes available to the calling program.

For example, the following is an ordinary Emacs Lisp expression using an Atom
from the MagicELISP standard library.

```elisp
(require 'magic-library)

(magic-library-call
 'magic-ask
 '(("question" . "Has the committee authorized expenditure?")
   ("text" . "The committee approved the design.
              Funding awaits a separate vote.")))
```

There is no conversation to maintain. There is no autonomous agent that needs
to be persuaded to follow a particular procedure. There is no requirement to
hand over control of the editor.

There is a computation, and there is a return value.

That return value can be bound to a variable, displayed in a buffer, passed to
another function, examined, rejected, transformed, stored or used to fill a
Hole in another Atom.

The Atom itself can be inspected independently of its execution. Its template
can be edited. Its prepared input can be examined before a single token is
submitted for inference. The model used to execute it can be configured
independently of the program that calls it.

A **Molecule** is a composition of such operations with one another and with
ordinary program logic.

The important thing about Molecules is how little new machinery is required to
construct them.

Emacs Lisp already has functions, variables, conditionals, loops, recursion,
higher-order functions, data structures, error handling and an extraordinarily
rich environment in which to use them.

It would be rather unfortunate to throw all of that away just because we have
acquired a new kind of operation.

MagicELISP is procedural first. The programmer writes the procedure.

A **Spell** is the third level: delegating a whole undertaking to an autonomous
process with a goal, constraints and tools. Spells are being added to the
repository. A programmer can start with one, then refine what it discovers into
a Molecule, replace individual steps with Atoms, and eventually turn recurring
inferences into conventional code.

The levels are not separate worlds. They are points on a spectrum from
explicitly written procedure to delegated intention, and the programmer can
move between them as understanding improves.

## A small example of what changes

Consider the following text in an Emacs buffer.

> Ada will send the proofs by Friday.
>
> Ben will call the printer.
>
> The museum closes on Tuesday.
>
> Clara agreed to deliver the posters on Monday.
>
> The workshop ended yesterday.
>
> Diego promised to arrange transport.

Suppose we would like to find every commitment made by a person for which no
weekday has been specified.

We could ask a language model to do this in a single request.

Alternatively, using MagicELISP's semantic search facilities, we can construct
two independently inspectable selections over the original buffer.

The first, which we shall call `promises`, selects complete sentences satisfying
the following criterion.

> A named person undertakes to perform some future work.

The second, `dates`, selects complete sentences satisfying another criterion.

> The sentence explicitly mentions a day of the week.

We can now evaluate the following Lisp expression.

```elisp
(mapcar #'magic-object-text
        (magic-difference (magic-layer "promises")
                          (magic-layer "dates")))
```

Given the intended selections, the result is

```elisp
("Ben will call the printer."
 "Diego promised to arrange transport.")
```

Change `magic-difference` to `magic-intersection` and we obtain the commitments
that do mention a weekday.

No further inference is required.

We can inspect either selection, correct an erroneous match, reuse it in another
computation or apply an ordinary Emacs editing operation to the selected
regions.

The language model has contributed an ability that Emacs previously lacked.
Everything Emacs already knew how to do remains available to us.

And an experienced programmer will probably have noticed something else.

Why on earth are we using a language model to identify the names of the seven
days of the week?

A regular expression would do nicely.

**That observation is the beginning of programming in MagicELISP.**

## The art of deciding where the magic ends

There is a peculiar tendency in contemporary AI software development to use an
increasingly capable language model to compensate for an increasingly
underspecified program.

Give the model more context. Give it more tools. Give it a longer system
prompt. Give it another model to supervise it. Give it another opportunity to
reconsider its answer.

Occasionally, this is precisely what the problem requires.

Frequently, what the problem requires is a hash table.

One of the central motivations behind MagicELISP was to make it possible to
reason clearly about *how and where* semantic computation is employed within a
program.

Consider a program that organizes several thousand documents.

A sufficiently capable agent might be instructed to examine the directory,
devise a sensible classification system, rename the files and move them into
appropriate subdirectories.

A programmer might approach the same problem somewhat differently.

- Enumerate the files using the filesystem.
- Identify exact duplicates using content hashes.
- Extract existing metadata using the appropriate parsers.
- Apply established naming conventions where they are sufficient.
- Invoke an Atom to determine the subject of documents whose contents require
  interpretation.
- Invoke another Atom where a distinction between several plausible
  classifications is necessary.
- Construct a proposed directory structure.
- Detect naming collisions algorithmically.
- Present ambiguous classifications for review.
- Execute the approved filesystem operations and retain enough information to
  reverse them.

Perhaps the first implementation uses inference for most of the classification
work.

After inspecting the results, the programmer discovers that sixty percent of
the documents can be classified using existing metadata. Another substantial
fraction can be handled by a handful of regular expressions. Several categories
require only a very small local model. A genuinely difficult minority benefits
from a considerably more capable one.

The program becomes faster, cheaper, more predictable and easier to understand.

It may also become considerably more intelligent in the places where
intelligence actually matters, because the resources previously wasted on
trivial operations are now available for the difficult ones.

This is a familiar activity.

It is called optimization.

The arrival of semantic computation gives us an entirely new dimension along
which to perform it.

## Programming the inference itself

Once inference is an ordinary component of a program, there is also no
particular reason why the circumstances of its execution should remain static.

The values used to construct an inference request are themselves the results of
computations.

So are the amount of context available, the time remaining, the cost incurred
so far, the alternatives already considered and the information that has yet to
be obtained.

All of these can influence the subsequent execution of the program.

Consider a research procedure with a ten-minute time budget.

At the beginning, it may explore several competing explanations. As evidence
accumulates, it may identify contradictions and concentrate on resolving them.
With two minutes remaining, it may abandon low-priority lines of inquiry. With
thirty seconds remaining, it may begin assembling a provisional result from the
evidence already collected.

The program can consult the clock. It can calculate its remaining budget. It
can supply that information to an Atom. The result of that Atom can influence
the next iteration of the program.

An Atom may determine that another Atom requires additional context. It may
propose a different decomposition of a problem, formulate a question for a
subsequent operation or suggest different inference parameters, subject to
whatever constraints the programmer has established.

In other words, **a program can employ semantic computation to reason about the
conduct of its own semantic computations.**

There is considerable room for experimentation here.

What is particularly appealing is how ordinary much of the resulting code can
be.

A loop. A conditional. A few variables. A clock. A collection of functions.
Some of those functions happen to perform operations that would have been
considered ambitious artificial intelligence research projects a few years ago.

## What about agents?

There are situations in which specifying a procedure in advance is difficult,
uneconomical or simply undesirable.

Sometimes one really does want to delegate an undertaking to an autonomous
system, give it access to an appropriate set of capabilities and allow it to
work out how to achieve a result.

MagicELISP calls this kind of delegation a **Spell**.

Agents are an interesting and useful abstraction in their own right. They
occupy one end of a much larger spectrum of possible relationships between a
programmer and an inference engine.

A programmer may wish to exercise extremely fine-grained control over the
construction of an individual inference request, its sampling parameters and
the interpretation of its result. A few lines further down, the same programmer
may wish to invoke a sophisticated Molecule from a library without concerning
themselves with its implementation. Elsewhere, it may be perfectly reasonable
to delegate an entire investigation.

All three levels of abstraction can coexist within the same program.

More importantly, the appropriate level of abstraction may change over the
lifetime of the program.

Something that begins as an undertaking delegated to an agent may subsequently
become a well-understood procedure. That procedure can be implemented as a
Molecule. Individual semantic operations within the Molecule can be refined,
specialized or replaced with conventional algorithms as our understanding
improves.

A particularly interesting development process consequently becomes possible.

**Spell → Molecule → Atom → Algorithm**

Start with a description of what you would like to accomplish. Discover how it
can be accomplished. Express that knowledge in code. Retain inference wherever
it continues to provide genuine value.

There is no obligation to complete this progression. Some problems are
inherently semantic. Others are sufficiently infrequent that further
engineering would be a waste of time.

The point is that the programmer gets to decide.

## Why this puts programmers back in the driver's seat

There is a rather amusing paradox in developing MagicELISP.

State-of-the-art language models are already capable of writing quite
respectable Emacs Lisp. Ask one to implement a minor mode, manipulate a buffer,
define an interactive command or explain an unfamiliar macro and the results
can be remarkably good.

Ask the same model to write a *good MagicELISP program* and it will frequently
produce something quite awful.

Even when it has been supplied with the relevant documentation.

It may write a perfectly competent implementation of an elaborate heuristic
for a problem that a single semantic operation could solve. Alternatively, it
may place an entire procedure inside an enormous prompt, asking the model to
perform operations that Lisp could have performed faster, more reliably and
with considerably less ceremony.

It may ask a model to count things. To maintain state that should reside in a
variable. To reproduce text that is already available in a buffer. To perform
set operations. To remember decisions that the program could simply record. To
determine whether a deadline has passed when the machine possesses a perfectly
serviceable clock.

Or it may construct an elaborate miniature agent framework where two function
calls and a `while` loop would have sufficed.

The difficulty is rarely the Lisp syntax.

The difficulty is **knowing how to partition a problem between the different
kinds of computation now available to us**.

That requires an understanding of algorithms, data structures, interfaces,
state, invariants, failure modes, computational complexity and the peculiar
strengths and weaknesses of language models.

It requires knowing which information to supply, which information to withhold,
what can be verified independently, where uncertainty is acceptable and where
an incorrect answer would invalidate everything that follows.

It also requires the ability to recognize an elegant decomposition when one
presents itself.

Experienced programmers already possess a great deal of the intellectual
equipment necessary to do this. Once they become accustomed to the availability
of semantic computation, many of the appropriate abstractions begin to suggest
themselves quite naturally.

There is a certain irony in this.

The very technology that was supposed to make the ability to program obsolete
has given us an enormous new design space in which good programming judgment is
exceptionally valuable.

Vibe coding asks how much of the programmer's work can be delegated to a
language model.

MagicELISP asks **how much more a programmer can accomplish with a language
model as a programmable component of the machine.**

## Why Emacs Lisp?

Emacs is a particularly enjoyable place to explore these ideas.

It is a running, inspectable, programmable environment in which text,
functions, buffers, processes, commands and user interfaces are all immediately
accessible to the programmer.

One can define an operation, evaluate it, inspect its result, modify its
template, change its inputs and incorporate it into an existing application
without leaving the environment in which the operation is intended to be used.

A semantic selection can become a collection of buffer regions. A conceptual
relationship between two passages can become an ordinary cross-reference. A
natural-language condition can determine where a recorded keyboard macro should
be applied. An inference result can influence an existing Lisp function that
was written decades before the arrival of modern language models.

There is something particularly satisfying about combining a contemporary
frontier model with a few lines of Lisp and a keyboard macro.

Emacs also happens to be inhabited by a community of people who have spent a
considerable portion of their lives refusing to accept that somebody else
should determine what their computer is capable of doing.

That seems like an appropriate audience.

## A new generation of programming

It is entirely reasonable to point out that a sufficiently determined
programmer could implement all of this using an HTTP client, a JSON parser and
a collection of ordinary Lisp functions.

Of course.

A sufficiently determined programmer could also implement asynchronous
computation using callbacks, closures and an event loop.

The interesting question is what happens when a recurring pattern of
computation acquires a sufficiently convenient, recognizable and composable
representation that programmers begin to use it routinely.

The introduction of `async` and `await` did not invent asynchronous
computation. It changed the experience of writing asynchronous programs.

MagicELISP is an attempt to do something analogous for semantic computation,
with consequences that may ultimately extend considerably further.

If the transition from assembly to higher-level procedural languages allowed
programmers to express increasingly sophisticated algorithms without
specifying every machine instruction, and the rise of dynamic languages allowed
them to manipulate increasingly sophisticated data without implementing every
underlying representation, then the next major transition may allow programmers
to incorporate increasingly sophisticated judgments without first having to
discover an algorithm for each of them.

That would constitute a substantial expansion of what it means to write a
program.

We have acquired a machine capable of performing operations on meaning. We are
still learning how to express those operations, how to compose them, how to
inspect them, how to debug them and how to reason about programs that contain
them.

There are new idioms to discover, new abstractions to invent, new libraries to
write and an enormous number of previously impractical programs that have
suddenly become worth implementing.

The prospect of spending the next several decades exploring that territory
seems considerably more exciting than waiting for an autonomous agent to finish
writing our software.

**The machine has acquired a new kind of instruction.**

**Let's program it.**
