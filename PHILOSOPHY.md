# The Missing Predicate

*Semantic computation in Emacs*

Emacs can move forward a word, a sentence or a paragraph. Suppose it could
move forward a promise.

Give it a prefix argument of three and it could skip ahead three promises.
Narrow a buffer of correspondence to the month of October and it would find
the promises made in October. Define the inverse motion and one could move
back and forth between them, perhaps to establish which of two people first
undertook to do something about the leaking roof.

An Emacs Lisp programmer can already see most of the implementation. There is
one conspicuous omission.

*What constitutes a promise?*

“It’ll be fixed by Friday” is a prediction from a neighbor who knows the
builder’s schedule. In a reply from the builder, the same words may settle a
dispute over when the work is due. A change of speaker can turn a forecast
into an undertaking without disturbing a single character of the sentence.

The distinction is easy to express in a comment. Move it one line down, into
the condition of an `if`, and it becomes a research problem.

Much of the software we have never written is missing a predicate like this.

## The machine a language gives its programmer

In 1957, John Backus and his colleagues described a curious stage in the
operation of the [FORTRAN compiler][fortran]. Halfway through compilation, the
translator had constructed a program for a computer with as many index
registers as the calculation required. The computer on which the program was
to run, the IBM 704, had three.

The remaining stages of the compiler had to reconcile the two machines.

Much of the history of programming languages is contained in that small
discrepancy. A language lets a programmer write for a more accommodating
machine than the one available. Someone still had to understand the three
registers of the 704 intimately. The achievement was to make that
understanding available to every scientist who wrote an array subscript.

A more recent example concerns the order in which statements appear on a page.
Consider a loop that requests a document, examines the reply and uses a link
in it to request the next document. If the thread must remain free while a
request is outstanding, the programmer can arrange for a callback to resume
the work. In a long procedure, the business of remembering where to resume,
with which values, and under whose exception handler can determine the shape
of the entire program.

With `async` and [`await`][await], the examination of the reply can once again
go on the line following the request. The loop can enclose both lines. An
exception handler can enclose the loop.

It is easy to underestimate a language feature whose most visible
accomplishment is to give the programmer back the use of the next line. A
great deal of what the programmer already knows about organizing a computation
is useful again on the far side of a suspension.

What would it mean to do the same for judgment?

## The cost of asking a new question

Software has long been able to recognize handwriting, sort mail and classify
documents. For much of that history, each new distinction worth teaching a
computer had to justify a substantial investment in its own right. A mail
service could afford to develop a good spam filter. A person reading an old
correspondence about a leaking roof could hardly afford to develop a good
promise detector.

A general language model changes the economics of that second undertaking. The
reader can describe the distinction, supply the correspondence and try the
operation. If the search also turns up promises made by third parties, the
reader can refine the criterion in a sentence.

The important quantity here is the cost of introducing a *new* operation. A
distinction of interest to one person, in one buffer, for the next ten minutes
can be worth programming.

When a language model writes a program, its intelligence is brought to bear on
the circumstances known to the programmer. There is a second occasion on which
that intelligence would be welcome. The command itself can call upon it when
the correspondence is open and the evidence is at hand. A private convention
between the two writers may decide the meaning of a sentence. They may have
arrived at that convention years after the command was written.

MagicELISP makes this second use of intelligence an ordinary part of
programming in Emacs Lisp. A programmer can specify the procedure in detail
while deliberately leaving certain questions of interpretation open until
execution. In this sense the program is **partially specified**.

For the author of an Emacs command, the practical test is whether such a
judgment can take its place among the operations already at hand. What, for
instance, should the search return?

## Where the answer lives

Here is a first approximation. For a buffer of correspondence, take the
paragraph as the unit of consideration and ask which paragraphs contain an
undertaking by the writer.

```elisp
(require 'magic-occur)

(defun commitment-markers ()
  "Return markers at paragraphs judged to contain an undertaking."
  (let ((paragraphs (magic-buffer-paragraphs)))
    (when paragraphs
      (mapcar #'magic-object-value
              (magic-filter
               (magic-assess
                "Does the writer undertake to do something here?
                 Exclude predictions and promises merely quoted."
                paragraphs))))))
```

With a decision model configured, `magic-assess` submits the paragraphs
together for assessment. Emacs retains the original objects. The filter
selects among them in buffer order, and the function returns a list of
ordinary Emacs markers.

**The answer to a question about meaning has acquired a position in the
editor.**

A quotation would have left us with a second search to perform. In a mail
thread the same sentence may appear half a dozen times, once in the original
message and again in the replies. A marker identifies a particular occurrence.
Emacs already knows how to follow it, compare its position with point and keep
track of it as text is inserted before it.

The two words in *next promise* divide the work rather neatly. *Promise* calls
for an act of interpretation. *Next* calls for a comparison of integers. The
most unambiguous promise in the entire correspondence may lie thirty pages
ahead. The reader asked for the next one.

Once the assessment has been made, the reader can move among the passages,
mark them and return to them without further inference. Someone who has
written a command that accepts a list of markers has already written a
potential extension to this program.

There is also a limit to what a marker can preserve. Change “I will pay for
the repairs” to “I hope I can pay for the repairs” and the marker can still be
in exactly the right place. The judgment that put it there may now be exactly
wrong.

## The limits of the analogy

The FORTRAN compiler was free to choose a register and obliged to preserve
the calculation. A reader asked to distinguish an undertaking from a
prediction enjoys a different kind of discretion. Two conscientious readers
may disagree. A model may simply be mistaken.

Consider the defects of the little function above. A paragraph may contain two
promises. A reply consisting of “Agreed” may contain one whose entire
substance lies in an earlier message. The message headers that identify the
speaker may have fallen outside the part of the buffer we chose to examine.

A model might interpret every word it receives impeccably and the program
would still miss the promise. The programmer chose the paragraph.

A better implementation could follow reply links, distinguish quoted matter
from new material, ask which earlier proposal an assent refers to, and return
a pair of source locations. Emacs could then display the proposal and its
acceptance in adjoining windows. The user could dispute the connection,
correct it or follow it further.

The programmer has a new set of choices to make. Which evidence should be
available to a judgment? Which distinctions deserve separate inquiries? What
should an answer authorize the program to do? The standard of evidence
appropriate for moving point may be wholly inadequate for entering a deadline
in somebody else’s calendar.

The more discretion a program gives a model, the more valuable precise
control over the surrounding computation becomes.

## Two readings of a program

In MagicELISP, an *Atom* gives a name and a calling convention to one language
model operation. A procedure that combines such operations is a *Molecule*.
Lisp supplies the means of composition. Once a macro has introduced a new kind
of function definition, the functions it defines can be passed as arguments,
stored in variables and called by code that predates the macro. In Lisp, a
library is a perfectly natural way to distribute a language extension.

An Atom also has a part that a reader tracing function calls can easily
overlook. Suppose its instructions once asked for commitments made by the
writer. A revision asks for commitments made on behalf of the writer’s
organization. The Lisp may be identical in both versions. A review confined to
the Lisp would miss the entire change.

That is one reason to treat prose as source in its own right. A MagicELISP
template consists of literal Text and named Holes. In a worksheet, the author
can write out a concrete case, select the passage that should vary, and turn
the region into a Hole. From then on the caller can supply that passage as an
argument. Text pasted into the document remains literal, even if it happens to
contain the characters used to display a Hole.

In a programmable editor, selecting a region can be an act of syntax.

The result admits two useful readings. Follow the Lisp and one can see how a
thread was assembled, which passages were selected and where the markers came
from. Read the instructions and the passages supplied to a particular
invocation and one can examine the case that was put to the model. A
programmer and a person familiar with the correspondence may each be able to
diagnose an error invisible to the other.

A language ought to let people read a program at the level at which they have
something to contribute.

## Beyond the missing predicate

In the search command, the programmer knew the procedure in advance
and left a single judgment open. What happens when the judgment
determines which procedure to try next?

Imagine a student working through a chapter on lexical scope in an Org buffer.
Asked to explain a closure, the student writes that it remembers the value a
variable had when the closure was created. A tutor might take the word *value*
as an invitation to try an experiment.

With lexical binding enabled, what does this expression return?

```elisp
(let ((x 10))
  (let ((read-x (lambda () x)))
    (setq x 20)
    (let ((x 30))
      (funcall read-x))))
```

A snapshot of the value would give 10. Looking up the variable in the caller’s
environment would give 30. Emacs returns 20. The closure retained access to
the original binding, whose value has since changed.

The pedagogical achievement lies in hearing a possible misconception in the
word *value* and devising a single expression on which three plausible
accounts of a closure disagree.

Even “20” leaves the tutor with something to do. If the student’s reason is
that a function always sees the most recent assignment, a good next move is to
put `(setq x 40)` inside the innermost `let`, just before the call. Now that
explanation predicts 40. The closure still returns 20.

The Lisp evaluator can settle each experiment. Deciding which experiment to
conduct next depends on what the student makes of the last one. The better the
tutor, the more often it may have occasion to exercise judgment.

An application of this kind can remain partially specified for its entire
useful life. Its capacity to respond to an explanation its author never
anticipated is precisely what makes it worth writing.

## A language of one’s own

The enduring ambition of [Emacs][emacs] is that the people who use an editor
should be able to extend the language in which they work. A command can begin
as a few lines evaluated in a buffer. It can acquire a key, become a habit,
find its way into a package and eventually seem so natural that its absence on
another machine comes as a surprise.

The cost and availability of inference will help determine how far semantic
computation enters that tradition. An operation that takes half a minute and
sends a document off the machine demands deliberation. One that runs cheaply
and locally in a fraction of a second invites experimentation on the scale of
a predicate, a motion or a key binding.

The early compilers allowed programmers to write for a machine more generous
than the one on the desk. MagicELISP proposes a similar act of imagination.
What would people write for a computer on which the interpretation of meaning
was an ordinary computational resource?

Emacs affords an unusually direct way to find out. The person who first wishes
to move to the next promise is already sitting in the environment in which the
command can be written. The correspondence is open. The first difficult case
is under the cursor.

[fortran]: https://softwarepreservation.computerhistory.org/FORTRAN/paper/BackusEtAl-FortranAutomaticCodingSystem-1957.pdf
[await]: https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/operators/await
[emacs]: https://dspace.mit.edu/entities/publication/829453fa-9926-4acf-ac22-20deb49fd46a
