# MagicELISP

## The next great leap in programming happens at runtime.

Give a programmer the most powerful AI in the world. Let it write every line of an application. Compile it. Ship it.

Now pull the plug on the AI.

For an astonishing amount of the software we’re building today, **the application will never notice.**

We’ve figured out how to electrify the factory. Imagine what happens when we put a motor in the washing machine.

**MagicELISP brings inference into the language of the program itself.** It extends Emacs Lisp with a fundamental operation for the age of large language models. You can give a piece of judgment a name, pass it arguments, call it in the middle of a procedure, bind the result to a variable and carry on computing.

And once you can do that, you get to reconsider what a programmer has to know before shipping a program.

## It started with a file sorter.

In July 2025, the idea that grew into MagicELISP sounded like five minutes of shell scripting.

> Put the images in one folder, the text files in another, and everything else in the remainder.

Then came the question of what to do with a file in an unfamiliar format containing ASCII art.

A better file detector might tell you, with perfect accuracy, that the file contains plain text. Open it and you’re looking at a picture.

Where does it belong?

If you’re collecting illustrations for a book, the answer might be *images*. If you’re building a corpus of things people have done with a text terminal, it might be *text*. You could know every byte in the file and still be missing the decisive piece of information.

So you start writing exceptions. Soon you’re in the peculiar position of trying to anticipate the entire history of human ingenuity in the service of tidying up a directory with twenty files in it.

**What if you could write the rule in the language in which you actually understood it, and let the program consider the twenty files that turned up?**

There was a much bigger idea hiding in that directory.

## Assembly. C. Scripting languages. Now this.

One way to read the history of programming is to ask which decisions the programmer finally earned the right to put off.

In assembly language, you write for a particular instruction set. The machine is there in the source.

With C, you can write a procedure once and let a compiler work out how to realize it on each target. A processor that doesn’t exist yet might one day run your code.

Dynamic scripting languages made it wonderfully ordinary to leave more decisions until execution. Load a module. Inspect an object. Discover what it can do. Call a method whose implementation you’d never heard of when you wrote the script.

Now consider a decision we still routinely make the programmer settle in advance. *What counts as an image for the purposes of this particular job?*

**MagicELISP lets you defer a judgment about meaning until the moment the program has the evidence to make it.**

Imagine writing a utility to clean up a computer. Enumerating startup items is one problem. Working out which ones still serve a purpose for the person who owns the machine is quite another.

Five years from now, that utility might encounter a service released yesterday, installed by an application nobody had conceived of when the utility shipped. Given access to the relevant system information, it could read the service description, examine what installed it, compare its purpose with the owner’s preferences and explain why it might be worth disabling. The program can protect essential services and put the proposal in front of the owner.

C gave us a way to write software for machines that didn’t exist yet.

**MagicELISP is a bet that we can write software for situations we haven’t imagined yet.**

## The new primitive is an Atom.

An Atom gives one act of inference a name. Its template expresses the task. Named holes take values from the running program. Its tier tells the environment where to look for a suitable model. You choose the models and endpoints.

Suppose you’ve written a template called `where-it-belongs` with two holes, one for a filing rule and one for a sample of the file. Give it a name in Lisp.

```elisp
(magic-defatom suggest-folder
  :template "where-it-belongs"
  :tier "filing")
```

Now you can write an expression like this.

```elisp
(or (known-format-folder file)
    (suggest-folder :rule rule :sample (file-sample file)))
```

Here, the two file helpers are yours. If the first one knows the answer, Lisp’s ordinary `or` skips the inference entirely. Otherwise, the Atom returns a suggestion your code can check against the allowed folders.

Pass the result to another Atom. Or a parser. Or a predicate. Use it to decide which branch to take, which evidence to collect, whether to go around the loop again. You can even ask one Atom to recommend how much time or how many tokens to spend on the next call, then enforce the limits in Lisp.

A procedure that combines these operations is a **Molecule**. You already know how to write one if you know how to write a Lisp function.

A **Spell** goes one step further. It delegates an entire undertaking to an autonomous process under programmer-supplied goals, constraints and tools. Spells are the third level of MagicELISP and are being added to this repository. A programmer can start with a Spell, refine what it discovers into a Molecule, express individual steps as Atoms and replace recurring inference with conventional code.

A model can spend its entire career inside your program answering one question in one branch of one function. Or you can build an application in which hundreds of these calls cooperate. The language you use to orchestrate them is the one you’re already programming in.

Think of what `await` did for asynchronous programming. The network was already there. You could already send a request. The breakthrough was how easily you could express what should happen next, right there in the middle of the procedure.

MagicELISP makes the same wager on inference.

## May I ask May to move the May release?

Change May’s name to Maya.

You know exactly which three characters to replace. So does anyone who reads the sentence. Now try telling a search-and-replace command.

Here’s the heart of a MagicELISP command. It sends the matching paragraphs to your configured model and prepares an edit in the current buffer.

```elisp
(require 'magic-semantic-edit)
(require 'magic-edits)

(let ((names (magic-select-occurrences
              "Only when May is a person's name."
              (magic-objects-buffer) "May")))
  (magic-edit-plan
   (magic-fields names)
   (lambda (_) "Maya")))
```

With the right occurrence selected, you get this proposal.

> May I ask Maya to move the May release?

The model can misread the sentence. You can inspect the proposed change. Emacs can check the original text at the selected positions, make the literal edit and let you undo it.

The really interesting part happens halfway through the expression.

**You have a selection.**

And Emacs already knows a thousand things to do with selected text.

Or find every sentence in your meeting notes in which somebody undertook to do something. Save the reviewed sentences as `promises`. Find every sentence that mentions a deadline. Save those as `deadlines`.

Now subtract.

```elisp
(magic-difference (magic-layer "promises")
                  (magic-layer "deadlines"))
```

You’re looking at the selected commitments with no deadline marked in the same sentence. Change `magic-difference` to `magic-intersection` and you get the ones where the two selections overlap. Emacs is comparing ranges in a buffer. Neither operation needs another model call.

Somewhere between finding a person’s name and doing arithmetic on promises, it dawns on you what just happened.

**A distinction you made in English is now a value you can compute with in Lisp.**

## The program is finished. The next question hasn’t been invented yet.

Consider a movie quiz.

You know how to keep score. You know which films the player has seen. You have the source material, the rules, the difficulty curve and ten minutes on the clock.

A player types an answer.

> I think he recognized her at the station. Otherwise, why would he have bought two tickets?

You had a different interpretation in mind. The player has noticed something interesting. The best next question in the entire game might be the one that occurred to you just now.

*Then why did he leave the second ticket on the train?*

Where in the question bank were you going to put that?

With MagicELISP, you can write a procedure that looks up the relevant scenes, asks an Atom to assess the player’s argument against them, and uses the result to compose a follow-up. If the clock is running down, ask for a question the player can answer in five seconds. If the evidence is inconclusive, let the player challenge the premise.

The programmer wrote the rules of the game. The player, by playing it, helped invent a part of the game.

This is **partially specified software**. You can finish the program and deliberately leave parts of its behavior open to invention at runtime.

And those parts can grow in either direction.

If your file sorter keeps encountering the same unfamiliar format, you can study the calls, establish a reliable signature and replace a thousand future inferences with a few lines of Lisp.

The movie quiz could run for a hundred years and you’d still want it to invent the next question.

## Of course it starts in Emacs.

Emacs users have spent decades taking things most software treats as finished features and turning them back into material for programming.

A selection becomes input to a command. A sequence of keystrokes becomes a macro. A function you wrote for yourself ten minutes ago becomes part of the editor you’ll use for the next twenty years.

Record a keyboard macro that turns a line into a task. Then give it a condition. *Only on lines where somebody actually agreed to do something. Skip the wishes, the forecasts and the things they’ve already done.*

You recorded the verb. You described the condition. Together they make a program.

You can go to its definition. Inspect the template. See what the program is about to send. Follow a call through the trace. Change the model. Change the procedure. Evaluate it again while the problem is still sitting in the buffer in front of you.

## The generation that takes inference for granted

The most exciting prospect is what happens when inference gets cheap enough, fast enough and local enough that a teenager writing a throwaway script on a laptop can afford to be extravagant with it.

Imagine what goes into a ten-line script then. Imagine what goes into a standard library. Imagine which problems that generation will consider so trivial that it will never occur to them we once needed entire companies to solve them.

The great ambition of MagicELISP is to make inference as ordinary as arithmetic, as composable as a function call, and as much a part of everyday programming as reading a file.

One day, a programmer will put a question in the middle of a loop, use the answer to change what the loop does next, and be genuinely puzzled that anybody ever found this remarkable.

**That’s when we’ll know the revolution worked.**

Until then, open `*scratch*`.
