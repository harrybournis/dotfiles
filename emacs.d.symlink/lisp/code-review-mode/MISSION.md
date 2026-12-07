# Code review Emacs mode

## Goal

The goal is to create an Emacs mode to improve the code review experience. I
need a diff mode that will offer a few enhancements to make it more easy to
navigate. I use the magit package to manage git. This new can be based in an
existing Emacs diff mode, or based on a magit diff mode, depending on which one
offers the best tradeoff between flexibility, ease of development and
maintainability. It can also use or not use external tools, like the git-delta
package if it makes sense.

Here are the features that i want to have.

MVP
- start a Diff of commits from magit, or open a single commit
- collapse-expand hunks/files just like in magit diff
- mark a hunk or file as "seen" which will keep it collapsed until i
  specifically expand it. If i choose to expand all hunks/files in the buffer
  they will not be affected and the will stay collapsed.
- use evil mode keybindings

Stretch goal
- Rearrange the order that files appear
- mark as file or hunk as "pinned" which will move it to the first place in the list
- Allow the option to view only the pinned ones seperately. this can be done in
  either an overlay or a different buffer, configurable by an option
- remember the state of the options above for the same commits, or commit range

Minor features:
- toggle line numbers (also have config option for show/hide)

## Make a plan 

Make an implementation plan for this package. Consider the implications of
reusing a dependency vs creating your own. Magit will keep being part of my
setup so that is an acceptable dependency. If any other dependency is needed,
present the positives and negatives of using it.

It does not have to be implemented in one go, so we can do iterations on it. I
have already outlined 3 possible iterations above, but it could also be broken
down further.
