# GIT gui

This is plattform independand GIT gui that tries to look as close as possible to the Tortoise GIT toolchain.
Precomiled executables for Windows and Linux can be downloaded from the latest [release](https://github.com/PascalCorpsman/mini_projects/releases/tag/latest), don't forget to rename appropriately.

## ! Attention !
* This is a work in Progress project
* As the aim is to "look" as close as possible to Tortoise GIT, this does not mean, that the functionality is the same (or complete).

### Whats the goal of this gui if it is not a fully working toolchain ?

The main goal is to provide the same look and feel like the Tortoise GIT toolchain, but available on all Plattforms Lazarus can compile to (tested only in Windows and Linux Mint). As there is not the goal to have a 100% functionality some experienced user may miss features. Beginners or at least typically usecases should be happy with the available features. These features are:

 - ADD: add files to staging area
 - Commit: write and edit commit messages (including ament, exluding submodules)
 - Show Log: show the last commit messages
 - Pull: pull the actual branch of a already cloned repository
 - Push: push the actual branch to a remot repository

Also included:

 - Installation guide / scripts for Linux Mint Mate

Additional features:

All dialogs have a additional "Options" button, which will give access to some repository settings (keep in mind if you want to edit the system settings you need to be root).

Following the preview of the different tools:

## Git add

Add files which are given as parameters to the actual repositories staging area

![](add_preview.png)

Capabilities:

Call from within a GIT repository and pass one ore more files / folders, they will be added to the staging area of the repository.

## Git commit

Enter your commit text, select which files should be committed

![](commit_preview.png)

Capabilities:
- add files
- revert
- add to ignore list
- explore to
- amend last commit (only text, not files)
- commit only the checked files, everything else stays as it is
- merge conflicts are shown as "Conflicted", check them if they are resolved
- Commit & Push, ReCommit (commit and stay open for the next one)
- Ctrl + Enter = Commit

## Git Show log

Browse through your commit history

![](log_preview.png)

Capabilities:
- see what was changes on a specific commit hash
- create branches and tags, switch between them

## Git pull

Pull the actual branch of a repository

![](pull_preview.png)

Capabilities:

- select remote (or URL) and remote branch
- squash, fast forward, commit, tags and prune options

All disabled elements are only "dummy" and not working.

## Git push

Push the actual commits of a repository

![](push_preview.png)

Capabilities:

- select local and remote branch, or push all branches
- select remote (or URL)
- force, force with lease, include tags, set upstream, recurse submodules, push option

All disabled elements are only "dummy" and not working.