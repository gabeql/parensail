# Chats

Start a chat, go on with it later, and follow several.

`parensail` opens a chat in the current directory. A line that starts with `(` runs as Clojure in the REPL that the agent uses. Any other line is a message. `(help)` lists the functions that control Parensail.

Only a line you type, such as `(shell "git status")`, can run a command directly in your shell. It runs outside the sandbox with your permissions. Esc stops it. The agent sees the end of its output with your next message.

In your home directory or above, a chat works in a private scratch folder instead. Files there stay.

## Go on later

- `parensail resume` opens the latest chat of this directory, and `parensail resume ID` any chat.
- `parensail chats --saved` lists the saved chats of all directories. With `-C DIR`, it lists only those that started in this directory.
- In a chat, `(resume)` changes to another one and `(new-chat)` starts an empty one.

A resumed chat has its conversation, but not the definitions of the REPL and not its approvals.

Saved chats contain prompts and results as plain text on your computer. `--no-history` keeps a chat in memory only.

## Several chats

`parensail chats` shows all open chats, those that wait for you first. Enter shows a question. There `y` allows it once and `n` refuses it. `q` leaves. `parensail chats -C DIR` shows only the chats that work in exactly this directory, and asks no other chat.

`parensail status` prints what each open chat does as a line of JSON, with its title, its directory and the start of its question or last answer. `parensail status --brief` prints only `id`, `state`, `quietSeconds`, `jobs` (how many run in the background) and `waiting` (whether it waits for your answer). A number is `null` if the chat does not say it. `parensail status -C DIR` prints only the chats that work in exactly this directory, and asks no other chat. It also goes with `--brief`.

The tab of the terminal has the name of the chat, with a mark in front: `●` it works, `?` it needs you, `✓` it is done, `✗` it failed. The last two go away with your next key. A terminal that knows the [Program Status Protocol](https://www.superlogical.com/rex/docs/build/program-status) shows this in its own way instead.

When the terminal loses focus, Parensail can notify you if a turn finishes, fails, or needs your input. This requires focus reporting and OSC 9 support. You can turn off notifications in your terminal or system settings.

Open chats can send each other messages. Ask the agent for it.

## Files and images

Parensail uses OSC 8 for links to workspace files. Your terminal controls how links open.

`@src/file` or `@"a file.txt"` in a prompt attaches the start of up to four files of the workspace. Paste an image, or drag it into the terminal.

## Long work

A goal keeps the agent at work, turn after turn, until it is reached:

```
(goal "Replace the old parser" {:check "bin/test" :hours 8})
```

The agent says when it is reached, and then the check decides: a shell line that must end with 0, or a Clojure form that must be true. Without a check, its word counts. `(goal)` shows where it stands, as does the status line. Esc pauses, `(goal :resume)` goes on, and `(goal :clear)` forgets it. A goal stops after 50 turns unless you set `:turns`. It survives a restart. It changes no permission, so a question waits for you.

`(persist "8h" "goal")` works without you until the goal is reached or the time is over. What needs an answer from you does not run then.

When a chat gets long, a summary replaces its older messages for the model. `(compact)` does this now. Pass a string, as in `(compact "Keep the file names")`, to say what to keep. The full conversation stays saved, and `(recall "text")` searches it.
