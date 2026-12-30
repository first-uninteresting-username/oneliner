{- | Format scripts, then run both versions and compare what they do. Every
POSIX shell that is installed gets a turn, because they disagree on details.
-}
module Main where

import Control.Monad (filterM, unless)
import Data.Maybe (isJust)
import Oneliner (oneline)
import System.Directory (findExecutable)
import System.Exit (exitFailure)
import System.Process (readProcessWithExitCode)

main :: IO ()
main = do
    shells <- filterM (fmap isJust . findExecutable . head') [["sh"], ["dash"], ["busybox", "sh"]]
    putStrLn $ "shells: " ++ show (map unwords shells)
    results <-
        sequence $
            [sameBehavior shell name script | shell <- shells, (name, script) <- behaviors]
                ++ [pure $ outputs name script expected | (name, script, expected) <- exact]
                ++ [pure $ rejects name script | (name, script) <- rejected]
    let failures = concat results
    mapM_ putStrLn failures
    putStrLn $ show (length results - length failures) ++ " of " ++ show (length results) ++ " passed"
    unless (null failures) exitFailure
  where
    head' = foldr const ""

sameBehavior :: [String] -> String -> String -> IO [String]
sameBehavior shell name script = case oneline script of
    Left err -> pure [name ++ ": " ++ err]
    Right output -> do
        before <- run script
        after <- run output
        pure $
            [name ++ ": more than one line" | '\n' `elem` output]
                ++ [name ++ ": not stable" | oneline output /= Right output]
                ++ [ unwords shell ++ ": " ++ name ++ ": " ++ show before ++ " became " ++ show after ++ "\n  " ++ output
                   | before /= after
                   ]
  where
    run text = readProcessWithExitCode "env" (shell ++ ["-c", text, "script", "one", "two words"]) "input\n"

outputs :: String -> String -> String -> [String]
outputs name script expected =
    [name ++ ": expected " ++ show expected ++ " but got " ++ show actual | actual /= Right expected]
  where
    actual = oneline script

rejects :: String -> String -> [String]
rejects name script = either (const []) (\output -> [name ++ ": accepted as " ++ output]) $ oneline script

exact :: [(String, String, String)]
exact =
    [ ("empty", "", "")
    , ("only comments", "#!/bin/sh\n# nothing\n", "")
    , ("shebang and comments", "#!/bin/sh\n# hi\necho a # b\necho '# c'\n", "echo a; echo '# c'")
    , ("if", "if a\nthen\n  b\nelif c; then d\nelse\n  e\nfi\n", "if a; then b; elif c; then d; else e; fi")
    , ("loops", "while a\ndo\n\tb &\ndone\nuntil c; do d; done", "while a; do b & done; until c; do d; done")
    , ("case", "case $x in\n  a | b)\n    c\n    ;;\n  (d) e & ;;\n  *) ;;\nesac", "case $x in a|b) c;; d) e & ;; *) ;; esac")
    , ("function", "f()\n{\n  a\n  b\n}\n", "f() { a; b; }")
    , ("nested subshells", "( (a); b )\nx=$( (a) )", "( (a); b); x=$( (a))")
    , ("continuations", "a \\\n  -b \\\n  c &&\n  d |\n  e", "a -b c && d | e")
    , ("positional loop", "for x\ndo a; done\nfor y in\ndo b; done", "for x; do a; done; for y in; do b; done")
    , ("alias suppression", "\\ls\n\\\nls", "\\ls; ls")
    , ("backticks", "a `b \\`c\\``", "a $(b $(c))")
    , ("test", "[ a = b \\\n  -o \"$c\" ]", "[ a = b -o \"$c\" ]")
    , ("redirections", "a >b 2>&1 <c\n>d\n{ e; } 2>>f", "a >b 2>&1 <c; >d; { e; } 2>>f")
    ]

rejected :: [(String, String)]
rejected =
    [ ("unfinished if", "if a; then b")
    , ("stray keyword", "a\ndone\nb")
    , ("hidden stray keyword", "# shellcheck disable=all\na\ndone\nb")
    , ("array", "a=(b c)")
    , ("double brackets", "[[ a ]]")
    , ("process substitution", "a <(b)")
    , ("here-string", "a <<< b")
    , ("function keyword", "function a { b; }")
    , ("both streams", "a &> b")
    , ("append", "a+=b")
    , ("other language", "#!/usr/bin/python3\nprint(1)")
    ]

behaviors :: [(String, String)]
behaviors =
    [ ("single quotes", "printf '%s|' 'a\n  b\n' 'it'\\''s\n'")
    , ("double quotes", "x=1\nprintf '%s|' \"a $x\n  \\\"b\\\" \\\\\n\" \"c\\\nd\"")
    , ("odd backslashes", "printf '%s|' 'a\\\nb' \"a\\\\\nb\" a\\ b \\\\ \\\"")
    , ("newline in assignment", "x='a\nb' y=\"c\nd\"\nprintf '%s|' \"$x\" \"$y\"")
    , ("newline in pattern", "x='a\nb'\ncase $x in\n'a\nb') echo yes ;;\nesac")
    , ("default value", "printf '%s|' \"${x:-a\n'b\nc'}\" ${x:-d\ne} ${x:-'f\ng'}")
    , ("prefix removal", "x='a\nb'\nprintf '%s|' \"${x#'a\n'}\" \"${x%\nb}\" \"${x#a\n}\" ${#x}")
    , ("quoted loop", "for x in 'a\nb' c; do printf '%s|' \"$x\"; done")
    , ("positional loops", "for x\ndo echo \"$x\"; done\nfor y in; do echo \"$y\"; done\nfor in in a; do echo $in; done")
    , ("here-document", "x=1\ncat <<EOF\n$x \"quoted\" 'it' \\$x\n\ttab `echo b` $(echo c\necho d)\nEOF\necho after")
    , ("quoted here-document", "cat <<'EOF'\n$x \\ ` it's\nEOF\ncat <<\\END\n$y\nEND\ncat <<\"A B\"\n$z\nA B")
    , ("tabbed here-document", "if :; then\n\tcat <<-EOF\n\t\ta\n\tb\n\tEOF\nfi")
    , ("empty here-document", "cat <<EOF\nEOF\ncat <<'EOF'\nEOF\necho x")
    , ("dash delimiter", "cat << -E\na\n-E")
    , ("continued here-document", "cat <<EOF\na\\\nb\\\\\nc\nEOF")
    , ("two here-documents", "cat <<A - 3<<B; cat <<C\na\nA\nb\nB\nc\nC")
    , ("here-document pipeline", "cat <<EOF | tr a-z A-Z && echo ok\nabc\nEOF")
    , ("here-document sets variables", "while read -r x; do last=$x; done <<EOF\na\nb\nEOF\necho \"$last\"")
    , ("nested here-documents", "while read -r x; do\n  cat <<IN\n[$x]\n'\nIN\ndone <<OUT\na\nb\nOUT")
    , ("here-document in function", "f() {\n  cat <<EOF\n$1 $#\nEOF\n}\nf a b; f \"$@\"")
    , ("here-document after a failure", "false\ncat <<EOF\n$?\nEOF")
    , ("here-document in substitution", "x=$(cat <<EOF\na 'b' \"c\"\nEOF\n)\necho \"$x\" \"$(cat <<'EOF'\n$d\nEOF\n)\"")
    , ("here-document and return", "f() { while read -r x; do return 3; done <<EOF\na\nEOF\n}\nf\necho $?")
    , ("substitution", "x=$(\n  # comment )\n  echo a\n  echo b\n)\necho \"$x\" \"$(echo 'c\nd')\"")
    , ("backticks", "echo `echo a\necho \\`echo b\\`` \"`echo \\\"c  d\\\"`\" `echo '\\$x'`")
    , ("arithmetic", "x=2\necho $((x *\n  (3 + \\\n 1) )) \"$(( $(echo 1\n) + ${y:-2} ))\" $((x > 1 ? 5 : 6))")
    , ("background", "{ echo a & wait; }\n(echo b &\nwait)\nif :; then echo c & fi\nwait")
    , ("lists", "false && echo a || echo b\n! false && echo c\n! echo d | grep -q x; echo $?")
    , ("exit status", "(exit 3)\necho $?\nexit 4")
    , ("standard input", "read -r x\necho \"$x\"")
    , ("strict mode", "set -eu\nx='a\nb'\necho \"$x\"\nfalse\necho no")
    , ("globs", "case a-b in [!x]-[[:alpha:]]) echo ok;; esac\necho /et[c] '*' {a,b}~")
    , ("tests", "if [ -n \"$1\" ] && [ \\( a = a \\) -a ! b = c ] && [ ! -e /nope ]; then echo ok; fi")
    , ("keywords as words", "echo if then { } ! done\ncase esac in (esac) echo a;; if|fi) echo b; esac")
    , ("tabs and unicode", "\tprintf '%s|'\t'żółć\n\t'\t\"→\n\"\ta# # c")
    , ("eval and trap", "trap 'echo bye\necho now' EXIT\neval 'echo a\necho b'")
    , ("used variable name", "_nl=x\necho \"$_nl\n\"")
    , ("function redirect", "f() { cat; } <<EOF\nbody $1\nEOF\nf a\nf b")
    , ("descriptors", "exec 3>&1\necho a >&3 2>/dev/null\nexec 3>&-\nx=1\necho b 1>&\"$x\"")
    , ("dollar edge cases", "echo a$ \"$\" $1x ${1}x \"$*\" $# $$x | sed 's/[0-9]*x$//'")
    ]
