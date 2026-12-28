"""Compile the pinned v8 counter probe and v9 command fixture into native tests."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile

consensus = Path(sys.argv[1]).resolve()
windows = (consensus / 'standard/counts-v8.txt').read_text().strip().splitlines()
scripts = json.loads((consensus / 'experiments/standing/observer.json').read_text())['scripts']
scripts = [dict(s, mode=mode) for s in scripts for mode in ('plain', 'capture', 'span')]
setup = """g <- group
h <- group
branch <- cell "branch" True
x <- cell "left-input" (2::Int)
y <- cell "right-input" (2::Int)
pick <- thunk "pick-input" () $ \\_ -> get branch >>= \\b -> get (if b then x else y)
lhs <- thunk "left-root" () $ \\_ -> (+1) <$> force pick
rhs <- thunk "right-root" () $ \\_ -> (*2) <$> force pick"""
parity = """x <- cell "x" (0::Int)
p <- thunk "parity" x $ \\c -> flip mod 2 <$> get c
outer <- thunk "outer" p force"""
names = {'left-input': 'x', 'right-input': 'y', 'branch': 'branch',
         'left-root': 'lhs', 'right-root': 'rhs'}
put = 'put {x} {v}'
force = 'force {r} >>= expect {v}'
check = 'countsV8 >>= expect {row}'


def probe():
    yield parity
    for edits, answer, row in zip([[], [2], [], [], [3], [4, 3]],
                                   [0, None, 0, 0, 1, 1], windows, strict=True):
        for v in edits:
            yield put.format(x='x', v=v)
        if answer is not None:
            yield force.format(r='outer', v=answer)
        yield check.format(row='[' + ','.join(row.split()) + ']')
        yield 'resetStats'


def replay(script, auto):
    yield setup
    for index, step in enumerate(script['steps']):
        op, *args = step['command']
        demands = step['demands']
        timed = op == 'stabilize' and script['mode'] == 'span'
        if timed:
            g = args[0]
            yield f'timed "{g}" $ do'
        prefix = '    ' if timed else ''
        if op == 'put':
            key, v = args
            yield put.format(x=names[key], v=str(v))
        elif not auto or op == 'force':
            for root, v in demands:
                yield prefix + force.format(r=names[root], v=v)
        elif op == 'observe':
            g, h, root = args
            r = names[root]
            yield f'{h} <- observe {g} {r}'
        elif op == 'release':
            h, = args
            yield f'release {h}'
        elif op == 'value':
            h, = args
            if step['error'] == 'released':
                yield prefix + f'value {h} >>= expect Nothing'
            else:
                v = demands[0][1]
                yield f'value {h} >>= expect (Just {v})'
        elif op == 'stabilize':
            g, = args
            yield prefix + f'stabilize {g}'
        else:
            raise ValueError(step)
        if timed:
            yield '    pure ()'
            yield 'pure ()'
        if demands and script['mode'] == 'capture':
            r = names[demands[-1][0]]
            yield f'_ <- checkpoint {r}'
        yield f'row{index} <- countsV8'


header = r"""import Adapton
import Control.Monad (unless)

expect :: (Eq a, Show a) => a -> a -> A ()
expect want got = unless (want == got) (error (show (want,got)))

main :: IO ()
main = do
"""
from textwrap import indent
source = header
for mode in ('History', 'Performance'):
    source += f'  case fst (run {mode} (do\n' + indent('\n'.join(probe()),'      ') + '\n      )) of () -> pure ()\n'
source += '  case fst (run Timing (do\n' + indent(parity + '\nforce outer >>= expect 0\ncountsV8 >>= expect (replicate 10 0)', '      ') + '\n      )) of () -> pure ()\n'
for i, script in enumerate(scripts):
    for auto in (False, True):
        source += f'  let run{i}{auto} = run History $ do\n' + indent('\n'.join(replay(script, auto)), '        ')
        rows = ','.join(f'row{j}' for j in range(len(script['steps'])))
        source += f'\n        pure [{rows}]\n'
    source += f'  unless (run{i}False == run{i}True) (error "Standing mismatch")\n'
with tempfile.TemporaryDirectory(dir='.') as tmp:
    path = Path(tmp) / 'main.hs'
    path.write_text(source)
    subprocess.run(['runghc','-isrc',path], check=True)
