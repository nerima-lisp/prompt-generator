import hashlib
import json
import os
from pathlib import Path
import platform
import signal
import statistics
import subprocess
import sys
import tempfile
import time


def cases():
    example = Path('README.org').read_text().split('#+begin_src lisp\n', 1)[1].split('#+end_src', 1)[0]
    yield 'readme', {'skills/greeting/SKILL.lisp': example}
    for size in (1000, 2000, 4000, 8000):
        for label, tails in [('repeat', ('あ', 'いあ')), ('ascii', ('b', 'cb'))]:
            files = {'project.lisp': '(project :shared-phrase-chars 4)'}
            for name, tail in zip('ab', tails):
                body = 'a' * (size - len(tail)) + tail
                files[f'agents/{name}.lisp'] = f'(agent "{name}" :description "Text." "{body}")'
            yield f'{label}-{size}', files
    for count in (4, 8, 12):
        dimensions = ' '.join(f'(:d{i} :yes :no)' for i in range(count))
        yield f'rules-{count}', {
            'project.lisp': f'(project :actions (:push) :dimensions ({dimensions}))',
            'instructions/main.lisp': f'(instructions "main" (rule "all" :action :push :when ({dimensions}) :verdict :allow "Allow."))'}


def timeout(*_):
    raise TimeoutError


def measure(directory, files):
    directory.mkdir()
    for name, text in files.items():
        source = directory / 'src' / name
        source.parent.mkdir(parents=True, exist_ok=True)
        source.write_text(text, encoding='utf-8')
    times, peaks, hashes = [], [], set()
    for i in range(6):
        with tempfile.TemporaryFile() as log:
            start = time.monotonic()
            proc = subprocess.Popen([sys.argv[1], 'generate', 'src', f'out{i}'], cwd=directory,
                                    stdout=log, stderr=subprocess.STDOUT)
            signal.alarm(30)
            try:
                _, status, usage = os.wait4(proc.pid, 0)
            except TimeoutError:
                proc.kill()
                proc.wait()
                return {'timeout': True, 'completed': len(times)}
            finally:
                signal.alarm(0)
            proc.returncode = os.waitstatus_to_exitcode(status)
            elapsed = time.monotonic() - start
            log.seek(0)
            result = log.read()
            if proc.returncode or b'write ' not in result:
                raise RuntimeError(result[:500])
            digest = hashlib.sha256(result)
            output = directory / f'out{i}'
            for path in sorted(output.rglob('*')):
                if path.is_file():
                    digest.update(path.read_bytes())
            hashes.add(digest.hexdigest())
            if i:
                times.append(elapsed)
                peaks.append(usage.ru_maxrss)
    if len(hashes) != 1:
        raise ValueError('non-deterministic result')
    return dict(median=statistics.median(times), maximum=max(times), runs=len(times),
                peak_bytes=max(peaks) * (1 if sys.platform == 'darwin' else 1024), digest=hashes.pop())


signal.signal(signal.SIGALRM, timeout)
with tempfile.TemporaryDirectory() as tmp:
    measurements = {name: measure(Path(tmp) / name, files) for name, files in cases()}
print(json.dumps(dict(system=platform.system(), machine=platform.machine(), binary=sys.argv[1],
                      measurements=measurements), indent=2))
