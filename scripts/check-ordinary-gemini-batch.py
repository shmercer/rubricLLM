"""Run public installed R Gemini Batch using #244's existing synthetic wire.

Run with the installed backend Python: python this-file BACKEND_SOURCE LEGACY_NAMED_CONSOLE R_LIBRARY [DEPENDENCY_LIBRARY ...].
BACKEND_SOURCE is the exact archived #244 tree; R_LIBRARY contains installed
rubricLLM. No provider network or real credential is used.
"""
import json
import os
import runpy
import shlex
import subprocess
import sys
import tempfile
from pathlib import Path

backend = Path(sys.argv[1]).resolve()
legacy_console = Path(sys.argv[2]).resolve()
r_libraries = os.pathsep.join(str(Path(p).resolve()) for p in sys.argv[3:])
scripts = Path(__file__).resolve().parent
runpy.run_path(str(scripts / 'check-installed-backend.py'))['block_sockets'](allow_unix=True)
console = Path(sys.executable).with_name('judgmentllm')
sys.path.insert(0, str(backend))
from scripts.gemini_batch_fixture import Service  # noqa: E402

fixture = backend / 'scripts/gemini_batch_fixture.py'
expected = '0e52a4fee086a03a09e0cf7540124725cb0405d5280ab897a9f36206c483520b'
clean = {k: v for k, v in os.environ.items() if k in ('PATH', 'LANG', 'LC_ALL')}
with tempfile.TemporaryDirectory(prefix='rubric-gemini-r-') as directory:
    home = Path(directory)
    env = {**clean, 'HOME': str(home), 'R_LIBS_USER': r_libraries,
           'R_ENVIRON': '/dev/null', 'R_ENVIRON_USER': '/dev/null',
           'R_PROFILE': '/dev/null', 'R_PROFILE_USER': '/dev/null'}
    identity = subprocess.run([str(console), 'installed-identity', '--json'], env=env,
                              text=True, capture_output=True, check=True, timeout=30)
    assert json.loads(identity.stdout)['data']['package_payload_sha256'] == expected
    for model, grouping, interrupted in [
        ('gemini-3.5-flash-lite', 'independent', False),
        ('gemini-3.8-flash', 'grouped', False),
        ('gemini-3.5-flash-lite', 'independent', True),
        ('gemini-3.8-flash', 'grouped', 'lost_create'),
    ]:
        root = Path(tempfile.mkdtemp(prefix='case-', dir=home))
        service = Service(root)
        service.set('model', 'models/' + model)
        wrapper = root / 'console'
        wrapper.write_text('#!/bin/sh\nexec ' + ' '.join(map(shlex.quote, [
            sys.executable, str(fixture), 'configured-cli', str(root), str(console)
        ])) + ' "$@"\n', encoding='utf-8')
        wrapper.chmod(0o755)
        def r(script, *args):
            subprocess.run(['Rscript', '--vanilla', str(scripts / script), str(root),
                            str(wrapper), *args], env=env, check=True, timeout=120)
        if interrupted:
            service.set('configured_cut', 'lost_create' if interrupted == 'lost_create' else 'create')
        r('check-ordinary-gemini-interrupted.R' if interrupted else
          'check-ordinary-gemini-first.R', model, grouping)
        service.set('configured_cut', None)
        assert service.calls() == ['start', 'finalize', 'input', 'create']
        if interrupted == 'lost_create':
            before = service.calls()
            r('check-ordinary-gemini-lost.R')
            assert service.calls() == before and before.count('create') == 1
            print(f'{model}: uncertain create was not resent', flush=True)
            continue
        keys = service.get('keys')
        assert len(keys) == (2 if grouping == 'independent' else 1)
        output = []
        for i, key in enumerate(keys):
            traits = ['01', '02'] if grouping == 'grouped' else [['01'], ['02']][i]
            answer = {'scores': [{'trait_id': t, 'category_label': '01'} for t in traits]}
            output.append({'key': key, 'response': {
                'candidates': [{'finishReason': 'STOP', 'content': {'role': 'model',
                                'parts': [{'text': json.dumps(answer)}]}}],
                'modelVersion': model,
                'usageMetadata': {'promptTokenCount': 7, 'candidatesTokenCount': 3,
                                  'totalTokenCount': 10}}})
        service.set('result', ''.join(json.dumps(row) + '\n' for row in reversed(output)))
        before = service.calls()
        r('check-ordinary-gemini-wrong.R')
        assert service.calls() == before, 'wrong credential reached the transport'
        r('check-ordinary-gemini-collect.R', str(legacy_console))
        assert service.calls().count('create') == 1
        print(f'{model} {grouping} interrupted={interrupted}: original receipt, results, '
              'usage, progress and one create verified', flush=True)
