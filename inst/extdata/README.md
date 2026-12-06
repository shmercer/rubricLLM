# Offline example data

`example-responses.csv`, `example-rubric.csv` and `example-rubric.md`
are package-authored synthetic data under the
[rubricLLM MIT license](../../LICENSE.md). They contain invented text, no
student data, and no credentials. The two rubric files describe the same
rubric. Generate these three files with
[`data-raw/offline-example.R`](../../data-raw/offline-example.R).

`rubric-results-r.csv` is a synthetic normalized-results schema 1 fixture
from [JudgmentLLM's R export example](https://github.com/shmercer/judgmentllm/blob/2e1073becde390151d30232e93cce74d58a67822/examples/export_r.py),
version 0.1.0a3 at commit `2e1073becde390151d30232e93cce74d58a67822`.
It demonstrates result interpretation with the same response ID and category
scales. It was supplied independently of the sample response text. Its
original export bytes are preserved.

`rubric-results-partial-r.csv` contains the header and two `contract-partial`
rows from rubricLLM's local `tests/testthat/fixtures/assessment-contract-r.csv`
fixture, with LF line endings. JudgmentLLM's pinned export example writes
the corresponding export as `assessment_contract_rubric_r.csv`. The subset
preserves the synthetic grouped request's complete and invalid outcomes. It is distributed under the JudgmentLLM license below.

## JudgmentLLM license for the result fixtures

MIT License

Copyright (c) 2026 Sterett H. Mercer and contributors

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
