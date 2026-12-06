# Third-party notices

This file inventories the third-party components in the `purust` compiler
distribution and reproduces the applicable license texts. It covers the
configuration pinned by `spago.lock`, `package-lock.json`, and
`bootstrap-sources.json`. Review and update it in the same change as those
inputs.

The npm `devDependencies` are build-time tools and are not redistributed in the
compiler bundle. The PureScript registry packages below are compiled into
`bin/purust.js` and the native compiler binary.

## Primary components

| Component | License | Copyright |
| --- | --- | --- |
| `purust` | MIT | Copyright (c) 2026 0x1 |
| `mu` (embedded PureScript TAST micro-compiler) | MIT | Copyright (c) 2026 0x1 |
| PureScript compiler fork (TAST / `tcorefn`) | BSD-3-Clause | Copyright (c) 2013-17 Phil Freeman, (c) 2014-2017 Gary Burgess, and other contributors |
| `purescript-backend-optimizer` fork | MIT | Copyright (c) 2022 Arista Networks, Inc. |
| `purust-*` Rust library ports | MIT / BSD-3-Clause / Apache-2.0 | Pinned in `bootstrap-sources.json`; upstream copyright notices retained in each repository |

## Bundled PureScript packages

Registry versions below describe the JavaScript build (`spago.lock`). Native
bootstrap library revisions are recorded in `bootstrap-sources.json`.

| Package | License | Copyright notice |
| --- | --- | --- |
| `aff` | Apache-2.0 | See upstream package for copyright notices |
| `argonaut-codecs` | MIT | Copyright (c) 2020 PureScript Contrib |
| `argonaut-core` | MIT | Copyright (c) 2015 PureScript Contrib |
| `arrays` | BSD-3-Clause | Copyright 2018 PureScript |
| `assert` | BSD-3-Clause | Copyright 2018 PureScript |
| `avar` | Apache-2.0 | Nathan Faubion <nathan@n-son.com> |
| `bifunctors` | BSD-3-Clause | Copyright 2018 PureScript |
| `console` | BSD-3-Clause | Copyright 2018 PureScript |
| `control` | BSD-3-Clause | Copyright 2018 PureScript |
| `datetime` | BSD-3-Clause | Copyright 2018 PureScript |
| `effect` | BSD-3-Clause | Copyright 2018 PureScript |
| `either` | BSD-3-Clause | Copyright 2018 PureScript |
| `enums` | BSD-3-Clause | Copyright 2018 PureScript |
| `exceptions` | BSD-3-Clause | Copyright 2018 PureScript |
| `foldable-traversable` | BSD-3-Clause | Copyright 2018 PureScript |
| `foreign-object` | BSD-3-Clause | Copyright 2018 PureScript |
| `functions` | BSD-3-Clause | Copyright 2018 PureScript |
| `integers` | BSD-3-Clause | Copyright 2018 PureScript |
| `lists` | BSD-3-Clause | Copyright 2018 PureScript |
| `maybe` | BSD-3-Clause | Copyright 2018 PureScript |
| `newtype` | BSD-3-Clause | Copyright 2018 PureScript |
| `node-buffer` | MIT | Copyright (c) 2014-2016 PureScript |
| `node-fs` | MIT | Copyright (c) 2014-2015 PureScript |
| `node-path` | MIT | Copyright (c) 2014 PureScript |
| `node-process` | MIT | Copyright (c) 2015 PureScript |
| `numbers` | BSD-3-Clause | Copyright 2016-2022 PureScript |
| `ordered-collections` | BSD-3-Clause | Copyright 2018 PureScript |
| `parallel` | BSD-3-Clause | Copyright 2018 PureScript |
| `partial` | BSD-3-Clause | Copyright 2018 PureScript |
| `prelude` | BSD-3-Clause | Copyright 2018 PureScript |
| `refs` | BSD-3-Clause | Copyright 2018 PureScript |
| `safe-coerce` | BSD-3-Clause | Copyright 2018-2019 PureScript |
| `st` | BSD-3-Clause | Copyright 2018 PureScript |
| `strings` | BSD-3-Clause | Copyright 2018 PureScript |
| `tailrec` | BSD-3-Clause | Copyright 2018 PureScript |
| `transformers` | BSD-3-Clause | Copyright 2018 PureScript |
| `tuples` | BSD-3-Clause | Copyright 2018 PureScript |
| `unfoldable` | BSD-3-Clause | Copyright 2018 PureScript |
| `unsafe-coerce` | BSD-3-Clause | Copyright 2018 PureScript |

## MIT License

Applies to every component marked MIT above, with its corresponding copyright notice.

```text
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
```

## BSD-3-Clause License

Applies to every component marked BSD-3-Clause above, with its corresponding copyright notice.

```text
Redistribution and use in source and binary forms, with or without modification,
are permitted provided that the following conditions are met:

1. Redistributions of source code must retain the above copyright notice, this
list of conditions and the following disclaimer.

2. Redistributions in binary form must reproduce the above copyright notice,
this list of conditions and the following disclaimer in the documentation and/or
other materials provided with the distribution.

3. Neither the name of the copyright holder nor the names of its contributors
may be used to endorse or promote products derived from this software without
specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR
ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
(INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON
ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
```

## Apache License 2.0

Applies to every component marked Apache-2.0 above. Full text is available at
<https://www.apache.org/licenses/LICENSE-2.0>.
