#
# Licensed to the Apache Software Foundation (ASF) under one
# or more contributor license agreements. See the NOTICE file
# distributed with this work for additional information
# regarding copyright ownership. The ASF licenses this file
# to you under the Apache License, Version 2.0 (the
# "License"); you may not use this file except in compliance
# with the License. You may obtain a copy of the License at
#
#   http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing,
# software distributed under the License is distributed on an
# "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
# KIND, either express or implied. See the License for the
# specific language governing permissions and limitations
# under the License.
#

import os
from pathlib import Path
import sys
import tempfile
import unittest

from . import TestDispatcher


@unittest.skipUnless(os.name == 'posix', 'Crossrunner uses POSIX process groups')
class TestClientRetries(unittest.TestCase):
    def test_retry_connection_refused_only_until_success(self):
        with tempfile.TemporaryDirectory(dir=os.getcwd()) as directory:
            Path(directory, 'client.py').write_text("""
with open('attempts', 'a') as attempts:
    attempts.write('x')
    attempt = attempts.tell()
if attempt <= 2:
    print('Connection refused')
if attempt == 1:
    raise SystemExit(1)
""")
            test = dict(
                server=dict(name='server', command=[sys.executable, '-c', 'import time; time.sleep(10)']),
                client=dict(name='client', command=[sys.executable, 'client.py']),
                protocol='binary', transport='buffered', socket='abstract',
                delay=1, timeout=5, stop_signal=0,
            )
            dispatcher = TestDispatcher(directory, directory, '.', concurrency=1)
            result = dispatcher.dispatch(test, max_retry=0).get()
            self.assertEqual(result, (0, 0))
            self.assertEqual(Path(directory, 'attempts').stat().st_size, 2)
