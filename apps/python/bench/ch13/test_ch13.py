#!/usr/bin/env python3
"""Check how well the Python version can be tested, without changing it.

Run with: python3 -m unittest test_ch13.py
"""

import asyncio
import contextlib
import io
import json
import os
import shutil
import sys
import tempfile
import threading
import unittest
from pathlib import Path

SOURCE = Path(__file__).resolve().parents[2] / "Chapter 13" / "wordcount"
sys.path.insert(0, str(SOURCE))

import protocol  # noqa: E402
import worker  # noqa: E402
from scheduler import Scheduler, State  # noqa: E402
from server import Server  # noqa: E402


class SchedulerTest(unittest.TestCase):
    def test_walks_through_all_states(self):
        with contextlib.redirect_stdout(io.StringIO()):
            scheduler = Scheduler(["a"])
            self.assertEqual(scheduler.get_next_task(), (b"map", (0, "a")))
            scheduler.map_done((0, "a.json"))
            self.assertEqual(scheduler.get_next_task(),
                             (b"reduce", {0: "a.json"}))
            scheduler.reduce_done()
            self.assertEqual(scheduler.state, State.FINISHED)


class ProtocolTest(unittest.TestCase):
    def test_receives_a_message_without_a_socket(self):
        received = []

        class Recorder(protocol.Protocol):
            def process_command(self, command, data):
                received.append((command, data))

        Recorder().data_received(b'map:[0, "a.txt"]EOF')
        self.assertEqual(received, [(b"map", [0, "a.txt"])])


class IntegrationTest(unittest.TestCase):
    def test_three_workers_in_one_process(self):
        directory = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, directory)
        self.addCleanup(os.chdir, os.getcwd())
        os.chdir(directory)  # the worker writes result.json here
        temp_dir = protocol.Protocol.get_temp_dir
        self.addCleanup(setattr, protocol.Protocol, "get_temp_dir", temp_dir)
        protocol.Protocol.get_temp_dir = lambda _: str(directory)

        files = [str(f) for f in (SOURCE / "input_files").glob("*.txt")]
        port = []
        ready = threading.Barrier(2)
        with contextlib.redirect_stdout(io.StringIO()):
            threads = [threading.Thread(target=run_server,
                                        args=(files, port, ready))]
            threads[0].start()
            ready.wait(10)
            for _ in range(3):
                threads.append(threading.Thread(target=run_worker,
                                                args=(port[0],)))
                threads[-1].start()
            for thread in threads:
                thread.join(30)
        counts = json.loads((directory / "result.json").read_text())
        self.assertEqual(len(counts), 25_146)
        self.assertEqual(sum(counts.values()), 541_818)


def run_server(files, port, ready):
    loop = asyncio.new_event_loop()
    scheduler = Scheduler(files)
    server = loop.run_until_complete(loop.create_server(
        lambda: Server(scheduler), protocol.HOST, 0))
    port.append(server.sockets[0].getsockname()[1])
    ready.wait(10)
    loop.run_forever()
    server.close()
    loop.close()


def run_worker(port):
    loop = asyncio.new_event_loop()
    try:
        loop.run_until_complete(loop.create_connection(
            worker.Worker, protocol.HOST, port))
        loop.run_forever()
    except ConnectionRefusedError:
        pass  # the others have already finished
    finally:
        loop.close()


if __name__ == "__main__":
    unittest.main()
