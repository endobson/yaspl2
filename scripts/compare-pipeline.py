#!/usr/bin/env python3
"""Compare two sets of `.pipeline.json` snapshots and emit (or serve) a diff HTML report."""

import argparse
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import subprocess
import sys
from urllib.parse import quote, unquote


def make_single_file_handler(html_bytes, route_name):
    allowed_paths = {"/", f"/{route_name}"}

    class SingleFileHandler(BaseHTTPRequestHandler):
        def do_GET(self):
            path = unquote(self.path.split("?", 1)[0])
            if path not in allowed_paths:
                self.send_error(404, "Not Found")
                return
            self.send_response(200)
            self.send_header("Content-Type", "text/html; charset=utf-8")
            self.send_header("Content-Length", str(len(html_bytes)))
            self.end_headers()
            self.wfile.write(html_bytes)

        def log_message(self, format, *args):
            pass

    return SingleFileHandler


def main(argv=None):
    repo_root = Path(__file__).resolve().parent.parent
    renderer = repo_root / "tools" / "render-pipeline-html.py"
    template = repo_root / "tools" / "pipeline-viewer-template.html"

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("before", nargs="+", help="Baseline .pipeline.json file(s) or directory")
    parser.add_argument("--vs", nargs="+", required=True, help="Candidate .pipeline.json file(s) or directory")
    parser.add_argument("--label-a", default="Before", help="Label for baseline snapshot")
    parser.add_argument("--label-b", default="After", help="Label for candidate snapshot")
    parser.add_argument("--out", default="pipeline-diff.html", help="Output HTML path")
    parser.add_argument("--serve", nargs="?", const=8080, type=int,
                        help="Serve the generated HTML over HTTP on PORT (default 8080)")
    args = parser.parse_args(argv)

    if args.serve is not None and not (0 <= args.serve <= 65535):
        parser.error("--serve port must be between 0 and 65535")

    out_path = Path(args.out).resolve()
    cmd = [
        sys.executable,
        str(renderer),
        "--compare", *args.before,
        "--vs", *args.vs,
        "--label-a", args.label_a,
        "--label-b", args.label_b,
        "--template", str(template),
        "--out", str(out_path),
    ]
    subprocess.run(cmd, check=True)
    print(f"Wrote {out_path}")

    if args.serve is not None:
        html_bytes = out_path.read_bytes()
        handler = make_single_file_handler(html_bytes, out_path.name)
        server = ThreadingHTTPServer(("127.0.0.1", args.serve), handler)
        print(f"Serving http://127.0.0.1:{server.server_port}/{quote(out_path.name)} (Ctrl+C to stop)")
        try:
            server.serve_forever()
        except KeyboardInterrupt:
            pass
        finally:
            server.server_close()
    return 0


if __name__ == "__main__":
    sys.exit(main())
