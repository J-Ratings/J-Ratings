"""Serve the local J-Ratings checkout and open its Chess preview."""
from functools import partial
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from threading import Timer
from urllib.request import urlopen
import webbrowser


def main():
    root = Path(__file__).resolve().parents[2]
    url = "http://localhost:8000/Chess/home/"
    try:
        server = ThreadingHTTPServer(("127.0.0.1", 8000), partial(SimpleHTTPRequestHandler, directory=str(root)))
    except OSError:
        try:
            with urlopen(url, timeout=3) as response:
                page = response.read().decode("utf-8")
            if "J-Ratings: Chess" not in page:
                raise RuntimeError("Port 8000 is serving a different website.")
        except Exception as exc:
            raise SystemExit(f"Could not start Chess preview: {exc}") from exc
        webbrowser.open(url)
        print(f"Opened existing local preview: {url}")
        return
    print(f"Chess preview: {url}\nKeep this window open. Press Ctrl+C to stop.", flush=True)
    opener = Timer(0.5, webbrowser.open, args=(url,))
    opener.daemon = True
    opener.start()
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        print("\nPreview stopped.")
    finally:
        server.server_close()


if __name__ == "__main__":
    main()
