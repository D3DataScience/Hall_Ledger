"""Resolve only the connection assigned to this process at runtime."""
import os
from pathlib import Path


def open_client(*, writer=False):
    from pymongo import MongoClient

    key = "HALL_MONGO_WRITE_URI" if writer else "HALL_MONGO_READ_URI"
    directory = os.environ.get("CREDENTIALS_DIRECTORY")
    try:
        # Hosted systemd units receive a single read-only credential file.
        uri = ((Path(directory) / key).read_text(encoding="utf-8") if directory
               else os.environ.get(key, "")).strip()
        if uri.startswith(("mongodb://", "mongodb+srv://")):
            return MongoClient(uri, serverSelectionTimeoutMS=5000, w="majority")
    except Exception:
        # Connection parsing and discovery exceptions can include private details.
        pass
    raise RuntimeError(f"Missing or invalid {key} configuration") from None
