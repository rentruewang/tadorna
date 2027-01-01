# Copyright (c) Tadorna Authors - All Rights Reserved

"""Download the last days of Binance candles into 1 csv per scale."""

import argparse
import datetime
import hashlib
import io
import pathlib
import zipfile
from urllib import request

URL = "https://data.binance.vision/data/spot/daily/klines"


# Download ====


def fetch(url: str) -> bytes:
    with request.urlopen(url, timeout=60) as response:
        return response.read()


def check(data: bytes, url: str) -> None:
    """Compare with the checksum Binance has next to each file."""

    expected, _ = fetch(url + ".CHECKSUM").decode().split()
    if hashlib.sha256(data).hexdigest() != expected:
        raise ValueError(f"Bad checksum: {url}")


def unzip(data: bytes) -> str:
    """The content of a zip with 1 file."""

    with zipfile.ZipFile(io.BytesIO(data)) as file:
        [name] = file.namelist()
        return file.read(name).decode()


def download(symbol: str, scale: str, day: datetime.date) -> str:
    """The csv rows of 1 day."""

    url = f"{URL}/{symbol}/{scale}/{symbol}-{scale}-{day}.zip"
    data = fetch(url)
    check(data, url)
    return unzip(data)


# Days ====


def latest_day() -> datetime.date:
    """Files come some time after the day ends (UTC), so yesterday can be missing."""

    now = datetime.datetime.now(datetime.UTC)
    return now.date() - datetime.timedelta(days=2)


def last_days(end: datetime.date, count: int) -> list[datetime.date]:
    """The `count` days up to `end`, oldest first."""

    start = end - datetime.timedelta(days=count - 1)
    return [start + datetime.timedelta(days=i) for i in range(count)]


def download_cached(
    output: pathlib.Path, symbol: str, scale: str, days: list[datetime.date]
):
    """Only download if the file does not exist."""

    if (path := output / f"{symbol}-{scale}-{days[0]}-{days[-1]}.csv").exists():
        print("Already downloaded:", path)
        return

    rows = "".join(download(symbol, scale, day) for day in days)
    path.write_text(rows)
    print(path, rows.count("\n"), "candles")


# Main ====


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--symbol", default="BTCUSDT")
    parser.add_argument("--scales", nargs="+", default=["1m", "15m", "1h", "4h", "1d"])
    parser.add_argument("--days", type=int, default=30)
    parser.add_argument("--out", type=pathlib.Path, default="data")
    parser.add_argument("--end", type=datetime.date.fromisoformat, default=latest_day())
    return parser.parse_args()


def main() -> None:
    args = parse_args()

    # Automatic create the new directory and ignore it.
    args.out.mkdir(parents=True, exist_ok=True)
    (args.out / ".gitignore").write_text("*")

    # Binance organizes their files by date.
    days = last_days(args.end, args.days)

    for scale in args.scales:
        download_cached(args.out, args.symbol, scale, days)


if __name__ == "__main__":
    main()
