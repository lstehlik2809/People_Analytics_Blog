"""Load the immutable OSF release and construct the authors' composite outcome."""

import hashlib
from io import BytesIO
from pathlib import Path
from tempfile import NamedTemporaryFile
from urllib.request import urlopen
from zipfile import ZipFile

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parent
RESULTS = ROOT / "results"
RESULTS.mkdir(exist_ok=True)
TRAITS = [
    "Openness",
    "Conscientiousness",
    "Extraversion",
    "Agreeableness",
    "Neuroticism",
]
DIGEST = "75c2928eca3781c2c99ff5eb6f62f1237f49436ed4cf56db63eb040f80447576"


def load():
    cache = ROOT / ".cache"
    cache.mkdir(exist_ok=True)
    path = cache / "source.zip"
    payload = (
        path.read_bytes()
        if path.exists()
        else urlopen("https://osf.io/download/cyh46/", timeout=90).read()
    )
    if hashlib.sha256(payload).hexdigest() != DIGEST:
        raise ValueError("OSF archive differs from the analyzed release")
    if not path.exists():
        with NamedTemporaryFile(dir=cache, delete=False) as tmp:
            tmp.write(payload)
        Path(tmp.name).replace(path)
    with ZipFile(BytesIO(payload)) as archive:

        def table(name):
            return pd.read_csv(archive.open(f"personality-pairing-osf/{name}.csv"))

        creators, ratings = table("participants"), table("ad_ratings")

    human = [t.lower() + "_human" for t in TRAITS]
    ai = [t.lower() + "_model" for t in TRAITS]
    creators[human] = creators[human].replace(-1, np.nan)
    frame = ratings.merge(
        creators, on="participant_id", how="left", validate="many_to_one"
    )
    frame["quality"] = frame[["text", "image", "click"]].mean(axis=1)
    frame = frame.dropna(subset=human + ai + ["quality"]).copy()
    assert frame.groupby("submission_id").participant_id.nunique().max() == 1
    people = frame.drop_duplicates("participant_id").sort_values("participant_id")
    sd = people[human].std().to_numpy()
    h = (people[human] - people[human].mean()).to_numpy() / sd
    a = people[ai].to_numpy() - 0.5
    x = np.column_stack([h, a, (h[:, :, None] * a[:, None, :]).reshape(len(h), 25)])
    ids = [
        pd.factorize(frame[k], sort=True)[0]
        for k in ("participant_id", "submission_id", "rater_id")
    ]
    y = frame.quality.round().to_numpy(dtype=int) - 1
    return x, ids, y, sd
