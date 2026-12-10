import numpy as np


def discrepancies(y, ids):
    group_means = [np.bincount(ix, weights=y) / np.bincount(ix) for ix in ids]
    return [*np.bincount(y, minlength=7) / len(y), *(v.std() for v in group_means)]
