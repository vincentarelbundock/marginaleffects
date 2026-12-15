from .variables import HiLo, _clean_global


def get_categorical_combinations(
    variable, uniqs, newdata, comparison, lab, combo="reference", unchanged=False
):
    def clean(k):
        return _clean_global(k, newdata.shape[0])

    if not isinstance(combo, str):
        raise TypeError("The 'variables' value must be a string.")

    if len(uniqs) > 25:
        raise ValueError("There are too many unique categories to compute comparisons.")

    n = len(uniqs)
    if combo == "reference":
        pairs = [(u, uniqs[0]) for u in uniqs if u != uniqs[0]]
    elif combo == "revreference":
        pairs = [(uniqs[0], u) for u in uniqs if u != uniqs[0]]
    elif combo == "sequential":
        pairs = [(uniqs[i + 1], uniqs[i]) for i in range(n - 1)]
    elif combo == "revsequential":
        pairs = [(uniqs[i], uniqs[i + 1]) for i in range(n - 1)]
    elif combo == "minmax":
        pairs = [(uniqs[n - 1], uniqs[0])]
    elif combo == "pairwise":
        pairs = [(uniqs[j], uniqs[i]) for i in range(n) for j in range(i + 1, n)]
    elif combo == "all":
        # Crossed contrasts may change one variable and hold another constant.
        pairs = [
            (uniqs[j], uniqs[i])
            for i in range(n)
            for j in range(n)
            if i != j or unchanged
        ]
    elif combo == "revpairwise":
        pairs = [(uniqs[i], uniqs[j]) for i in range(n) for j in range(i + 1, n)]
    else:
        raise ValueError(
            "The supported comparisons are: 'reference', 'revreference', 'sequential', "
            "'revsequential', 'pairwise', 'revpairwise', 'minmax', and 'all'."
        )

    labels = _contrast_labels_unique(lab, pairs, variable)
    return [
        HiLo(
            variable=variable,
            hi=clean([hi]),
            lo=clean([lo]),
            lab=label,
            comparison=comparison,
            pad=uniqs,
        )
        for (hi, lo), label in zip(pairs, labels)
    ]


def _contrast_labels_unique(lab, pairs, variable):
    """Issue #1803: labels are grouping keys downstream, so distinct contrasts
    must not share a label (e.g., levels "a - b" & "c" vs. "a" & "b - c")."""
    labels = [lab.format(hi=hi, lo=lo) for hi, lo in pairs]
    if "{hi}" in lab or "{lo}" in lab:
        dup = sorted({x for x in labels if labels.count(x) > 1})
        if dup:
            raise ValueError(
                f"Distinct contrasts share the same label: {', '.join(dup)}. "
                f"Please rename the levels of `{variable}` so that they do not "
                "contain the contrast separator."
            )
    return labels
