# type: ignore


print(
    "\n".join(
        (
            lambda input: [
                "Part 1: {}".format(
                    (
                        (lambda r1: lambda xs, p: r1(r1, xs, p))(
                            lambda r1, xs, p: 0
                            if xs == []
                            else 1 + (5 + xs[0] - p) % 6 + r1(r1, xs[1:], xs[0])
                        )
                    )(input, 0)
                ),
                "Part 2: {}".format(6 * len(input) - 5),
            ]
        )(
            list(
                map(
                    lambda c: {
                        "r": 0,
                        "o": 1,
                        "y": 2,
                        "g": 3,
                        "b": 4,
                        "v": 5,
                    }[c],
                    open("../input.txt").read().strip(),
                )
            )
        )
    )
)
