# type: ignore
print(
    "\n".join(
        (
            lambda input: [
                "Part 1: {}".format(
                    (lambda r1: lambda xs, d: r1(r1, xs, d))(
                        lambda r1, xs, d: 1 if d == 0 else xs[0] * r1(r1, xs[1:], d - 1)
                    )(input, 3)
                ),
                "Part 2: {}".format(
                    (lambda r1: lambda xs, d: r1(r1, xs, d))(
                        lambda r1, xs, d: (
                            1 if d == 0 else xs[-1] * r1(r1, xs[:-1], d - 1)
                        )
                    )(input, 3)
                ),
            ]
        )(
            [
                int(x[0])
                for x in (
                    lambda xs: sorted(
                        {(x, sum(y == x for y in xs)) for x in xs},
                        key=lambda x: x[1],
                        reverse=True,
                    )
                )(open("../input.txt").read().strip().splitlines())
            ]
        )
    )
)
