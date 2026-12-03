# type: ignore
print(
    "\n".join(
        (
            lambda input: [
                "Part 1: {}".format(
                    sum(
                        map(
                            lambda a: sum(
                                map(
                                    lambda b: a[0] < b[0]
                                    and a[1] == b[1]
                                    and (a[0] + a[1] - b[1], a[1] - a[0] + b[0])
                                    in input
                                    and (b[0] + a[1] - b[1], b[1] - a[0] + b[0])
                                    in input,
                                    input,
                                )
                            ),
                            input,
                        )
                    )
                ),
                "Part 2: {}".format(
                    sum(
                        map(
                            lambda a: sum(
                                map(
                                    lambda b: a[0] < b[0]
                                    and a[1] <= b[1]
                                    and (a[0] + a[1] - b[1], a[1] - a[0] + b[0])
                                    in input
                                    and (b[0] + a[1] - b[1], b[1] - a[0] + b[0])
                                    in input,
                                    input,
                                )
                            ),
                            input,
                        )
                    )
                ),
            ]
        )(
            set(
                sum(
                    map(
                        lambda x: list(
                            map(
                                lambda y: (x[0], y[0]),
                                filter(lambda y: y[1] == "#", enumerate(x[1])),
                            )
                        ),
                        enumerate(open("../input.txt").read().strip().splitlines()),
                    ),
                    start=[],
                )
            )
        )
    )
)
