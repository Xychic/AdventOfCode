# type: ignore
print(
    "\n".join(
        (
            lambda input: [
                "Part 1: {}".format(
                    sum(
                        map(
                            lambda inp: next(
                                filter(
                                    lambda step: all(
                                        map(
                                            lambda offset: all(
                                                map(
                                                    lambda x: x
                                                    == next(
                                                        filter(
                                                            lambda x: x != "?",
                                                            map(
                                                                lambda x: inp[x],
                                                                filter(
                                                                    lambda x: x % step
                                                                    == offset,
                                                                    range(len(inp)),
                                                                ),
                                                            ),
                                                        )
                                                    ),
                                                    filter(
                                                        lambda x: x != "?",
                                                        map(
                                                            lambda x: inp[x],
                                                            filter(
                                                                lambda x: x % step
                                                                == offset,
                                                                range(len(inp)),
                                                            ),
                                                        ),
                                                    ),
                                                )
                                            ),
                                            range(step),
                                        )
                                    ),
                                    range(1, len(inp) + 1),
                                )
                            ),
                            input.splitlines(),
                        )
                    )
                ),
                "Part 2: {}".format(
                    next(
                        filter(
                            lambda step: all(
                                map(
                                    lambda offset: all(
                                        map(
                                            lambda x: x
                                            == next(
                                                filter(
                                                    lambda x: x != "?",
                                                    map(
                                                        lambda x: input.replace(
                                                            "\n", ""
                                                        )[x],
                                                        filter(
                                                            lambda x: x % step
                                                            == offset,
                                                            range(
                                                                len(
                                                                    input.replace(
                                                                        "\n", ""
                                                                    )
                                                                )
                                                            ),
                                                        ),
                                                    ),
                                                )
                                            ),
                                            filter(
                                                lambda x: x != "?",
                                                map(
                                                    lambda x: input.replace("\n", "")[
                                                        x
                                                    ],
                                                    filter(
                                                        lambda x: x % step == offset,
                                                        range(
                                                            len(input.replace("\n", ""))
                                                        ),
                                                    ),
                                                ),
                                            ),
                                        )
                                    ),
                                    range(step),
                                )
                            ),
                            range(1, len(input.replace("\n", "")) + 1),
                        )
                    )
                ),
            ]
        )(open("../input.txt").read().strip())
    )
)
