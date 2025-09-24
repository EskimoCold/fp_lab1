def even_fibonacci_sum_tail(limit: int) -> int:
    a, b, acc = 1, 2, 0
    while a <= limit:
        if a % 2 == 0:
            acc += a
        a, b = b, a + b
    return acc


def even_fibonacci_sum_modular(limit: int) -> int:
    fibs = []
    a, b = 1, 2
    while a <= limit:
        fibs.append(a)
        a, b = b, a + b
    evens = filter(lambda x: x % 2 == 0, fibs)
    return sum(evens)


def distinct_powers_count(a_min: int, a_max: int, b_min: int, b_max: int) -> int:
    values = set()
    for a in range(a_min, a_max + 1):
        for b in range(b_min, b_max + 1):
            values.add(pow(a, b))
    return len(values)


def main() -> None:
    print("Problem 2 - Even Fibonacci Numbers (limit 4,000,000)")
    print("Tail-like loop:", even_fibonacci_sum_tail(4000000))
    print("Modular style:", even_fibonacci_sum_modular(4000000))

    print("\nProblem 29 - Distinct Powers (2..100, 2..100)")
    print("Set-based count:", distinct_powers_count(2, 100, 2, 100))


if __name__ == "__main__":
    main()
