import sys
import random
import subprocess
import threading
import queue
import time
import re


MASK64 = (1 << 64) - 1
MASK8 = (1 << 8) - 1

LIMITS = {
    "U": 5,
    "Q 0": 15,
    "Q 1": 100,
    "Q 2": 100,
    "Q 3": 100
}

COST = {
    "LOADI": 1,
    "ADD": 1,
    "SUB": 1,
    "SHL": 1,
    "SHR": 1,
    "AND": 1,
    "OR": 1,
    "MUL": 8,
    "STORE": 1
}

ARG_COUNT = {
    "LOADI": 2,
    "ADD": 3,
    "SUB": 3,
    "SHL": 3,
    "SHR": 3,
    "AND": 3,
    "OR": 3,
    "MUL": 3,
    "STORE": 1
}

TIMEOUT = 2


# Эмулятор сопроцессора
class Processor:

    def __init__(self):
        self.reg = {
            "R1": 0,
            "R2": 0,
            "R3": 0,
            "R4": 0
        }

    def get(self, r):
        if r not in self.reg:
            raise ValueError(f"Неизвестный регистр: {r}")

        return self.reg[r]

    def set(self, r, value):
        if r not in self.reg:
            raise ValueError(f"Неизвестный регистр: {r}")

        mask = MASK8 if r == "R4" else MASK64

        self.reg[r] = value & mask

    def number(self, s):
        if not re.fullmatch(r"[0-9]+", s):
            raise ValueError(f"Некорректное число: {s}")

        return int(s)

    def shift(self, s):
        n = self.number(s)

        if not 0 <= n <= 63:
            raise ValueError(f"Недопустимый сдвиг: {n}")

        return n

    def execute(self, line):
        parts = line.strip().split(maxsplit=1)

        op = parts[0]
        args = (
            [x.strip() for x in parts[1].split(",")]
            if len(parts) == 2 else []
        )

        if op not in COST:
            raise ValueError(f"Неизвестная команда: {op}")

        if len(args) != ARG_COUNT[op]:
            raise ValueError(
                f"Неверное количество аргументов: {line}"
            )

        if op == "STORE":
            return COST[op], self.get(args[0])

        rd = args[0]

        if op == "LOADI":
            value = self.number(args[1])

        elif op == "ADD":
            value = self.get(args[1]) + self.get(args[2])

        elif op == "SUB":
            value = self.get(args[1]) - self.get(args[2])

        elif op == "MUL":
            value = self.get(args[1]) * self.get(args[2])

        elif op == "AND":
            value = self.get(args[1]) & self.number(args[2])

        elif op == "OR":
            value = self.get(args[1]) | self.get(args[2])

        elif op == "SHL":
            value = self.get(args[1]) << self.shift(args[2])

        elif op == "SHR":
            value = self.get(args[1]) >> self.shift(args[2])

        self.set(rd, value)

        return COST[op], None


# Эталонное решение
class Reference:

    def __init__(self):
        self.a = [0] * 4
        self.b = [0] * 4

    def update(self, i, v, val):
        if v == 0:
            self.a[i] = val
        else:
            self.b[i] = val

    def query(self, t):
        a = self.a
        b = self.b

        if t == 0:
            ans = sum(x * y for x, y in zip(a, b))

        elif t == 1:
            ans = sum(x * x for x in a)

        elif t == 2:
            ans = sum(x * x for x in b)

        elif t == 3:
            ans = sum((x - y) ** 2 for x, y in zip(a, b))

        return ans % 256


# Генерация тестов

def all_queries():
    return [f"Q {t}" for t in range(4)]


def set_vectors(a, b):
    return [
        f"U {i} {v} {x}"
        for v, vector in enumerate([a, b])
        for i, x in enumerate(vector)
    ]


def generate_tests():

    # Тест 1. Нулевые векторы
    yield "Нулевые векторы", all_queries() * 5

    # Тест 2. Пример из условия
    yield "Пример", [
        "U 0 0 5",
        "U 0 1 3"
    ] + all_queries()

    # Тест 3. Максимальные значения
    yield "Максимальные значения", (
        set_vectors([15] * 4, [15] * 4)
        + all_queries() * 3
    )

    # Тест 4. Различные значения
    yield "Различные координаты", (
        set_vectors(
            [1, 2, 3, 4],
            [5, 6, 7, 8]
        ) + all_queries()
    )

    # Тест 5. Отрицательные разности
    yield "Отрицательные разности", (
        set_vectors([0, 15, 0, 15], [15, 0, 15, 0])
        + all_queries()
    )

    # Тест 6. Ортогональные векторы
    yield "Ортогональные векторы", (
        set_vectors([15, 0, 15, 0], [0, 15, 0, 15])
        + all_queries()
    )

    # Тест 7. Последовательные изменения координат
    test = []

    for v in range(2):
        for i in range(4):
            for val in [15, 0, 7, 3, 3, 15, 14, 0]:
                test.append(f"U {i} {v} {val}")
                test.extend(all_queries())

    yield "Перезапись координат", test

    # Тест 8. Все пары значений каждой координаты
    test = []

    for i in range(4):
        test.extend(set_vectors([0] * 4, [0] * 4))

        for a in range(16):
            for b in range(16):
                test.append(f"U {i} 0 {a}")
                test.append(f"U {i} 1 {b}")
                test.extend(all_queries())

    yield "Перебор значений координат", test

    # Тест 9. Все пары ненулевых позиций
    test = []

    for i in range(4):
        for j in range(4):
            a = [0] * 4
            b = [0] * 4

            a[i] = 15
            b[j] = 15

            test.extend(set_vectors(a, b))
            test.extend(all_queries())

    yield "Проверка расположения координат", test

    # Тесты 10-19. Случайные запросы
    for seed in range(10):
        rng = random.Random(seed)
        test = all_queries()

        for k in range(2000):

            if rng.random() < 0.6:
                i = rng.randrange(4)
                v = rng.randrange(2)
                val = rng.randrange(16)

                test.append(f"U {i} {v} {val}")

            else:
                t = rng.randrange(4)
                test.append(f"Q {t}")

            if k % 20 == 0:
                test.extend(all_queries())

        test.extend(all_queries())

        yield f"Случайный тест {seed + 1}", test


# Чтение вывода программы ученика в отдельном потоке
def read_output(process, output):
    try:
        for line in process.stdout:
            output.put(line.rstrip("\r\n"))
    finally:
        output.put(None)


# Проверка одного теста
def run_test(command, requests):

    cpu = Processor()
    ref = Reference()

    process = subprocess.Popen(
        command,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        text=True,
        encoding="utf-8",
        errors="replace",
        bufsize=1
    )

    output = queue.Queue()

    reader = threading.Thread(
        target=read_output,
        args=(process, output),
        daemon=True
    )

    reader.start()

    max_cycles = {key: 0 for key in LIMITS}

    try:
        for index, request in enumerate(requests, 1):

            commands = []
            before = cpu.reg.copy()
            cycles = 0

            try:
                parts = request.split()
                is_update = parts[0] == "U"

                if is_update:
                    i, v, val = map(int, parts[1:])

                    ref.update(i, v, val)

                    # Бесплатная автоматическая загрузка
                    cpu.set("R3", val)

                    limit_key = "U"
                    expected = None

                else:
                    t = int(parts[1])
                    limit_key = request
                    expected = ref.query(t)

                limit = LIMITS[limit_key]

                # Отправляем запрос ученику
                process.stdin.write(request + "\n")
                process.stdin.flush()

                deadline = time.monotonic() + TIMEOUT

                while True:

                    try:
                        line = output.get(
                            timeout=max(
                                0, deadline - time.monotonic()
                            )
                        )
                    except queue.Empty:
                        raise ValueError("Time Limit Exceeded")

                    if line is None:
                        raise ValueError(
                            "Программа завершилась раньше времени"
                        )

                    line = line.strip()

                    # Пустая строка завершает запрос U
                    if not line:
                        if is_update:
                            break

                        raise ValueError("Отсутствует STORE R4")

                    commands.append(line)

                    cost, result = cpu.execute(line)

                    cycles += cost

                    if cycles > limit:
                        raise ValueError(
                            f"Превышение лимита тактов: "
                            f"{cycles} > {limit}"
                        )

                    if result is not None:

                        if not is_update:

                            if line.split() != ["STORE", "R4"]:
                                raise ValueError(
                                    "Запрос должен завершаться STORE R4"
                                )

                            if result != expected:
                                raise ValueError(
                                    f"Неверный ответ: "
                                    f"получено {result}, "
                                    f"ожидалось {expected}"
                                )

                        break

                max_cycles[limit_key] = max(
                    max_cycles[limit_key], cycles
                )

            except Exception as e:
                message = [
                    str(e),
                    f"Номер запроса: {index}",
                    f"Запрос: {request}",
                    f"A = {ref.a}",
                    f"B = {ref.b}",
                    f"Регистры до запроса: {before}",
                    f"Регистры после запроса: {cpu.reg}",
                    f"Затрачено тактов: {cycles}",
                    "Команды ученика:",
                    *commands
                ]

                raise RuntimeError("\n".join(message)) from e

        process.stdin.close()

        try:
            process.wait(timeout=TIMEOUT)
        except subprocess.TimeoutExpired:
            raise RuntimeError(
                "Программа не завершилась после закрытия ввода"
            )

        if process.returncode != 0:
            raise RuntimeError(
                f"Runtime Error: код выхода {process.returncode}"
            )

        reader.join(timeout=TIMEOUT)

        if reader.is_alive():
            raise RuntimeError("Не удалось завершить чтение вывода")

        while not output.empty():
            line = output.get_nowait()

            if line is not None:
                raise RuntimeError(f"Лишний вывод: {line!r}")

        return max_cycles

    finally:
        if process.poll() is None:
            process.kill()

        process.wait()

        process.stdin.close()
        process.stdout.close()


# Запуск всех тестов
def main():

    if len(sys.argv) < 2:
        print("Использование:")
        print("python checker.py solution.exe")
        print("python checker.py python -u solution.py")
        sys.exit(1)

    command = sys.argv[1:]

    passed = 0
    total = 0
    requests_count = 0

    max_cycles = {key: 0 for key in LIMITS}

    for name, requests in generate_tests():
        total += 1
        requests_count += len(requests)

        print(f"\nТест {total}. {name}")
        print(f"Количество запросов: {len(requests)}")

        try:
            result = run_test(command, requests)

            passed += 1

            for key in LIMITS:
                max_cycles[key] = max(
                    max_cycles[key], result[key]
                )

            print("OK")

        except Exception as e:
            print("FAILED")
            print(e)

    print("\n" + "=" * 50)

    print(f"Пройдено тестов: {passed}/{total}")
    print(f"Всего запросов в тестах: {requests_count}")

    print("\nМаксимальное количество тактов "
          "на успешно пройденных тестах:")

    for key in LIMITS:
        print(
            f"{key}: {max_cycles[key]}/{LIMITS[key]}"
        )

    if passed == total:
        print("\nACCEPTED")
    else:
        print("\nNOT ACCEPTED")
        sys.exit(1)


if __name__ == "__main__":
    main()
