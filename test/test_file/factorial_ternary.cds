def factorial(x) {
    res = (x <= 0) ? 1 : x * factorial(x - 1);
    return res;
}

def main() {
    print(factorial(10));
}
