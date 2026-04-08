import sys
import io
import pymorphy2

sys.stdin = io.TextIOWrapper(sys.stdin.buffer, encoding='utf-8', errors='replace')
sys.stdout = io.TextIOWrapper(sys.stdout.buffer, encoding='utf-8')

morph = pymorphy2.MorphAnalyzer()

for line in sys.stdin:
    words = line.strip().split()
    lemmas = [morph.parse(w)[0].normal_form for w in words]
    print(" ".join(lemmas))