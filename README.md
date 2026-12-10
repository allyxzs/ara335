# ARA 335 — Análise Real

![ARA 335](assets/logo.svg)

> **“O infinito, um limite de cada vez.”**

Agente de **análise real** em **R**, por [allyxzs](https://github.com/allyxzs).
Sequências e séries, continuidade, derivadas, Taylor e integral de
Riemann — tudo em R base, sem nenhum pacote externo.

![Demo](assets/demo.gif)

![Print](assets/print.png)

## O que é análise real?

A análise real estuda o que acontece **no limite**: quando uma sequência
se aproxima de um número, quando uma soma infinita dá um valor finito, e
quando uma função pode ser derivada ou integrada. Este agente trabalha
com quatro ideias:

1. **Sequências** — uma lista infinita `a₁, a₂, a₃, ...`. Ela **converge**
   para `L` quando, dado qualquer `ε > 0`, existe um `N` tal que
   `|aₙ − L| < ε` para todo `n ≥ N`. Uma sequência de **Cauchy** é aquela
   cujos termos ficam arbitrariamente próximos entre si — e, nos reais,
   toda sequência de Cauchy converge.
2. **Séries** — a soma infinita `Σ aₙ` é o limite das somas parciais.
   A série harmônica `Σ 1/n` diverge (devagar); a harmônica alternada
   converge para `ln 2`; e `Σ 1/n²` vale exatamente `π²/6`.
3. **Derivadas** — a derivada é o limite do quociente de Newton,
   `(f(x+h) − f(x−h)) / (2h)` quando `h → 0`. A série de **Taylor**
   aproxima uma função por um polinômio, e o resto de Lagrange diz o
   tamanho máximo do erro.
4. **Integrais** — a integral de Riemann é o limite das somas de
   retângulos quando a partição fica fina. O **Teorema Fundamental do
   Cálculo** liga as duas pontas: derivar a integral acumulada devolve
   a função original.

## Instalação

Pré-requisitos: **R** (só a distribuição base) e **Python 3 com PIL**
(só para regenerar os GIFs).

```bash
sudo apt install r-base-core
git clone https://github.com/allyxzs/ara335.git
cd ara335
make build
```

## Uso

```bash
./bin/ara335 --version
./bin/ara335 demo
```

### CLI

| Comando | O que faz |
| --- | --- |
| `demo` | Demonstração completa (a saída abaixo) |
| `--version` | Mostra a versão |
| `limite <sequência>` | Limite de uma sequência em `n` |
| `serie <tipo>` | Série: `harmonica`, `alternada`, `geometrica`, `p2`, `p3`, `exp` |
| `derivada <função> <ponto>` | Derivada pela definição |
| `integral <função> <a> <b>` | Integral de Riemann (Simpson) |
| `taylor <função> <ordem>` | Série de Taylor em 0 (`exp`, `sin`, `cos`, `log1p`, `inv`) |
| `serve [--port 3350]` | Sobe o servidor web local |

Funções usam a sintaxe do R em `x`: `x^2`, `sin(x)`, `exp(x)`,
`x^3 - x - 2`. Sequências usam `n`: `(1+1/n)^n`, `1/n`, `n/(n+1)`.

### Demonstração

```bash
$ ./bin/ara335 demo
```

```text
ARA 335 — Análise Real
O infinito, um limite de cada vez.

== Sequências ==
(1 + 1/n)^n → e ≈ 2.718281
1/n → 0.000000
n/(n+1) → 1.000000
(-1)^n: subsequência par → 1.000000, ímpar → -1.000000
√2 por Newton: 1.414214

== Séries ==
Série harmônica alternada → ln 2 ≈ 0.693147
ζ(2) = Σ 1/n² → π²/6 ≈ 1.644934
Σ 1/n! → e ≈ 2.718282
1/2 + 1/4 + 1/8 + ... = 1.000000

== Derivadas ==
(x²)' em x=2 é 4.000000
(sen)' em x=0 é 1.000000

== Integrais ==
∫₀¹ x² dx = 1/3 ≈ 0.333333
∫₀^π sen x dx = 2.000000

== Taylor ==
e^x em 0, ordem 5: 1 + x + x^2/2 + x^3/6 + x^4/24 + x^5/120

== Teorema do Valor Intermediário ==
Raiz de x² - 2 em [1, 2]: 1.414214

== Somas de Riemann ==
Soma inferior de x² em [0,1] (n=100): 0.328350
Soma superior de x² em [0,1] (n=100): 0.338350
```

### Exemplos passo a passo

**1. A sequência `(1 + 1/n)^n` converge para `e`.** Cada termo é
`(1 + 1/n)^n`; quando `n` cresce, o valor se estabiliza em
`2,718282`. O agente estima o limite avaliando a sequência em `n` e
em `2n` e conferindo que a diferença some.

```bash
$ ./bin/ara335 limite "(1+1/n)^n"
(1+1/n)^n → 2.718281
estimado com n = 1000000 (diferença entre n e 2n: 6.80e-07)
a sequência converge
```

**2. A série harmônica alternada soma `ln 2`.** Os termos `1, −1/2,
1/3, −1/4, ...` diminuem até zero e alternam de sinal, então o
critério de Leibniz garante a convergência — mas a série dos módulos
é a harmônica, que diverge: a convergência é **condicional**.

```bash
$ ./bin/ara335 serie alternada
Série harmônica alternada: Σ (-1)^(n+1)/n = ln 2
soma parcial com 10000 termos: 0.693097
limite teórico: 0.693147
teste da razão (L ≈ 0.999990): inconclusivo
critério de Leibniz: termos decrescentes: sim, tendem a 0: sim
```

**3. A derivada é o limite do quociente.** Para `x²` em `x = 2`, o
quociente central `(f(2+h) − f(2−h)) / (2h)` já vale 4 para todo `h`,
e a extrapolação de Richardson confirma.

```bash
$ ./bin/ara335 derivada "x^2" 2
(x^2)' em x=2 é 4.000000
quocientes de Newton (h -> valor):
  h = 1e-01 -> 4.000000
  h = 1e-02 -> 4.000000
  h = 1e-03 -> 4.000000
  h = 1e-04 -> 4.000000
  h = 1e-05 -> 4.000000
  h = 1e-06 -> 4.000000
```

**4. A integral é o limite das somas de retângulos.** Para `x²` em
`[0, 1]`, a soma inferior com 100 retângulos dá `0,328350` e a
superior `0,338350` — o valor exato `1/3` está entre as duas, e
Simpson acerta com 9 casas.

```bash
$ ./bin/ara335 integral "x^2" 0 1
∫ x^2 dx de 0 a 1 (Simpson): 0.333333
trapézio: 0.333334
somas de Riemann (n=100): inferior 0.328350, superior 0.338350
```

**5. Taylor aproxima `e^x` por um polinômio.** Em `x = 0`, os
coeficientes são `1/k!`, e o resto de Lagrange limita o erro em
`x = 0,5` a menos de `4e-05`.

```bash
$ ./bin/ara335 taylor exp 5
Taylor de e^x em 0, ordem 5:
  1 + x + x^2/2 + x^3/6 + x^4/24 + x^5/120
coeficientes:  a_0 = 1.000000  a_1 = 1.000000  a_2 = 0.500000  a_3 = 0.166667  a_4 = 0.041667  a_5 = 0.008333
resto de Lagrange em x=0.5: |R_5| <= 3.58e-05
```

## API web

```bash
./bin/ara335 serve            # http://127.0.0.1:3350
./bin/ara335 serve --port 3350
```

| Rota | Exemplo |
| --- | --- |
| `GET /` | Página inicial |
| `GET /api/serie?tipo=...` | Série e limite |
| `GET /api/limite?seq=...` | Limite de sequência |
| `GET /api/derivada?f=...&x=...` | Derivada pela definição |
| `GET /api/integral?f=...&a=...&b=...` | Integral de Riemann |
| `GET /api/grafico.svg` | Gráfico em SVG |

```bash
$ curl -s "http://127.0.0.1:3350/api/serie?tipo=alternada"
{"tipo":"alternada","nome":"harmônica alternada","soma_parcial":0.693097,"termos":10000,"limite":0.693147,"descricao":"Σ (-1)^(n+1)/n = ln 2"}

$ curl -s "http://127.0.0.1:3350/api/derivada?f=x%5E2&x=2"
{"f":"x^2","x":2.000000,"derivada":4.000000}
```

Contrato de erros: `400` sem parâmetro ou com parâmetro inválido, `404` rota
desconhecida, `405` método diferente de GET.

### Gráfico

A rota `/api/grafico.svg` desenha as somas parciais da série harmônica
alternada convergindo para `ln 2`:

![Gráfico](assets/grafico.svg)

## A matemática, passo a passo

### Limite ε-N

Dizer que `aₙ → L` é dizer que, para qualquer tolerância `ε`, os
termos ficam a menos de `ε` de `L` a partir de algum `N`. O agente
verifica isso numericamente: procura um `N` tal que os mil termos
seguintes estejam todos dentro de `ε` do limite candidato.

### Cauchy e Bolzano-Weierstrass

Uma sequência é de **Cauchy** quando seus termos ficam próximos entre
si — sem mencionar nenhum limite. Nos reais, Cauchy é equivalente a
convergente. E **Bolzano-Weierstrass** garante que toda sequência
limitada tem uma subsequência convergente: `(-1)^n` não converge, mas
a subsequência par vale sempre `1` e a ímpar sempre `−1`.

### Testes de convergência de séries

O **teste da razão** olha para `|aₙ₊₁ / aₙ|`: abaixo de 1, converge
absolutamente; acima de 1, diverge; igual a 1, nada diz (é o caso da
harmônica e da `p`-série). O **teste da raiz** faz o mesmo com
`|aₙ|^(1/n)`. O **critério de Leibniz** cobre as alternadas: termos
decrescentes até zero bastam para convergir — mas só
**condicionalmente**, se a série dos módulos divergir.

### Derivada e Taylor

A derivada é o limite do quociente de Newton. O quociente central tem
erro `O(h²)`, e a **extrapolação de Richardson** combina dois valores
de `h` para cancelar esse erro e chegar a `O(h⁴)`. A série de Taylor
`Σ f^(k)(0) x^k / k!` aproxima a função perto de zero, e o **resto de
Lagrange** `|Rₙ(x)| ≤ M|x|^(n+1) / (n+1)!` mede o erro máximo, onde `M`
é o maior valor da derivada seguinte no intervalo.

### Integral de Riemann e o TFC

A integral é o limite das somas de retângulos: a soma **inferior** usa
o menor valor de cada subintervalo e a **superior** o maior. O trapézio
usa a média das pontas e Simpson usa parábolas — Simpson é exato para
polinômios até grau 3, por isso acerta `∫₀¹ x² dx = 1/3` com 9 casas.
O **Teorema Fundamental do Cálculo** diz que, se `F(x) = ∫ₐˣ f(t) dt`,
então `F'(x) = f(x)`: derivar a área acumulada devolve a função.

## Testes

```bash
make test
```

Testes próprios em R base (sem framework externo): sequências (limite
ε-N, Cauchy, Bolzano-Weierstrass, Newton), séries (somas parciais,
razão, raiz, Leibniz, absoluta/condicional), continuidade e limites
laterais, TVI e Weierstrass, derivadas (potência, produto, cadeia),
Taylor (coeficientes e resto), integrais (Riemann, trapézio, Simpson,
TFC), JSON, despachante web sem socket, CLI, bloco de demo do README
igual à saída real e SVG igual ao gerado pelo código.

## Estrutura

```text
ara335/
├── README.md
├── LICENSE
├── CHANGELOG.md
├── Makefile
├── .gitignore
├── .github/workflows/ci.yml
├── bin/ara335                  # lançador (executa Rscript)
├── src/
│   ├── main.R                   # CLI
│   └── ara335/
│       ├── sequencias.R         # sequências, Cauchy, Bolzano-Weierstrass
│       ├── series.R             # séries e testes de convergência
│       ├── analise.R            # continuidade, derivada, Taylor, integral
│       ├── json.R               # codificador JSON mínimo
│       ├── web.R                # API HTTP (socketConnection; o R base
│       │                          escuta em todas as interfaces)
│       └── demo.R               # demonstração
├── tests/test_ara335.R
├── tools/
│   ├── make_gifs.py             # gera demo.gif e print.png (PIL)
│   └── gerar_svg.R              # gera assets/grafico.svg
└── assets/
    ├── logo.svg
    ├── grafico.svg
    ├── demo.gif
    └── print.png
```

## Licença

MIT — veja [LICENSE](LICENSE).
