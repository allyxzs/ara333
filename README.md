# ARA 333 — Geometria Diferencial

<p align="center">
  <img src="assets/logo.svg" alt="ARA 333 — Geometria Diferencial" width="480">
</p>

<p align="center">
  <strong>“Onde o espaço se curva.”</strong>
</p>

<p align="center">
  Agente de geometria diferencial em <strong>Fortran 2018</strong>, só a stdlib
  do Fortran + ISO_C_BINDING para sockets POSIX, zero dependências externas.
</p>

<p align="center">
  por <strong>allyxzs</strong>
</p>

---

## O que é

O ARA 333 é um agente especializado em **geometria diferencial**: ele
trabalha com curvas parametrizadas (curvatura, torção, triedro de Frenet),
superfícies parametrizadas (formas fundamentais, curvaturas gaussiana e
média, pontos umbílicos) e geodésicas (integração RK4 das equações
geodésicas), sempre com valores exatos e verificáveis à mão. Nada aqui é
"mágica de biblioteca": cada derivada é analítica, cada integral é Simpson
ou RK4, e o servidor web é Fortran puro falando HTTP por sockets POSIX.

## Demonstração

![Demo do ARA 333](assets/demo.gif)

![Print do ARA 333](assets/print.png)

```text
ARA 333 — Geometria Diferencial
Onde o espaço se curva.

== Curvas ==
Hélice (r=1, passo 2π): κ = 0.500000; τ = 0.500000
Círculo (R=2): κ = 0.500000; τ = 0.000000
Catenária em t=0: κ = 1.000000
Cicloide em t=π: κ = 0.250000
Espiral logarítmica em t=0: κ = 0.980581
Comprimento de arco da hélice (1 volta): 8.885766
Triedro de Frenet da hélice em t=π/2:
  T = (-0.707107, 0.000000, 0.707107)
  N = (-0.000000, -1.000000, 0.000000)
  B = (0.707107, -0.000000, 0.707107)
Frenet–Serret (hélice): |dT/ds − κN| = 5.058E-12

== Superfícies ==
Esfera (R=2): K = 0.250000; H = 0.500000
Toro (R=2, r=1) no equador externo: K = 0.333333; H = 0.666667
Toro no equador interno: K = -1.000000; H = 0.000000
Sela na origem: K = -4.000000; H = 0.000000
Catenoide: H = 0.000000 (mínima)
Helicoide: H = 0.000000 (mínima)
Paraboloide z = x² + y² na origem: K = 4.000000; H = -2.000000 (umbílico)

== Geodésicas ==
Esfera: geodésica do equador permanece no equador (desvio máx. 0.000E+00)
Esfera: círculo máximo fecha após 2πR (erro 8.537E-12)
Toro: energia e Clairaut conservadas (erro 2.379E-13)
```

![Hélice com triedro de Frenet](assets/curva.svg)

## Instalação

Pré-requisitos: **gfortran** (GNU Fortran 13 ou mais recente).

No Ubuntu/Debian:

```sh
sudo apt update
sudo apt install gfortran
gfortran --version   # GNU Fortran (Ubuntu 13.3.0) 13.3.0
```

Depois:

```sh
git clone https://github.com/allyxzs/ara333.git
cd ara333
make build
./ara333-bin --version   # ARA 333 1.0.0
```

Ou use o lançador, que compila sozinho quando necessário:

```sh
bin/ara333 demo
```

## Uso (CLI)

```sh
ara333 demo                        # demonstração com os exemplos canônicos
ara333 --version                   # ARA 333 1.0.0
ara333 curva helice 1.570796       # hélice em t = π/2: κ, τ, T, N, B
ara333 curva circulo 0             # círculo em t = 0
ara333 curva catenaria 0           # catenária em t = 0
ara333 superficie esfera 1.570796 0  # esfera em (u, v) = (π/2, 0)
ara333 superficie toro 0 0         # toro no equador externo
ara333 superficie sela 0 0         # sela na origem
ara333 geodesica esfera           # geodésica do equador na esfera
ara333 geodesica toro             # geodésica no toro
ara333 curva-svg > curva.svg      # SVG da hélice com o triedro de Frenet
ara333 serve                       # servidor web na porta 3330
ara333 serve --port 3330
```

Uso inválido sai com código diferente de zero e mensagem em português.

## Matemática, passo a passo

### Curvas e o triedro de Frenet

Uma curva parametrizada `r(t)` tem velocidade `r'(t)` e aceleração
`r''(t)`. A **curvatura** mede o quanto a curva se desvia de uma reta:

```
κ = |r' × r''| / |r'|³
```

A **torção** mede o quanto a curva sai do plano osculador:

```
τ = ((r' × r'') · r''') / |r' × r''|²
```

O **triedro de Frenet** é a base ortonormal que acompanha a curva:

```
T = r' / |r'|            (tangente)
B = (r' × r'') / |r' × r''|  (binormal)
N = B × T                (normal, aponta para o centro de curvatura)
```

As **fórmulas de Frenet–Serret** dizem como o triedro gira ao longo do
comprimento de arco `s`:

```
dT/ds =  κN
dN/ds = -κT + τB
dB/ds = -τN
```

O ARA 333 verifica a primeira delas numericamente, por diferenças
centrais: na hélice, `|dT/ds − κN| = 5.058E-12`.

Exemplos canônicos (todos conferidos pelo programa):

- **Hélice** `r(t) = (cos t, sin t, t)`, raio 1 e passo `2π`:
  `|r'| = √2`, `κ = 1/2`, `τ = 1/2`, constantes. É a curva mais
  simétrica que existe: curvatura e torção iguais.
- **Círculo** de raio 2: `κ = 1/2`, `τ = 0`. A evoluta (lugar dos
  centros de curvatura) é um só ponto, o centro do círculo.
- **Catenária** `y = cosh t`: `κ = 1/cosh² t`; em `t = 0`, `κ = 1`.
- **Cicloide** de raio 1: `κ = 1/(4 sin(t/2))`; em `t = π`, `κ = 1/4`.
- **Espiral logarítmica** `r = e^(0.2t)`: `κ = 1/(r√(1 + 0.2²))`;
  em `t = 0`, `κ = 0.980581`.

O comprimento de arco é a integral de `|r'|` pela regra de Simpson.
Na hélice, uma volta completa mede `2π√2 = 8.885766`.

### Superfícies e as formas fundamentais

Uma superfície parametrizada `r(u, v)` tem a **primeira forma
fundamental**, que mede comprimentos e ângulos sobre a superfície:

```
E = r_u · r_u,   F = r_u · r_v,   G = r_v · r_v
```

e a **segunda forma fundamental**, que mede como a superfície se curva
no espaço:

```
e = -r_uu · n,   f = -r_uv · n,   g = -r_vv · n
```

com a normal `n = (r_u × r_v) / |r_u × r_v|`.

A **curvatura gaussiana** e a **curvatura média** são:

```
K = (eg − f²) / (EG − F²)
H = (eG − 2fF + gE) / (2(EG − F²))
```

As **curvaturas principais** são `k₁, k₂ = H ± √(H² − K)`; um ponto é
**umbílico** quando `k₁ = k₂`.

**Convenção de sinal (importante):** usamos `II = −⟨dN, dr⟩`, de modo
que superfícies convexas vistas a partir da ponta da normal têm
curvaturas principais positivas. Com a normal exterior, a esfera de
raio `R` tem `K = 1/R²` e `H = +1/R`. A curvatura gaussiana `K` não
depende da orientação da normal; `H` troca de sinal com ela. Por isso
o paraboloide `z = x² + y²`, com a normal para cima, tem `H = −2` na
origem (a superfície fica do mesmo lado para onde a normal aponta).

Exemplos canônicos:

- **Esfera** de raio 2: `K = 1/4`, `H = 1/2` em todo ponto; todo
  ponto é umbílico (`k₁ = k₂ = 1/2`).
- **Toro** `R = 2`, `r = 1`: `K = cos v / (r(R + r cos v))`. No
  equador externo (`v = 0`): `K = 1/3`, `H = 2/3`. No equador
  interno (`v = π`): `K = −1`, `H = 0` — a curvatura muda de sinal
  porque o toro é convexo por fora e côncavo por dentro.
- **Sela** `z = x² − y²` na origem: `K = −4`, `H = 0`, com
  `k₁ = 2` e `k₂ = −2` — o exemplo clássico de curvatura negativa.
- **Paraboloide** `z = x² + y²` na origem: `K = 4`, `H = −2`,
  ponto umbílico.
- **Catenoide** e **helicoide**: `H = 0` em todo ponto — são
  **superfícies mínimas**, as únicas de revolução e regrada (além do
  plano) com essa propriedade. O programa verifica `H = 0`
  numericamente em vários pontos.

### Geodésicas

Uma **geodésica** é a curva mais curta entre dois pontos da superfície:
ela satisfaz as equações geodésicas (com os símbolos de Christoffel da
métrica) e tem aceleração tangencial nula. O ARA 333 as integra por
**RK4** (Runge–Kutta de 4ª ordem).

- **Esfera:** as geodésicas são os **círculos máximos**. A geodésica
  que parte do equador com direção tangente permanece no equador
  (desvio numérico `0.000E+00`), e um círculo máximo qualquer fecha
  sobre si mesmo após `2πR` (erro `8.537E-12`).
- **Toro:** a integração conserva a energia e a constante de
  **Clairaut** `(R + r cos v)² u' = const` (erro `2.379E-13`) — a
  versão do teorema de Clairaut para superfícies de revolução.

## Servidor web

```sh
ara333 serve --port 3330
```

Abra <http://127.0.0.1:3330> no navegador. O servidor é Fortran puro:
sockets POSIX chamados direto da libc via ISO_C_BINDING, sem nenhuma
dependência externa.

| Rota | Descrição |
| --- | --- |
| `/` | Página inicial com a demonstração e links da API |
| `/api/curva?tipo=helice` | Curva em JSON: ponto, velocidade, κ, τ, T, N, B |
| `/api/curva?tipo=helice&t=1.570796` | Curva em `t` dado |
| `/api/superficie?tipo=toro` | Superfície em JSON: E, F, G, e, f, g, K, H |
| `/api/superficie?tipo=esfera&u=1.570796&v=0` | Superfície em `(u, v)` dado |
| `/api/geodesica?superficie=esfera` | Geodésica na esfera em JSON |
| `/api/geodesica?superficie=toro` | Geodésica no toro em JSON |
| `/api/curva.svg` | Hélice com o triedro de Frenet em SVG |

Contrato da API: **400** quando falta parâmetro ou ele é inválido,
**404** para rota desconhecida e **405** para método diferente de GET.
As respostas JSON são montadas à mão por um formatador mínimo em Fortran.

Exemplo:

```sh
$ curl -s "http://127.0.0.1:3330/api/curva?tipo=helice"
{"tipo": "helice","t": 1.000000,"ponto": [0.540302,0.841471,1.000000],"velocidade": [-0.841471,0.540302,1.000000],"curvatura": 0.500000,"torsao": 0.500000,"T": [-0.595010,0.382051,0.707107],"N": [-0.540302,-0.841471,0.000000],"B": [0.595010,-0.382051,0.707107],"comprimento_arco_0_t": 1.414214}
```

## Testes

```sh
make test   # compila e roda os testes em Fortran — 106 testes
make build  # compila o binário ara333-bin
make demo   # roda a demonstração
```

Os testes cobrem curvatura e torção da hélice e do círculo, o triedro
de Frenet e a fórmula de Frenet–Serret, comprimentos de arco, `K` e `H`
da esfera, do toro, da sela, do paraboloide, da catenoide e do
helicoide, as formas fundamentais (analíticas x diferenças finitas),
as geodésicas (equador, fechamento do círculo máximo, energia e
Clairaut), a CLI (`--version`, demo determinística, uso inválido) e o
despachante web (todas as rotas e o contrato 400/404/405) sem socket.

## Estrutura do projeto

```
ara333/
├── src/
│   ├── main.f90               # ponto de entrada (CLI)
│   └── ara333/
│       ├── curvas.f90         # curvas, κ, τ, Frenet, arco, evoluta
│       ├── superficies.f90    # superfícies, formas, K, H, umbílicos
│       ├── geodesicas.f90     # geodésicas por RK4 (esfera e toro)
│       ├── demo.f90           # demonstração determinística
│       └── web.f90            # API JSON, SVG e servidor HTTP (sockets)
├── tests/
│   └── test_ara333.f90        # 106 testes em Fortran
├── bin/ara333                 # lançador executável
├── tools/make_gifs.py         # gera demo.gif e print.png
├── assets/                    # logo.svg, curva.svg, demo.gif, print.png
├── Makefile
└── .github/workflows/ci.yml  # CI: apt instala gfortran + testes + demo
```

## Licença

MIT — veja [LICENSE](LICENSE).
