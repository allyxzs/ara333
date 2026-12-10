# Changelog — ARA 333

## 1.0.0 — 2026-12-09

- Primeiro lançamento: agente de geometria diferencial em Fortran 2018,
  zero dependências externas (só a stdlib + ISO_C_BINDING para sockets).
- Curvas: círculo, hélice, catenária, cicloide e espiral logarítmica,
  com curvatura, torção, triedro de Frenet, comprimento de arco e evoluta.
- Superfícies: esfera, toro, sela, paraboloide, helicoide e catenoide,
  com primeira e segunda formas fundamentais, K, H e pontos umbílicos.
- Geodésicas por RK4 na esfera (círculos máximos) e no toro, com
  verificação de energia e da constante de Clairaut.
- CLI em português (`demo`, `curva`, `superficie`, `geodesica`, `serve`).
- Servidor web na porta 3330 com API JSON e SVG da hélice, em Fortran
  puro via sockets POSIX.
- Testes em Fortran com asserts; rode `make test`.
