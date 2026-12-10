! test_ara333.f90 — testes do ARA 333.
! Rode na raiz do projeto: make test
program test_ara333
  use iso_fortran_env, only: real64
  use curvas, only: dp, pi_dp, curvatura, torsao, frenet, &
                    comprimento_arco, evoluta, ponto_curva, &
                    velocidade_curva, norma, frenet_serret_erro
  use superficies, only: formas, curvaturas, umbilico, ponto_sup
  use geodesicas, only: integra_esfera, integra_toro
  use demo, only: demo_texto, fmt
  use web, only: responder, curva_svg
  implicit none

  integer :: n_pass, n_fail
  n_pass = 0
  n_fail = 0

  call testes_curvas()
  call testes_superficies()
  call testes_geodesicas()
  call testes_cli()
  call testes_web()
  call testes_svg_readme()

  print '(A,I0,A,I0,A)', 'Testes: ', n_pass, ' passaram, ', n_fail, ' falharam'
  if (n_fail > 0) error stop 1

contains

  subroutine check(cond, nome)
    logical, intent(in) :: cond
    character(len=*), intent(in) :: nome
    if (cond) then
      n_pass = n_pass + 1
    else
      n_fail = n_fail + 1
      print '(A,A)', 'FALHOU: ', nome
    end if
  end subroutine check

  subroutine check_real(got, esp, tol, nome)
    real(dp), intent(in) :: got, esp, tol
    character(len=*), intent(in) :: nome
    call check(abs(got - esp) <= tol, &
               nome // ' (obteve ' // fmt(got) // ', esperava ' // &
               fmt(esp) // ')')
  end subroutine check_real

  subroutine check_contem(texto, pedaco, nome)
    character(len=*), intent(in) :: texto, pedaco, nome
    call check(index(texto, pedaco) > 0, nome // ' (falta "' // &
               pedaco // '")')
  end subroutine check_contem

  ! ---------- Curvas ----------

  subroutine testes_curvas()
    real(dp) :: tv(3), nv(3), bv(3), ev(3)
    call check_real(curvatura('circulo', 0.0_dp), 0.5_dp, 1.0e-12_dp, &
                    'círculo R=2: κ = 1/2')
    call check_real(torsao('circulo', 0.0_dp), 0.0_dp, 1.0e-12_dp, &
                    'círculo: τ = 0')
    call check_real(norma(velocidade_curva('circulo', 0.0_dp)), &
                    2.0_dp, 1.0e-12_dp, 'círculo: velocidade = 2')
    call check_real(curvatura('helice', 0.0_dp), 0.5_dp, 1.0e-12_dp, &
                    'hélice: κ = 1/2 em t=0')
    call check_real(curvatura('helice', 1.0_dp), 0.5_dp, 1.0e-12_dp, &
                    'hélice: κ = 1/2 em t=1')
    call check_real(curvatura('helice', pi_dp / 2.0_dp), 0.5_dp, &
                    1.0e-12_dp, 'hélice: κ = 1/2 em t=π/2')
    call check_real(torsao('helice', 0.0_dp), 0.5_dp, 1.0e-12_dp, &
                    'hélice: τ = 1/2 em t=0')
    call check_real(torsao('helice', 2.0_dp), 0.5_dp, 1.0e-12_dp, &
                    'hélice: τ = 1/2 em t=2')
    call check_real(curvatura('catenaria', 0.0_dp), 1.0_dp, 1.0e-12_dp, &
                    'catenária: κ = 1 em t=0')
    call check_real(curvatura('catenaria', 1.0_dp), &
                    1.0_dp / cosh(1.0_dp) ** 2, 1.0e-12_dp, &
                    'catenária: κ = 1/cosh² em t=1')
    call check_real(curvatura('cicloide', pi_dp), 0.25_dp, 1.0e-12_dp, &
                    'cicloide: κ = 1/4 em t=π')
    call check_real(curvatura('cicloide', pi_dp / 2.0_dp), &
                    1.0_dp / (2.0_dp * sqrt(2.0_dp)), 1.0e-12_dp, &
                    'cicloide: κ = 1/(2√2) em t=π/2')
    call check_real(curvatura('espiral', 0.0_dp), &
                    1.0_dp / sqrt(1.04_dp), 1.0e-12_dp, &
                    'espiral: κ = 1/√1.04 em t=0')
    call check_real(torsao('espiral', 0.0_dp), 0.0_dp, 1.0e-12_dp, &
                    'espiral: τ = 0 (plana)')
    ! Triedro de Frenet da hélice em t = π/2.
    call frenet('helice', pi_dp / 2.0_dp, tv, nv, bv)
    call check_real(norma(tv), 1.0_dp, 1.0e-12_dp, 'Frenet: |T| = 1')
    call check_real(norma(nv), 1.0_dp, 1.0e-12_dp, 'Frenet: |N| = 1')
    call check_real(norma(bv), 1.0_dp, 1.0e-12_dp, 'Frenet: |B| = 1')
    call check_real(dot_product(tv, nv), 0.0_dp, 1.0e-12_dp, &
                    'Frenet: T·N = 0')
    call check_real(dot_product(tv, bv), 0.0_dp, 1.0e-12_dp, &
                    'Frenet: T·B = 0')
    call check_real(dot_product(nv, bv), 0.0_dp, 1.0e-12_dp, &
                    'Frenet: N·B = 0')
    call check_real(tv(1), -1.0_dp / sqrt(2.0_dp), 1.0e-12_dp, &
                    'Frenet: T = (-1/√2, 0, 1/√2)')
    call check_real(tv(3), 1.0_dp / sqrt(2.0_dp), 1.0e-12_dp, &
                    'Frenet: T_z = 1/√2')
    call check_real(nv(2), -1.0_dp, 1.0e-12_dp, 'Frenet: N = (0, -1, 0)')
    call check_real(bv(1), 1.0_dp / sqrt(2.0_dp), 1.0e-12_dp, &
                    'Frenet: B = (1/√2, 0, 1/√2)')
    call check(frenet_serret_erro('helice', pi_dp / 2.0_dp) < 1.0e-7_dp, &
               'Frenet–Serret: |dT/ds − κN| < 1e-7 (hélice)')
    call check_real(comprimento_arco('circulo', 0.0_dp, pi_dp / 2.0_dp, &
                    1000), pi_dp, 1.0e-9_dp, &
                    'arco: quarto de círculo R=2 = π')
    call check_real(comprimento_arco('helice', 0.0_dp, 2.0_dp * pi_dp, &
                    1000), 2.0_dp * pi_dp * sqrt(2.0_dp), 1.0e-9_dp, &
                    'arco: hélice 1 volta = 2π√2')
    call check_real(comprimento_arco('catenaria', 0.0_dp, 1.0_dp, 1000), &
                    sinh(1.0_dp), 1.0e-9_dp, &
                    'arco: catenária 0..1 = sinh(1)')
    ev = evoluta('circulo', 0.0_dp)
    call check_real(norma(ev), 0.0_dp, 1.0e-12_dp, &
                    'evoluta do círculo é o centro (0, 0, 0)')
    ev = evoluta('circulo', pi_dp / 2.0_dp)
    call check_real(norma(ev), 0.0_dp, 1.0e-12_dp, &
                    'evoluta do círculo em t=π/2 é o centro')
  end subroutine testes_curvas

  ! ---------- Superfícies ----------

  subroutine testes_superficies()
    real(dp) :: e1, f1, g1, e2, f2, g2, k, h, k1, k2
    real(dp) :: ru_num(3), ru_ana(3), rv_num(3), rv_ana(3)
    real(dp), parameter :: hh = 1.0e-6_dp
    ! Esfera R = 2 em (π/2, 0).
    call formas('esfera', pi_dp / 2.0_dp, 0.0_dp, e1, f1, g1, e2, f2, g2)
    call check_real(e1, 4.0_dp, 1.0e-12_dp, 'esfera: E = 4')
    call check_real(f1, 0.0_dp, 1.0e-12_dp, 'esfera: F = 0')
    call check_real(g1, 4.0_dp, 1.0e-12_dp, 'esfera: G = 4')
    call check_real(e2, 2.0_dp, 1.0e-12_dp, 'esfera: e = 2')
    call check_real(g2, 2.0_dp, 1.0e-12_dp, 'esfera: g = 2')
    call curvaturas('esfera', pi_dp / 2.0_dp, 0.0_dp, k, h, k1, k2)
    call check_real(k, 0.25_dp, 1.0e-12_dp, 'esfera: K = 1/4')
    call check_real(h, 0.5_dp, 1.0e-12_dp, 'esfera: H = 1/2')
    call check_real(k1, 0.5_dp, 1.0e-12_dp, 'esfera: k1 = 1/2')
    call check_real(k2, 0.5_dp, 1.0e-12_dp, 'esfera: k2 = 1/2')
    call check(umbilico('esfera', pi_dp / 2.0_dp, 0.0_dp), &
               'esfera: todo ponto é umbílico')
    call curvaturas('esfera', pi_dp / 3.0_dp, 1.0_dp, k, h, k1, k2)
    call check_real(k, 0.25_dp, 1.0e-12_dp, 'esfera: K = 1/4 em (π/3, 1)')
    call check_real(h, 0.5_dp, 1.0e-12_dp, 'esfera: H = 1/2 em (π/3, 1)')
    ! Toro R = 2, r = 1.
    call curvaturas('toro', 0.0_dp, 0.0_dp, k, h, k1, k2)
    call check_real(k, 1.0_dp / 3.0_dp, 1.0e-12_dp, &
                    'toro: K = 1/3 no equador externo')
    call check_real(h, 2.0_dp / 3.0_dp, 1.0e-12_dp, &
                    'toro: H = 2/3 no equador externo')
    call curvaturas('toro', 0.0_dp, pi_dp, k, h, k1, k2)
    call check_real(k, -1.0_dp, 1.0e-12_dp, &
                    'toro: K = -1 no equador interno')
    call check_real(h, 0.0_dp, 1.0e-12_dp, &
                    'toro: H = 0 no equador interno')
    call curvaturas('toro', 0.0_dp, pi_dp / 3.0_dp, k, h, k1, k2)
    call check_real(k, 0.2_dp, 1.0e-12_dp, &
                    'toro: K = cos v/(r(R + r cos v)) em v=π/3')
    call check(.not. umbilico('toro', 0.0_dp, 0.0_dp), &
               'toro: equador externo não é umbílico')
    ! Sela z = x² - y² na origem.
    call curvaturas('sela', 0.0_dp, 0.0_dp, k, h, k1, k2)
    call check_real(k, -4.0_dp, 1.0e-12_dp, 'sela: K = -4 na origem')
    call check_real(h, 0.0_dp, 1.0e-12_dp, 'sela: H = 0 na origem')
    call check_real(k1, 2.0_dp, 1.0e-12_dp, 'sela: k1 = 2 na origem')
    call check_real(k2, -2.0_dp, 1.0e-12_dp, 'sela: k2 = -2 na origem')
    ! Paraboloide z = x² + y² na origem.
    call curvaturas('paraboloide', 0.0_dp, 0.0_dp, k, h, k1, k2)
    call check_real(k, 4.0_dp, 1.0e-12_dp, 'paraboloide: K = 4 na origem')
    call check_real(h, -2.0_dp, 1.0e-12_dp, &
                    'paraboloide: H = -2 na origem (convenção)')
    call check(umbilico('paraboloide', 0.0_dp, 0.0_dp), &
               'paraboloide: origem é umbílico')
    ! Catenoide e helicoide: superfícies mínimas (H = 0).
    call curvaturas('catenoide', 0.0_dp, 0.5_dp, k, h, k1, k2)
    call check_real(h, 0.0_dp, 1.0e-12_dp, 'catenoide: H = 0 em (0, 0.5)')
    call curvaturas('catenoide', 1.0_dp, -1.0_dp, k, h, k1, k2)
    call check_real(h, 0.0_dp, 1.0e-12_dp, 'catenoide: H = 0 em (1, -1)')
    call curvaturas('helicoide', 0.0_dp, 1.0_dp, k, h, k1, k2)
    call check_real(h, 0.0_dp, 1.0e-12_dp, 'helicoide: H = 0 em (0, 1)')
    call check_real(k, -0.25_dp, 1.0e-12_dp, &
                    'helicoide: K = -1/(1+v²)² = -1/4 em (0, 1)')
    call curvaturas('helicoide', 2.0_dp, 0.5_dp, k, h, k1, k2)
    call check_real(h, 0.0_dp, 1.0e-12_dp, 'helicoide: H = 0 em (2, 0.5)')
    call check_real(k, -0.64_dp, 1.0e-12_dp, &
                    'helicoide: K = -1/(1+v²)² = -0.64 em (2, 0.5)')
    ! Derivadas numéricas (diferenças centrais) x analíticas.
    ru_num = (ponto_sup('esfera', pi_dp / 3.0_dp + hh, 1.0_dp) - &
              ponto_sup('esfera', pi_dp / 3.0_dp - hh, 1.0_dp)) / &
             (2.0_dp * hh)
    rv_num = (ponto_sup('esfera', pi_dp / 3.0_dp, 1.0_dp + hh) - &
              ponto_sup('esfera', pi_dp / 3.0_dp, 1.0_dp - hh)) / &
             (2.0_dp * hh)
    call derivadas_num('esfera', pi_dp / 3.0_dp, 1.0_dp, ru_ana, rv_ana)
    call check(norma(ru_num - ru_ana) < 1.0e-7_dp, &
               'esfera: r_u numérico = analítico')
    call check(norma(rv_num - rv_ana) < 1.0e-7_dp, &
               'esfera: r_v numérico = analítico')
  end subroutine testes_superficies

  subroutine derivadas_num(tipo, u, v, ru, rv)
    use superficies, only: derivadas_sup
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: u, v
    real(dp), intent(out) :: ru(3), rv(3)
    real(dp) :: ruu(3), ruv(3), rvv(3), rv2(3)
    call derivadas_sup(tipo, u, v, ru, rv2, ruu, ruv, rvv)
    rv = rv2
  end subroutine derivadas_num

  ! ---------- Geodésicas ----------

  subroutine testes_geodesicas()
    real(dp) :: uf, vf, pf, qf, desv, ee, ec, fech
    call integra_esfera(pi_dp / 2.0_dp, 0.0_dp, 0.0_dp, 0.5_dp, &
                        4.0_dp * pi_dp, 2000, uf, vf, pf, qf, desv, ee)
    call check(desv < 1.0e-9_dp, &
               'geodésica: equador da esfera é estável')
    call check(ee < 1.0e-9_dp, 'geodésica: energia conservada (esfera)')
    call integra_esfera(pi_dp / 2.0_dp, 0.0_dp, &
                        1.0_dp / (2.0_dp * sqrt(2.0_dp)), &
                        1.0_dp / (2.0_dp * sqrt(2.0_dp)), &
                        4.0_dp * pi_dp, 2000, uf, vf, pf, qf, desv, ee)
    fech = sqrt((uf - pi_dp / 2.0_dp) ** 2 + atan2(sin(vf), cos(vf)) ** 2)
    call check(fech < 1.0e-6_dp, &
               'geodésica: círculo máximo fecha após 2πR')
    call integra_toro(0.0_dp, 0.0_dp, sqrt(0.91_dp), 0.1_dp, &
                      5.0_dp, 1000, uf, vf, pf, qf, ee, ec)
    call check(ee < 1.0e-8_dp, 'geodésica: energia conservada (toro)')
    call check(ec < 1.0e-8_dp, 'geodésica: Clairaut conservada (toro)')
  end subroutine testes_geodesicas

  ! ---------- CLI ----------

  subroutine testes_cli()
    integer :: st
    character(len=256) :: linha
    integer :: unit
    call execute_command_line('test -x ./bin/ara333', exitstat=st)
    call check(st == 0, 'CLI: bin/ara333 é executável')
    call execute_command_line('./bin/ara333 --version > /tmp/ara333-v.txt 2>/dev/null', &
                              exitstat=st)
    call check(st == 0, 'CLI: --version sai com código 0')
    open (newunit=unit, file='/tmp/ara333-v.txt', status='old')
    read (unit, '(A)') linha
    close (unit)
    call check(trim(linha) == 'ARA 333 1.0.0', &
               'CLI: --version imprime "ARA 333 1.0.0"')
    call execute_command_line('./bin/ara333 demo > /tmp/ara333-d1.txt 2>/dev/null', &
                              exitstat=st)
    call execute_command_line('./bin/ara333 demo > /tmp/ara333-d2.txt 2>/dev/null', &
                              exitstat=st)
    call execute_command_line('cmp -s /tmp/ara333-d1.txt /tmp/ara333-d2.txt', &
                              exitstat=st)
    call check(st == 0, 'CLI: demo é determinística')
    call execute_command_line('./bin/ara333 comando-invalido >/dev/null 2>&1', &
                              exitstat=st)
    call check(st /= 0, 'CLI: comando inválido sai com código não-zero')
    call execute_command_line('./bin/ara333 >/dev/null 2>&1', exitstat=st)
    call check(st /= 0, 'CLI: sem comando sai com código não-zero')
    call execute_command_line('./bin/ara333 curva invalida >/dev/null 2>&1', &
                              exitstat=st)
    call check(st /= 0, 'CLI: curva inválida sai com código não-zero')
    call execute_command_line('./bin/ara333 curva helice 1.570796 > /tmp/ara333-c.txt 2>/dev/null', &
                              exitstat=st)
    call check(st == 0, 'CLI: curva helice sai com código 0')
    call check(arquivo_contem('/tmp/ara333-c.txt', '0.500000'), &
               'CLI: curva helice mostra κ = 0.500000')
    call execute_command_line('./bin/ara333 superficie esfera 1.570796 0 > /tmp/ara333-s.txt 2>/dev/null', &
                              exitstat=st)
    call check(st == 0, 'CLI: superficie esfera sai com código 0')
    call check(arquivo_contem('/tmp/ara333-s.txt', '0.250000'), &
               'CLI: superficie esfera mostra K = 0.250000')
  end subroutine testes_cli

  ! Verdadeiro quando o arquivo contém o pedaço de texto.
  function arquivo_contem(caminho, pedaco) result(ok)
    character(len=*), intent(in) :: caminho, pedaco
    logical :: ok
    character(len=512) :: linha
    integer :: unit, ios
    ok = .false.
    open (newunit=unit, file=caminho, status='old', iostat=ios)
    if (ios /= 0) return
    do
      read (unit, '(A)', iostat=ios) linha
      if (ios /= 0) exit
      if (index(linha, pedaco) > 0) then
        ok = .true.
        exit
      end if
    end do
    close (unit)
  end function arquivo_contem

  ! ---------- Web (despachante, sem socket) ----------

  subroutine testes_web()
    integer :: status
    character(len=:), allocatable :: tipo, corpo
    call responder('GET', '/', '', status, tipo, corpo)
    call check(status == 200, 'web: GET / retorna 200')
    call check_contem(corpo, 'ARA 333', 'web: página inicial menciona ARA 333')
    call responder('GET', '/api/curva', 'tipo=helice', status, tipo, corpo)
    call check(status == 200, 'web: GET /api/curva?tipo=helice retorna 200')
    call check_contem(corpo, '0.500000', 'web: API curva mostra κ = 0.500000')
    call check_contem(corpo, '"torsao": 0.500000', &
                      'web: API curva mostra τ = 0.500000')
    call responder('GET', '/api/curva', '', status, tipo, corpo)
    call check(status == 400, 'web: /api/curva sem tipo retorna 400')
    call responder('GET', '/api/curva', 'tipo=invalido', status, tipo, corpo)
    call check(status == 400, 'web: /api/curva com tipo inválido retorna 400')
    call responder('GET', '/api/superficie', 'tipo=toro&u=0&v=0', &
                   status, tipo, corpo)
    call check(status == 200, 'web: GET /api/superficie?tipo=toro retorna 200')
    call check_contem(corpo, '0.333333', 'web: API toro mostra K = 0.333333')
    call responder('GET', '/api/superficie', &
                   'tipo=esfera&u=1.570796&v=0', status, tipo, corpo)
    call check(status == 200, 'web: GET /api/superficie esfera retorna 200')
    call check_contem(corpo, '"K": 0.250000', 'web: API esfera mostra K = 0.25')
    call responder('GET', '/api/geodesica', 'superficie=esfera', &
                   status, tipo, corpo)
    call check(status == 200, 'web: GET /api/geodesica esfera retorna 200')
    call responder('GET', '/api/geodesica', 'superficie=toro', &
                   status, tipo, corpo)
    call check(status == 200, 'web: GET /api/geodesica toro retorna 200')
    call responder('GET', '/api/geodesica', '', status, tipo, corpo)
    call check(status == 400, 'web: /api/geodesica sem parâmetro retorna 400')
    call responder('GET', '/api/curva.svg', '', status, tipo, corpo)
    call check(status == 200, 'web: GET /api/curva.svg retorna 200')
    call check_contem(corpo, '<svg', 'web: curva.svg é um SVG')
    call check_contem(corpo, 'ARA 333', 'web: curva.svg menciona ARA 333')
    call responder('GET', '/api/inexistente', '', status, tipo, corpo)
    call check(status == 404, 'web: rota desconhecida retorna 404')
    call responder('POST', '/', '', status, tipo, corpo)
    call check(status == 405, 'web: POST retorna 405')
  end subroutine testes_web

  ! ---------- SVG e README ----------

  subroutine testes_svg_readme()
    character(len=:), allocatable :: svg, bloco
    character(len=2048) :: linha
    integer :: unit, ios
    logical :: dentro
    svg = curva_svg()
    call check_contem(svg, '<svg', 'SVG: curva_svg contém <svg>')
    call check_contem(svg, '</svg>', 'SVG: curva_svg contém </svg>')
    call check_contem(svg, '>T<', 'SVG: curva_svg marca o vetor T')
    call check_contem(svg, '>N<', 'SVG: curva_svg marca o vetor N')
    call check_contem(svg, '>B<', 'SVG: curva_svg marca o vetor B')
    call check(arquivo_igual(svg, 'assets/curva.svg'), &
               'SVG: assets/curva.svg é igual à saída de curva-svg')
    ! README: bloco de demo byte a byte igual à saída real.
    bloco = ''
    dentro = .false.
    open (newunit=unit, file='README.md', status='old', iostat=ios)
    call check(ios == 0, 'README: README.md existe')
    if (ios == 0) then
      do
        read (unit, '(A)', iostat=ios) linha
        if (ios /= 0) exit
        if (trim(linha) == '```text') then
          dentro = .true.
          cycle
        end if
        if (dentro .and. trim(linha) == '```') exit
        if (dentro) bloco = bloco // trim(linha) // new_line('a')
      end do
      close (unit)
      call check(bloco == demo_texto(), &
                 'README: bloco de demo é igual à saída real')
    end if
  end subroutine testes_svg_readme

  ! Verdadeiro quando o conteúdo do arquivo é igual à string.
  function arquivo_igual(texto, caminho) result(ok)
    character(len=*), intent(in) :: texto, caminho
    logical :: ok
    character(len=:), allocatable :: conteudo
    character(len=2048) :: linha
    integer :: unit, ios
    ok = .false.
    open (newunit=unit, file=caminho, status='old', iostat=ios)
    if (ios /= 0) return
    conteudo = ''
    do
      read (unit, '(A)', iostat=ios) linha
      if (ios /= 0) exit
      conteudo = conteudo // trim(linha) // new_line('a')
    end do
    close (unit)
    ok = (conteudo == texto)
  end function arquivo_igual

end program test_ara333
