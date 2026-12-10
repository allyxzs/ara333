! demo.f90 — demonstração determinística do ARA 333.
!
! ARA 333 — Geometria Diferencial, por allyxzs.
! A saída é determinística: o bloco de demo do README é byte a byte
! igual à saída de `bin/ara333 demo`.
module demo
  use iso_fortran_env, only: real64
  use curvas, only: dp, pi_dp, curvatura, torsao, frenet, &
                    comprimento_arco, frenet_serret_erro
  use superficies, only: curvaturas
  use geodesicas, only: integra_esfera, integra_toro
  implicit none
  private

  public :: demo_texto, fmt, fmt_sci, fmt_vetor

contains

  ! Formata um real com 6 casas decimais (JSON e demo).
  ! O F0.6 do gfortran omite o zero antes do ponto; recolocamos.
  function fmt(x) result(s)
    real(dp), intent(in) :: x
    character(len=:), allocatable :: s
    character(len=32) :: buf
    write (buf, '(F0.6)') x
    buf = adjustl(buf)
    if (buf(1:1) == '.') then
      s = '0' // trim(buf)
    else if (buf(1:2) == '-.') then
      s = '-0' // trim(buf(2:))
    else
      s = trim(buf)
    end if
  end function fmt

  ! Formata um real em notação científica (erros numéricos).
  function fmt_sci(x) result(s)
    real(dp), intent(in) :: x
    character(len=:), allocatable :: s
    character(len=32) :: buf
    write (buf, '(ES10.3)') x
    s = trim(adjustl(buf))
  end function fmt_sci

  ! Formata um vetor (x, y, z) com 6 casas decimais.
  function fmt_vetor(v) result(s)
    real(dp), intent(in) :: v(3)
    character(len=:), allocatable :: s
    s = '(' // fmt(v(1)) // ', ' // fmt(v(2)) // ', ' // fmt(v(3)) // ')'
  end function fmt_vetor

  ! Devolve o texto completo da demonstração.
  function demo_texto() result(txt)
    character(len=:), allocatable :: txt
    real(dp) :: tv(3), nv(3), bv(3)
    real(dp) :: k, h, k1, k2, erro_fs
    real(dp) :: uf, vf, pf, qf, desv, ee, ec, fech
    character(len=:), allocatable :: nl
    nl = new_line('a')

    txt = ''
    txt = txt // 'ARA 333 — Geometria Diferencial' // nl
    txt = txt // 'Onde o espaço se curva.' // nl
    txt = txt // nl
    txt = txt // '== Curvas ==' // nl
    txt = txt // 'Hélice (r=1, passo 2π): κ = ' // &
          fmt(curvatura('helice', 1.0_dp)) // '; τ = ' // &
          fmt(torsao('helice', 1.0_dp)) // nl
    txt = txt // 'Círculo (R=2): κ = ' // &
          fmt(curvatura('circulo', 0.0_dp)) // '; τ = ' // &
          fmt(torsao('circulo', 0.0_dp)) // nl
    txt = txt // 'Catenária em t=0: κ = ' // &
          fmt(curvatura('catenaria', 0.0_dp)) // nl
    txt = txt // 'Cicloide em t=π: κ = ' // &
          fmt(curvatura('cicloide', pi_dp)) // nl
    txt = txt // 'Espiral logarítmica em t=0: κ = ' // &
          fmt(curvatura('espiral', 0.0_dp)) // nl
    txt = txt // 'Comprimento de arco da hélice (1 volta): ' // &
          fmt(comprimento_arco('helice', 0.0_dp, 2.0_dp * pi_dp, 1000)) // nl
    call frenet('helice', pi_dp / 2.0_dp, tv, nv, bv)
    txt = txt // 'Triedro de Frenet da hélice em t=π/2:' // nl
    txt = txt // '  T = ' // fmt_vetor(tv) // nl
    txt = txt // '  N = ' // fmt_vetor(nv) // nl
    txt = txt // '  B = ' // fmt_vetor(bv) // nl
    erro_fs = frenet_serret_erro('helice', pi_dp / 2.0_dp)
    txt = txt // 'Frenet–Serret (hélice): |dT/ds − κN| = ' // &
          fmt_sci(erro_fs) // nl
    txt = txt // nl
    txt = txt // '== Superfícies ==' // nl
    call curvaturas('esfera', pi_dp / 2.0_dp, 0.0_dp, k, h, k1, k2)
    txt = txt // 'Esfera (R=2): K = ' // fmt(k) // '; H = ' // fmt(h) // nl
    call curvaturas('toro', 0.0_dp, 0.0_dp, k, h, k1, k2)
    txt = txt // 'Toro (R=2, r=1) no equador externo: K = ' // fmt(k) // &
          '; H = ' // fmt(h) // nl
    call curvaturas('toro', 0.0_dp, pi_dp, k, h, k1, k2)
    txt = txt // 'Toro no equador interno: K = ' // fmt(k) // &
          '; H = ' // fmt(h) // nl
    call curvaturas('sela', 0.0_dp, 0.0_dp, k, h, k1, k2)
    txt = txt // 'Sela na origem: K = ' // fmt(k) // '; H = ' // fmt(h) // nl
    call curvaturas('catenoide', 0.0_dp, 0.5_dp, k, h, k1, k2)
    txt = txt // 'Catenoide: H = ' // fmt(h) // ' (mínima)' // nl
    call curvaturas('helicoide', 0.0_dp, 1.0_dp, k, h, k1, k2)
    txt = txt // 'Helicoide: H = ' // fmt(h) // ' (mínima)' // nl
    call curvaturas('paraboloide', 0.0_dp, 0.0_dp, k, h, k1, k2)
    txt = txt // 'Paraboloide z = x² + y² na origem: K = ' // fmt(k) // &
          '; H = ' // fmt(h) // ' (umbílico)' // nl
    txt = txt // nl
    txt = txt // '== Geodésicas ==' // nl
    call integra_esfera(pi_dp / 2.0_dp, 0.0_dp, 0.0_dp, 0.5_dp, &
                        4.0_dp * pi_dp, 2000, uf, vf, pf, qf, desv, ee)
    txt = txt // 'Esfera: geodésica do equador permanece no equador ' // &
          '(desvio máx. ' // fmt_sci(desv) // ')' // nl
    call integra_esfera(pi_dp / 2.0_dp, 0.0_dp, &
                        1.0_dp / (2.0_dp * sqrt(2.0_dp)), &
                        1.0_dp / (2.0_dp * sqrt(2.0_dp)), &
                        4.0_dp * pi_dp, 2000, uf, vf, pf, qf, desv, ee)
    fech = sqrt((uf - pi_dp / 2.0_dp) ** 2 + atan2(sin(vf), cos(vf)) ** 2)
    txt = txt // 'Esfera: círculo máximo fecha após 2πR (erro ' // &
          fmt_sci(fech) // ')' // nl
    call integra_toro(0.0_dp, 0.0_dp, sqrt(0.91_dp), 0.1_dp, &
                      5.0_dp, 1000, uf, vf, pf, qf, ee, ec)
    txt = txt // 'Toro: energia e Clairaut conservadas (erro ' // &
          fmt_sci(max(ee, ec)) // ')' // nl
  end function demo_texto

end module demo
