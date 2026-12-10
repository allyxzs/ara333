! superficies.f90 — superfícies parametrizadas do ARA 333.
!
! ARA 333 — Geometria Diferencial, por allyxzs.
! Superfícies: esfera, toro, sela, paraboloide elíptico, helicoide e
! catenoide. Primeira forma fundamental (E, F, G), segunda forma
! (e, f, g), curvatura gaussiana K, curvatura média H, curvaturas
! principais e pontos umbílicos.
!
! CONVENÇÃO DE SINAL (documentada): a normal é
!   n = (r_u x r_v) / |r_u x r_v|
! e a segunda forma usa II = -<dN, dr>, isto é,
!   e = -r_uu·n,  f = -r_uv·n,  g = -r_vv·n.
! Com isso, superfícies convexas vistas a partir da ponta da normal
! têm curvaturas principais positivas: a esfera de raio R com a normal
! exterior tem K = 1/R² e H = +1/R. A curvatura gaussiana K não depende
! da orientação da normal; H troca de sinal com ela.
module superficies
  use iso_fortran_env, only: real64
  use curvas, only: dp, pi_dp, cruz, norma
  implicit none
  private

  public :: superficie_valida, ponto_sup, derivadas_sup, formas
  public :: curvaturas, umbilico

contains

  ! Verdadeiro quando o tipo de superfície existe.
  pure function superficie_valida(tipo) result(ok)
    character(len=*), intent(in) :: tipo
    logical :: ok
    select case (trim(tipo))
    case ('esfera', 'toro', 'sela', 'paraboloide', 'helicoide', 'catenoide')
      ok = .true.
    case default
      ok = .false.
    end select
  end function superficie_valida

  ! Ponto r(u, v) da superfície.
  pure function ponto_sup(tipo, u, v) result(r)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: u, v
    real(dp) :: r(3)
    real(dp) :: w
    select case (trim(tipo))
    case ('esfera')
      ! Esfera de raio 2: u polar, v azimute.
      r = [2.0_dp * sin(u) * cos(v), 2.0_dp * sin(u) * sin(v), &
           2.0_dp * cos(u)]
    case ('toro')
      ! Toro R = 2, r = 1: u volta ao eixo z, v volta ao tubo.
      w = 2.0_dp + cos(v)
      r = [w * cos(u), w * sin(u), sin(v)]
    case ('sela')
      ! Sela z = x² - y².
      r = [u, v, u * u - v * v]
    case ('paraboloide')
      ! Paraboloide elíptico z = x² + y².
      r = [u, v, u * u + v * v]
    case ('helicoide')
      ! Helicoide: u ângulo, v raio.
      r = [v * cos(u), v * sin(u), u]
    case ('catenoide')
      ! Catenoide: u ângulo, v altura.
      r = [cosh(v) * cos(u), cosh(v) * sin(u), v]
    case default
      r = [0.0_dp, 0.0_dp, 0.0_dp]
    end select
  end function ponto_sup

  ! Derivadas parciais analíticas: r_u, r_v, r_uu, r_uv, r_vv.
  pure subroutine derivadas_sup(tipo, u, v, ru, rv, ruu, ruv, rvv)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: u, v
    real(dp), intent(out) :: ru(3), rv(3), ruu(3), ruv(3), rvv(3)
    real(dp) :: w
    select case (trim(tipo))
    case ('esfera')
      ru = [2.0_dp * cos(u) * cos(v), 2.0_dp * cos(u) * sin(v), &
            -2.0_dp * sin(u)]
      rv = [-2.0_dp * sin(u) * sin(v), 2.0_dp * sin(u) * cos(v), 0.0_dp]
      ruu = [-2.0_dp * sin(u) * cos(v), -2.0_dp * sin(u) * sin(v), &
             -2.0_dp * cos(u)]
      ruv = [-2.0_dp * cos(u) * sin(v), 2.0_dp * cos(u) * cos(v), 0.0_dp]
      rvv = [-2.0_dp * sin(u) * cos(v), -2.0_dp * sin(u) * sin(v), 0.0_dp]
    case ('toro')
      w = 2.0_dp + cos(v)
      ru = [-w * sin(u), w * cos(u), 0.0_dp]
      rv = [-sin(v) * cos(u), -sin(v) * sin(u), cos(v)]
      ruu = [-w * cos(u), -w * sin(u), 0.0_dp]
      ruv = [sin(v) * sin(u), -sin(v) * cos(u), 0.0_dp]
      rvv = [-cos(v) * cos(u), -cos(v) * sin(u), -sin(v)]
    case ('sela')
      ru = [1.0_dp, 0.0_dp, 2.0_dp * u]
      rv = [0.0_dp, 1.0_dp, -2.0_dp * v]
      ruu = [0.0_dp, 0.0_dp, 2.0_dp]
      ruv = [0.0_dp, 0.0_dp, 0.0_dp]
      rvv = [0.0_dp, 0.0_dp, -2.0_dp]
    case ('paraboloide')
      ru = [1.0_dp, 0.0_dp, 2.0_dp * u]
      rv = [0.0_dp, 1.0_dp, 2.0_dp * v]
      ruu = [0.0_dp, 0.0_dp, 2.0_dp]
      ruv = [0.0_dp, 0.0_dp, 0.0_dp]
      rvv = [0.0_dp, 0.0_dp, 2.0_dp]
    case ('helicoide')
      ru = [-v * sin(u), v * cos(u), 1.0_dp]
      rv = [cos(u), sin(u), 0.0_dp]
      ruu = [-v * cos(u), -v * sin(u), 0.0_dp]
      ruv = [-sin(u), cos(u), 0.0_dp]
      rvv = [0.0_dp, 0.0_dp, 0.0_dp]
    case ('catenoide')
      ru = [-cosh(v) * sin(u), cosh(v) * cos(u), 0.0_dp]
      rv = [sinh(v) * cos(u), sinh(v) * sin(u), 1.0_dp]
      ruu = [-cosh(v) * cos(u), -cosh(v) * sin(u), 0.0_dp]
      ruv = [-sinh(v) * sin(u), sinh(v) * cos(u), 0.0_dp]
      rvv = [cosh(v) * cos(u), cosh(v) * sin(u), 0.0_dp]
    case default
      ru = [0.0_dp, 0.0_dp, 0.0_dp]
      rv = [0.0_dp, 0.0_dp, 0.0_dp]
      ruu = [0.0_dp, 0.0_dp, 0.0_dp]
      ruv = [0.0_dp, 0.0_dp, 0.0_dp]
      rvv = [0.0_dp, 0.0_dp, 0.0_dp]
    end select
  end subroutine derivadas_sup

  ! Primeira forma (E, F, G) e segunda forma (e, f, g) no ponto.
  pure subroutine formas(tipo, u, v, e1, f1, g1, e2, f2, g2)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: u, v
    real(dp), intent(out) :: e1, f1, g1, e2, f2, g2
    real(dp) :: ru(3), rv(3), ruu(3), ruv(3), rvv(3), n(3)
    call derivadas_sup(tipo, u, v, ru, rv, ruu, ruv, rvv)
    e1 = dot_product(ru, ru)
    f1 = dot_product(ru, rv)
    g1 = dot_product(rv, rv)
    n = cruz(ru, rv) / norma(cruz(ru, rv))
    e2 = -dot_product(ruu, n)
    f2 = -dot_product(ruv, n)
    g2 = -dot_product(rvv, n)
  end subroutine formas

  ! Curvatura gaussiana K, curvatura média H e curvaturas principais.
  pure subroutine curvaturas(tipo, u, v, k, h, k1, k2)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: u, v
    real(dp), intent(out) :: k, h, k1, k2
    real(dp) :: e1, f1, g1, e2, f2, g2, den, disc
    call formas(tipo, u, v, e1, f1, g1, e2, f2, g2)
    den = e1 * g1 - f1 * f1
    k = (e2 * g2 - f2 * f2) / den
    h = (e2 * g1 - 2.0_dp * f2 * f1 + g2 * e1) / (2.0_dp * den)
    disc = sqrt(max(h * h - k, 0.0_dp))
    k1 = h + disc
    k2 = h - disc
  end subroutine curvaturas

  ! Verdadeiro quando o ponto é umbílico (k1 = k2, a menos de 1e-9).
  pure function umbilico(tipo, u, v) result(ok)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: u, v
    logical :: ok
    real(dp) :: k, h, k1, k2
    call curvaturas(tipo, u, v, k, h, k1, k2)
    ok = abs(k1 - k2) < 1.0e-9_dp
  end function umbilico

end module superficies
