! curvas.f90 — curvas parametrizadas do ARA 333.
!
! ARA 333 — Geometria Diferencial, por allyxzs.
! Curvas: círculo, hélice, catenária, cicloide e espiral logarítmica.
! Tudo em dupla precisão (real64), com valores exatos e verificáveis:
! velocidade, aceleração, jerk, curvatura κ, torção τ, triedro de
! Frenet (T, N, B), comprimento de arco por Simpson e evoluta.
module curvas
  use iso_fortran_env, only: real64
  implicit none
  private

  public :: dp, pi_dp
  public :: curva_valida, ponto_curva, velocidade_curva, aceleracao_curva
  public :: jerk_curva, curvatura, torsao, frenet, comprimento_arco
  public :: evoluta, frenet_serret_erro, cruz, norma

  integer, parameter :: dp = real64
  real(dp), parameter :: pi_dp = acos(-1.0_dp)

contains

  ! Produto vetorial a x b.
  pure function cruz(a, b) result(c)
    real(dp), intent(in) :: a(3), b(3)
    real(dp) :: c(3)
    c(1) = a(2) * b(3) - a(3) * b(2)
    c(2) = a(3) * b(1) - a(1) * b(3)
    c(3) = a(1) * b(2) - a(2) * b(1)
  end function cruz

  ! Norma euclidiana.
  pure function norma(a) result(n)
    real(dp), intent(in) :: a(3)
    real(dp) :: n
    n = sqrt(dot_product(a, a))
  end function norma

  ! Verdadeiro quando o tipo de curva existe.
  pure function curva_valida(tipo) result(ok)
    character(len=*), intent(in) :: tipo
    logical :: ok
    select case (trim(tipo))
    case ('circulo', 'helice', 'catenaria', 'cicloide', 'espiral')
      ok = .true.
    case default
      ok = .false.
    end select
  end function curva_valida

  ! Ponto r(t) da curva.
  pure function ponto_curva(tipo, t) result(r)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: t
    real(dp) :: r(3)
    real(dp) :: a
    a = 0.2_dp
    select case (trim(tipo))
    case ('circulo')
      ! Círculo de raio 2 no plano xy.
      r = [2.0_dp * cos(t), 2.0_dp * sin(t), 0.0_dp]
    case ('helice')
      ! Hélice de raio 1 e passo 2π: r(t) = (cos t, sin t, t).
      r = [cos(t), sin(t), t]
    case ('catenaria')
      ! Catenária y = cosh t.
      r = [t, cosh(t), 0.0_dp]
    case ('cicloide')
      ! Cicloide de raio 1: r(t) = (t - sin t, 1 - cos t, 0).
      r = [t - sin(t), 1.0_dp - cos(t), 0.0_dp]
    case ('espiral')
      ! Espiral logarítmica r = e^(0.2 t) no plano xy.
      r = [exp(a * t) * cos(t), exp(a * t) * sin(t), 0.0_dp]
    case default
      r = [0.0_dp, 0.0_dp, 0.0_dp]
    end select
  end function ponto_curva

  ! Velocidade r'(t).
  pure function velocidade_curva(tipo, t) result(v)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: t
    real(dp) :: v(3)
    real(dp) :: a
    a = 0.2_dp
    select case (trim(tipo))
    case ('circulo')
      v = [-2.0_dp * sin(t), 2.0_dp * cos(t), 0.0_dp]
    case ('helice')
      v = [-sin(t), cos(t), 1.0_dp]
    case ('catenaria')
      v = [1.0_dp, sinh(t), 0.0_dp]
    case ('cicloide')
      v = [1.0_dp - cos(t), sin(t), 0.0_dp]
    case ('espiral')
      v = [exp(a * t) * (a * cos(t) - sin(t)), &
           exp(a * t) * (a * sin(t) + cos(t)), 0.0_dp]
    case default
      v = [0.0_dp, 0.0_dp, 0.0_dp]
    end select
  end function velocidade_curva

  ! Aceleração r''(t).
  pure function aceleracao_curva(tipo, t) result(ac)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: t
    real(dp) :: ac(3)
    real(dp) :: a
    a = 0.2_dp
    select case (trim(tipo))
    case ('circulo')
      ac = [-2.0_dp * cos(t), -2.0_dp * sin(t), 0.0_dp]
    case ('helice')
      ac = [-cos(t), -sin(t), 0.0_dp]
    case ('catenaria')
      ac = [0.0_dp, cosh(t), 0.0_dp]
    case ('cicloide')
      ac = [sin(t), cos(t), 0.0_dp]
    case ('espiral')
      ac = [exp(a * t) * ((a * a - 1.0_dp) * cos(t) - 2.0_dp * a * sin(t)), &
            exp(a * t) * ((a * a - 1.0_dp) * sin(t) + 2.0_dp * a * cos(t)), &
            0.0_dp]
    case default
      ac = [0.0_dp, 0.0_dp, 0.0_dp]
    end select
  end function aceleracao_curva

  ! Jerk r'''(t).
  pure function jerk_curva(tipo, t) result(j)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: t
    real(dp) :: j(3)
    real(dp) :: a
    a = 0.2_dp
    select case (trim(tipo))
    case ('circulo')
      j = [2.0_dp * sin(t), -2.0_dp * cos(t), 0.0_dp]
    case ('helice')
      j = [sin(t), -cos(t), 0.0_dp]
    case ('catenaria')
      j = [0.0_dp, sinh(t), 0.0_dp]
    case ('cicloide')
      j = [cos(t), -sin(t), 0.0_dp]
    case ('espiral')
      j = [exp(a * t) * ((a * (a * a - 1.0_dp) - 2.0_dp * a) * cos(t) &
           - (a * 2.0_dp * a + (a * a - 1.0_dp)) * sin(t)), &
           exp(a * t) * ((a * (a * a - 1.0_dp) - 2.0_dp * a) * sin(t) &
           + (a * 2.0_dp * a + (a * a - 1.0_dp)) * cos(t)), &
           0.0_dp]
    case default
      j = [0.0_dp, 0.0_dp, 0.0_dp]
    end select
  end function jerk_curva

  ! Curvatura κ = |r' x r''| / |r'|³.
  pure function curvatura(tipo, t) result(k)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: t
    real(dp) :: k
    real(dp) :: v(3), ac(3)
    v = velocidade_curva(tipo, t)
    ac = aceleracao_curva(tipo, t)
    k = norma(cruz(v, ac)) / norma(v) ** 3
  end function curvatura

  ! Torção τ = ((r' x r'') · r''') / |r' x r''|². Zero para curvas planas.
  pure function torsao(tipo, t) result(ta)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: t
    real(dp) :: ta
    real(dp) :: v(3), ac(3), j(3), cr(3)
    v = velocidade_curva(tipo, t)
    ac = aceleracao_curva(tipo, t)
    j = jerk_curva(tipo, t)
    cr = cruz(v, ac)
    if (norma(cr) < 1.0e-14_dp) then
      ta = 0.0_dp
    else
      ta = dot_product(cr, j) / dot_product(cr, cr)
    end if
  end function torsao

  ! Triedro de Frenet: T = r'/|r'|, B = (r' x r'')/|r' x r''|, N = B x T.
  pure subroutine frenet(tipo, t, tv, nv, bv)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: t
    real(dp), intent(out) :: tv(3), nv(3), bv(3)
    real(dp) :: v(3), ac(3), cr(3)
    v = velocidade_curva(tipo, t)
    ac = aceleracao_curva(tipo, t)
    tv = v / norma(v)
    cr = cruz(v, ac)
    bv = cr / norma(cr)
    nv = cruz(bv, tv)
  end subroutine frenet

  ! Comprimento de arco de a até b pela regra de Simpson (n intervalos).
  function comprimento_arco(tipo, a, b, n) result(s)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: a, b
    integer, intent(in) :: n
    real(dp) :: s
    integer :: i, nn
    real(dp) :: h, t, soma
    nn = n
    if (mod(nn, 2) /= 0) nn = nn + 1
    h = (b - a) / real(nn, dp)
    soma = norma(velocidade_curva(tipo, a)) + &
           norma(velocidade_curva(tipo, b))
    do i = 1, nn - 1
      t = a + real(i, dp) * h
      if (mod(i, 2) == 0) then
        soma = soma + 2.0_dp * norma(velocidade_curva(tipo, t))
      else
        soma = soma + 4.0_dp * norma(velocidade_curva(tipo, t))
      end if
    end do
    s = soma * h / 3.0_dp
  end function comprimento_arco

  ! Evoluta (lugar dos centros de curvatura) de curva plana: r + N/κ.
  pure function evoluta(tipo, t) result(e)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: t
    real(dp) :: e(3)
    real(dp) :: r(3), tv(3), nv(3), bv(3), k
    r = ponto_curva(tipo, t)
    call frenet(tipo, t, tv, nv, bv)
    k = curvatura(tipo, t)
    e = r + nv / k
  end function evoluta

  ! Erro numérico da primeira fórmula de Frenet–Serret, dT/ds = κN,
  ! com dT/ds por diferenças centrais em t (h = 1e-5).
  function frenet_serret_erro(tipo, t) result(erro)
    character(len=*), intent(in) :: tipo
    real(dp), intent(in) :: t
    real(dp) :: erro
    real(dp), parameter :: h = 1.0e-5_dp
    real(dp) :: t1(3), n1(3), b1(3), t2(3), n2(3), b2(3)
    real(dp) :: tv(3), nv(3), bv(3), dtds(3), k
    call frenet(tipo, t + h, t1, n1, b1)
    call frenet(tipo, t - h, t2, n2, b2)
    call frenet(tipo, t, tv, nv, bv)
    dtds = (t1 - t2) / (2.0_dp * h * norma(velocidade_curva(tipo, t)))
    k = curvatura(tipo, t)
    erro = norma(dtds - k * nv)
  end function frenet_serret_erro

end module curvas
