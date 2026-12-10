! geodesicas.f90 — geodésicas do ARA 333.
!
! ARA 333 — Geometria Diferencial, por allyxzs.
! Integração RK4 das equações geodésicas na esfera (R = 2) e no toro
! (R = 2, r = 1), com verificação de energia e da constante de Clairaut.
!
! Esfera (u polar, v azimute): E = R², G = R² sin²u.
!   u'' = sin u cos u (v')²
!   v'' = -2 cot u u' v'
!   Clairaut: G v' = R² sin²u v' é constante.
! Toro (u volta ao eixo, v volta ao tubo): E = (R + r cos v)², G = r².
!   u'' = 2 r sin v / (R + r cos v) u' v'
!   v'' = -(R + r cos v) sin v / r (u')²
!   Clairaut: E u' = (R + r cos v)² u' é constante.
module geodesicas
  use iso_fortran_env, only: real64
  use curvas, only: dp, pi_dp
  implicit none
  private

  public :: integra_esfera, integra_toro

contains

  ! Derivadas do estado (u, v, p = u', q = v') na esfera.
  pure subroutine deriv_esfera(y, dyds)
    real(dp), intent(in) :: y(4)
    real(dp), intent(out) :: dyds(4)
    real(dp) :: u, p, q
    u = y(1)
    p = y(3)
    q = y(4)
    dyds(1) = p
    dyds(2) = q
    dyds(3) = sin(u) * cos(u) * q * q
    dyds(4) = -2.0_dp * cos(u) / sin(u) * p * q
  end subroutine deriv_esfera

  ! Derivadas do estado (u, v, p = u', q = v') no toro (R = 2, r = 1).
  pure subroutine deriv_toro(y, dyds)
    real(dp), intent(in) :: y(4)
    real(dp), intent(out) :: dyds(4)
    real(dp) :: v, p, q, w
    v = y(2)
    p = y(3)
    q = y(4)
    w = 2.0_dp + cos(v)
    dyds(1) = p
    dyds(2) = q
    dyds(3) = 2.0_dp * sin(v) / w * p * q
    dyds(4) = -w * sin(v) * p * p
  end subroutine deriv_toro

  ! Um passo RK4 genérico.
  pure subroutine passo_rk4(deriv, y, h, ynovo)
    interface
      pure subroutine deriv(y, dyds)
        import :: dp
        real(dp), intent(in) :: y(4)
        real(dp), intent(out) :: dyds(4)
      end subroutine deriv
    end interface
    real(dp), intent(in) :: y(4), h
    real(dp), intent(out) :: ynovo(4)
    real(dp) :: k1(4), k2(4), k3(4), k4(4)
    call deriv(y, k1)
    call deriv(y + 0.5_dp * h * k1, k2)
    call deriv(y + 0.5_dp * h * k2, k3)
    call deriv(y + h * k3, k4)
    ynovo = y + h * (k1 + 2.0_dp * k2 + 2.0_dp * k3 + k4) / 6.0_dp
  end subroutine passo_rk4

  ! Integra a geodésica na esfera de (u0, v0) com velocidades (p0, q0)
  ! até s_final, em n passos. Devolve o estado final, o maior desvio de
  ! u em relação a u0 e o maior erro relativo de energia (deve ser 1).
  subroutine integra_esfera(u0, v0, p0, q0, s_final, n, &
                            uf, vf, pf, qf, desvio_max, erro_energia)
    real(dp), intent(in) :: u0, v0, p0, q0, s_final
    integer, intent(in) :: n
    real(dp), intent(out) :: uf, vf, pf, qf, desvio_max, erro_energia
    real(dp) :: y(4), ynovo(4), h, e0, e1
    integer :: i
    h = s_final / real(n, dp)
    y = [u0, v0, p0, q0]
    ! Energia: R² p² + R² sin²u q² (R = 2).
    e0 = 4.0_dp * p0 * p0 + 4.0_dp * sin(u0) ** 2 * q0 * q0
    desvio_max = 0.0_dp
    erro_energia = 0.0_dp
    do i = 1, n
      call passo_rk4(deriv_esfera, y, h, ynovo)
      y = ynovo
      desvio_max = max(desvio_max, abs(y(1) - u0))
      e1 = 4.0_dp * y(3) * y(3) + 4.0_dp * sin(y(1)) ** 2 * y(4) * y(4)
      erro_energia = max(erro_energia, abs(e1 - e0) / e0)
    end do
    uf = y(1)
    vf = y(2)
    pf = y(3)
    qf = y(4)
  end subroutine integra_esfera

  ! Integra a geodésica no toro de (u0, v0) com velocidades (p0, q0)
  ! até s_final, em n passos. Devolve o estado final, o maior erro
  ! relativo de energia e o maior erro relativo da constante de Clairaut
  ! C = (R + r cos v)² u'.
  subroutine integra_toro(u0, v0, p0, q0, s_final, n, &
                          uf, vf, pf, qf, erro_energia, erro_clairaut)
    real(dp), intent(in) :: u0, v0, p0, q0, s_final
    integer, intent(in) :: n
    real(dp), intent(out) :: uf, vf, pf, qf, erro_energia, erro_clairaut
    real(dp) :: y(4), ynovo(4), h, e0, e1, c0, c1, w
    integer :: i
    h = s_final / real(n, dp)
    y = [u0, v0, p0, q0]
    ! Energia: (R + r cos v)² p² + r² q² (R = 2, r = 1).
    w = 2.0_dp + cos(v0)
    e0 = w * w * p0 * p0 + q0 * q0
    c0 = w * w * p0
    erro_energia = 0.0_dp
    erro_clairaut = 0.0_dp
    do i = 1, n
      call passo_rk4(deriv_toro, y, h, ynovo)
      y = ynovo
      w = 2.0_dp + cos(y(2))
      e1 = w * w * y(3) * y(3) + y(4) * y(4)
      c1 = w * w * y(3)
      erro_energia = max(erro_energia, abs(e1 - e0) / e0)
      if (abs(c0) > 1.0e-12_dp) then
        erro_clairaut = max(erro_clairaut, abs(c1 - c0) / abs(c0))
      end if
    end do
    uf = y(1)
    vf = y(2)
    pf = y(3)
    qf = y(4)
  end subroutine integra_toro

end module geodesicas
