! Linguagem principal: Fortran.
! main.f90 — ponto de entrada do ARA 333.
!
! ARA 333 — Geometria Diferencial, por allyxzs.
! CLI: demo, --version, curva, superficie, geodesica, curva-svg, serve.
! Uso inválido sai com código diferente de zero e mensagem em português.
program ara333
  use iso_fortran_env, only: real64
  use curvas, only: dp, pi_dp, curva_valida, ponto_curva, &
                    velocidade_curva, aceleracao_curva, curvatura, &
                    torsao, frenet, comprimento_arco, evoluta
  use superficies, only: superficie_valida, ponto_sup, formas, &
                         curvaturas, umbilico
  use geodesicas, only: integra_esfera, integra_toro
  use demo, only: demo_texto, fmt, fmt_sci, fmt_vetor
  use web, only: curva_svg, serve
  implicit none

  character(len=256) :: arg
  integer :: nargs, ios
  real(dp) :: t, u, v
  integer :: porta

  nargs = command_argument_count()
  if (nargs == 0) then
    call uso()
    error stop 1
  end if
  call get_command_argument(1, arg)
  select case (trim(arg))
  case ('--version')
    print '(A)', 'ARA 333 1.0.0'
  case ('demo')
    write (*, '(A)', advance='no') demo_texto()
  case ('curva')
    call comando_curva()
  case ('superficie')
    call comando_superficie()
  case ('geodesica')
    call comando_geodesica()
  case ('curva-svg')
    write (*, '(A)', advance='no') curva_svg()
  case ('serve')
    porta = 3330
    if (nargs == 3) then
      call get_command_argument(2, arg)
      if (trim(arg) /= '--port') then
        call erro('uso: bin/ara333 serve [--port 3330]')
      end if
      call get_command_argument(3, arg)
      read (arg, *, iostat=ios) porta
      if (ios /= 0) call erro('a porta deve ser um numero inteiro.')
    else if (nargs /= 1) then
      call erro('uso: bin/ara333 serve [--port 3330]')
    end if
    call serve(porta)
  case default
    write (0, '(A,A)') 'erro: comando desconhecido: ', trim(arg)
    call uso()
    error stop 1
  end select

contains

  subroutine uso()
    write (0, '(A)') 'Uso: bin/ara333 <comando> [argumentos]'
    write (0, '(A)') ''
    write (0, '(A)') 'Comandos:'
    write (0, '(A)') '  demo                      mostra a demonstração'
    write (0, '(A)') '  --version                 mostra a versão'
    write (0, '(A)') '  curva [tipo] [t]          dados da curva em t'
    write (0, '(A)') '    tipos: circulo, helice, catenaria, cicloide, espiral'
    write (0, '(A)') '  superficie [tipo] [u] [v] dados da superfície em (u, v)'
    write (0, '(A)') '    tipos: esfera, toro, sela, paraboloide, helicoide, catenoide'
    write (0, '(A)') '  geodesica [esfera|toro]   integra uma geodésica'
    write (0, '(A)') '  curva-svg                 imprime o SVG da hélice'
    write (0, '(A)') '  serve [--port 3330]       sobe o servidor web local'
  end subroutine uso

  subroutine erro(msg)
    character(len=*), intent(in) :: msg
    write (0, '(A,A)') 'erro: ', msg
    call uso()
    error stop 1
  end subroutine erro

  subroutine le_real_arg(pos, padrao, x)
    integer, intent(in) :: pos
    real(dp), intent(in) :: padrao
    real(dp), intent(out) :: x
    character(len=256) :: a
    integer :: ios
    if (command_argument_count() >= pos) then
      call get_command_argument(pos, a)
      read (a, *, iostat=ios) x
      if (ios /= 0) call erro('argumento deve ser um numero.')
    else
      x = padrao
    end if
  end subroutine le_real_arg

  subroutine comando_curva()
    character(len=256) :: tipo
    real(dp) :: tv(3), nv(3), bv(3), ev(3)
    if (command_argument_count() >= 2) then
      call get_command_argument(2, tipo)
    else
      tipo = 'helice'
    end if
    if (.not. curva_valida(tipo)) then
      call erro('tipo de curva desconhecido: ' // trim(tipo))
    end if
    call le_real_arg(3, 1.0_dp, t)
    call frenet(tipo, t, tv, nv, bv)
    ev = evoluta(tipo, t)
    print '(A,A)', 'curva: ', trim(tipo)
    print '(A,A)', 't = ', fmt(t)
    print '(A,A)', 'ponto: ', fmt_vetor(ponto_curva(tipo, t))
    print '(A,A)', 'velocidade: ', fmt_vetor(velocidade_curva(tipo, t))
    print '(A,A)', 'aceleração: ', fmt_vetor(aceleracao_curva(tipo, t))
    print '(A,A)', 'curvatura κ = ', fmt(curvatura(tipo, t))
    print '(A,A)', 'torção τ = ', fmt(torsao(tipo, t))
    print '(A,A)', 'T = ', fmt_vetor(tv)
    print '(A,A)', 'N = ', fmt_vetor(nv)
    print '(A,A)', 'B = ', fmt_vetor(bv)
    print '(A,A)', 'evoluta: ', fmt_vetor(ev)
    print '(A,A)', 'comprimento de arco de 0 a t: ', &
          fmt(comprimento_arco(tipo, 0.0_dp, t, 1000))
  end subroutine comando_curva

  subroutine comando_superficie()
    character(len=256) :: tipo
    real(dp) :: e1, f1, g1, e2, f2, g2, k, h, k1, k2
    if (command_argument_count() >= 2) then
      call get_command_argument(2, tipo)
    else
      tipo = 'esfera'
    end if
    if (.not. superficie_valida(tipo)) then
      call erro('tipo de superfície desconhecido: ' // trim(tipo))
    end if
    call le_real_arg(3, 1.0_dp, u)
    call le_real_arg(4, 0.5_dp, v)
    call formas(tipo, u, v, e1, f1, g1, e2, f2, g2)
    call curvaturas(tipo, u, v, k, h, k1, k2)
    print '(A,A)', 'superfície: ', trim(tipo)
    print '(A,A,A,A)', 'u = ', fmt(u), ', v = ', fmt(v)
    print '(A,A)', 'ponto: ', fmt_vetor(ponto_sup(tipo, u, v))
    print '(A,A)', 'primeira forma: E = ', fmt(e1)
    print '(A,A)', '                  F = ', fmt(f1)
    print '(A,A)', '                  G = ', fmt(g1)
    print '(A,A)', 'segunda forma:  e = ', fmt(e2)
    print '(A,A)', '                  f = ', fmt(f2)
    print '(A,A)', '                  g = ', fmt(g2)
    print '(A,A)', 'curvatura gaussiana K = ', fmt(k)
    print '(A,A)', 'curvatura média H = ', fmt(h)
    print '(A,A)', 'curvaturas principais: k1 = ', fmt(k1)
    print '(A,A)', '                         k2 = ', fmt(k2)
    if (umbilico(tipo, u, v)) then
      print '(A)', 'ponto umbílico: sim'
    else
      print '(A)', 'ponto umbílico: não'
    end if
  end subroutine comando_superficie

  subroutine comando_geodesica()
    character(len=256) :: tipo
    real(dp) :: uf, vf, pf, qf, desv, ee, ec
    if (command_argument_count() >= 2) then
      call get_command_argument(2, tipo)
    else
      tipo = 'esfera'
    end if
    if (trim(tipo) == 'esfera') then
      call integra_esfera(pi_dp / 2.0_dp, 0.0_dp, 0.0_dp, 0.5_dp, &
                          4.0_dp * pi_dp, 2000, uf, vf, pf, qf, desv, ee)
      print '(A)', 'geodésica na esfera (R=2), do equador, direção tangente'
      print '(A,A)', 'u final = ', fmt(uf)
      print '(A,A)', 'v final = ', fmt(vf)
      print '(A,A)', 'desvio máx. do equador = ', fmt_sci(desv)
      print '(A,A)', 'erro de energia = ', fmt_sci(ee)
    else if (trim(tipo) == 'toro') then
      call integra_toro(0.0_dp, 0.0_dp, sqrt(0.91_dp), 0.1_dp, &
                        5.0_dp, 1000, uf, vf, pf, qf, ee, ec)
      print '(A)', 'geodésica no toro (R=2, r=1), do equador externo'
      print '(A,A)', 'u final = ', fmt(uf)
      print '(A,A)', 'v final = ', fmt(vf)
      print '(A,A)', 'erro de energia = ', fmt_sci(ee)
      print '(A,A)', 'erro de Clairaut = ', fmt_sci(ec)
    else
      call erro('superfície desconhecida (use esfera ou toro)')
    end if
  end subroutine comando_geodesica

end program ara333
