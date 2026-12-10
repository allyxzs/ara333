! web.f90 — servidor web do ARA 333.
!
! ARA 333 — Geometria Diferencial, por allyxzs.
! Servidor HTTP/1.1 em Fortran puro, via ISO_C_BINDING + sockets POSIX
! (socket, bind, listen, accept, recv, send, close, chamados direto da
! libc). Sem dependências externas. O despachante `responder` é testável
! sem socket. Todas as respostas HTTP são ASCII (para o Content-Length
! contar bytes exatos).
module web
  use iso_c_binding
  use iso_fortran_env, only: real64
  use curvas, only: dp, pi_dp, curva_valida, ponto_curva, &
                    velocidade_curva, curvatura, torsao, frenet, &
                    comprimento_arco
  use superficies, only: superficie_valida, formas, curvaturas, umbilico
  use geodesicas, only: integra_esfera, integra_toro
  use demo, only: demo_texto, fmt, fmt_vetor
  implicit none
  private

  public :: responder, pagina_inicial, curva_svg, serve

  ! --- Sockets POSIX (libc) ---
  type, bind(C) :: sockaddr_in
    integer(c_int16_t) :: sin_family
    integer(c_int16_t) :: sin_port
    integer(c_int32_t) :: sin_addr
    character(kind=c_char) :: sin_zero(8)
  end type sockaddr_in

  interface
    function c_socket(domain, typ, protocol) bind(C, name="socket")
      import :: c_int
      integer(c_int), value :: domain, typ, protocol
      integer(c_int) :: c_socket
    end function c_socket
    function c_setsockopt(sockfd, level, optname, optval, optlen) bind(C, name="setsockopt")
      import :: c_int, c_ptr
      integer(c_int), value :: sockfd, level, optname
      type(c_ptr), value :: optval
      integer(c_int), value :: optlen
      integer(c_int) :: c_setsockopt
    end function c_setsockopt
    function c_bind(sockfd, addr, addrlen) bind(C, name="bind")
      import :: c_int, c_ptr
      integer(c_int), value :: sockfd
      type(c_ptr), value :: addr
      integer(c_int), value :: addrlen
      integer(c_int) :: c_bind
    end function c_bind
    function c_listen(sockfd, backlog) bind(C, name="listen")
      import :: c_int
      integer(c_int), value :: sockfd, backlog
      integer(c_int) :: c_listen
    end function c_listen
    function c_accept(sockfd, addr, addrlen) bind(C, name="accept")
      import :: c_int, c_ptr
      integer(c_int), value :: sockfd
      type(c_ptr), value :: addr, addrlen
      integer(c_int) :: c_accept
    end function c_accept
    function c_recv(sockfd, buf, len, flags) bind(C, name="recv")
      import :: c_int, c_ptr, c_size_t, c_long
      integer(c_int), value :: sockfd
      type(c_ptr), value :: buf
      integer(c_size_t), value :: len
      integer(c_int), value :: flags
      integer(c_long) :: c_recv
    end function c_recv
    function c_send(sockfd, buf, len, flags) bind(C, name="send")
      import :: c_int, c_ptr, c_size_t, c_long
      integer(c_int), value :: sockfd
      type(c_ptr), value :: buf
      integer(c_size_t), value :: len
      integer(c_int), value :: flags
      integer(c_long) :: c_send
    end function c_send
    function c_close(fd) bind(C, name="close")
      import :: c_int
      integer(c_int), value :: fd
      integer(c_int) :: c_close
    end function c_close
  end interface

contains

  ! Porta em network byte order (htons).
  pure function htons_port(porta) result(p)
    integer, intent(in) :: porta
    integer(c_int16_t) :: p
    p = int(ishft(iand(porta, 255), 8) + ishft(porta, -8), c_int16_t)
  end function htons_port

  ! Inteiro em texto.
  function itoa(n) result(s)
    integer, intent(in) :: n
    character(len=:), allocatable :: s
    character(len=16) :: buf
    write (buf, '(I0)') n
    s = trim(adjustl(buf))
  end function itoa

  ! Booleano em texto JSON.
  pure function json_bool(b) result(s)
    logical, intent(in) :: b
    character(len=5) :: s
    if (b) then
      s = 'true'
    else
      s = 'false'
    end if
  end function json_bool

  ! Vetor (x, y, z) em JSON.
  function json_vetor(v) result(s)
    real(dp), intent(in) :: v(3)
    character(len=:), allocatable :: s
    s = '[' // fmt(v(1)) // ',' // fmt(v(2)) // ',' // fmt(v(3)) // ']'
  end function json_vetor

  ! Extrai o valor de um parâmetro da query string ('' se ausente).
  function param(query, nome) result(valor)
    character(len=*), intent(in) :: query, nome
    character(len=:), allocatable :: valor
    integer :: i, p, k
    valor = ''
    i = 1
    do while (i <= len_trim(query))
      p = index(query(i:), '=')
      if (p == 0) exit
      p = i + p - 1
      if (p > i .and. query(i:p - 1) == trim(nome)) then
        k = index(query(p + 1:), '&')
        if (k == 0) then
          valor = query(p + 1:)
        else
          valor = query(p + 1:p + k - 1)
        end if
        return
      end if
      k = index(query(i:), '&')
      if (k == 0) exit
      i = i + k
    end do
  end function param

  ! Lê um real de uma string; ok = .false. quando inválido.
  subroutine le_real(texto, x, ok)
    character(len=*), intent(in) :: texto
    real(dp), intent(out) :: x
    logical, intent(out) :: ok
    integer :: ios
    read (texto, *, iostat=ios) x
    ok = (ios == 0)
  end subroutine le_real

  ! Página inicial (HTML ASCII).
  function pagina_inicial() result(html)
    character(len=:), allocatable :: html
    character(len=:), allocatable :: nl
    nl = new_line('a')
    html = ''
    html = html // '<!DOCTYPE html>' // nl
    html = html // '<html lang="pt-BR">' // nl
    html = html // '<head>' // nl
    html = html // '<meta charset="utf-8">' // nl
    html = html // '<title>ARA 333 - Geometria Diferencial</title>' // nl
    html = html // '</head>' // nl
    html = html // '<body>' // nl
    html = html // '<h1>ARA 333 - Geometria Diferencial</h1>' // nl
    html = html // '<p><em>Onde o espaco se curva.</em></p>' // nl
    html = html // '<p>Agente de geometria diferencial em Fortran, por ' // &
           'allyxzs. Curvas, superficies, curvaturas e geodesicas.</p>' // nl
    html = html // '<h2>API</h2>' // nl
    html = html // '<ul>' // nl
    html = html // '<li><a href="/api/curva?tipo=helice">' // &
           '/api/curva?tipo=helice</a> - curvatura e torsao</li>' // nl
    html = html // '<li><a href="/api/superficie?tipo=toro">' // &
           '/api/superficie?tipo=toro</a> - formas fundamentais, K e H</li>' // nl
    html = html // '<li><a href="/api/geodesica?superficie=esfera">' // &
           '/api/geodesica?superficie=esfera</a> - geodesica na esfera</li>' // nl
    html = html // '<li><a href="/api/curva.svg">/api/curva.svg</a> - ' // &
           'helice com triedro de Frenet</li>' // nl
    html = html // '</ul>' // nl
    html = html // '<p>Exemplos: helice r=1: kappa = 0.5, tau = 0.5; ' // &
           'esfera R=2: K = 0.25, H = 0.5.</p>' // nl
    html = html // '</body>' // nl
    html = html // '</html>' // nl
  end function pagina_inicial

  ! Projeção isométrica 3D -> 2D (tela) para o SVG da hélice.
  pure function proj_xy(x, y, z) result(p)
    real(dp), intent(in) :: x, y, z
    real(dp) :: p(2)
    p(1) = 340.0_dp + 36.0_dp * 0.8660254_dp * (x - y)
    p(2) = 165.0_dp - 36.0_dp * (0.5_dp * (x + y) - 0.35_dp * z)
  end function proj_xy

  ! SVG da hélice com o triedro de Frenet em t = pi/2 (gerado pelo
  ! próprio projeto, não desenhado à mão).
  function curva_svg() result(svg)
    character(len=:), allocatable :: svg
    character(len=:), allocatable :: nl, pontos
    character(len=16) :: buf
    real(dp) :: t, pt(3), tv(3), nv(3), bv(3), p0(2)
    real(dp) :: cx, cy
    integer :: i
    nl = new_line('a')
    svg = ''
    svg = svg // '<svg xmlns="http://www.w3.org/2000/svg" ' // &
          'width="680" height="320" viewBox="0 0 680 320">' // nl
    svg = svg // '<rect x="0" y="0" width="680" height="320" ' // &
          'fill="#ffffff"/>' // nl
    svg = svg // '<text x="340" y="24" text-anchor="middle" ' // &
          'font-family="sans-serif" font-size="16" font-weight="bold" ' // &
          'fill="#1a5276">Helice com triedro de Frenet - ARA 333</text>' // nl
    ! Polilinha da hélice, t de 0 a 2.5 pi.
    pontos = ''
    do i = 0, 60
      t = real(i, dp) * 2.5_dp * pi_dp / 60.0_dp
      pt = ponto_curva('helice', t)
      p0 = proj_xy(pt(1), pt(2), pt(3))
      write (buf, '(F0.1)') p0(1)
      pontos = pontos // trim(adjustl(buf)) // ','
      write (buf, '(F0.1)') p0(2)
      pontos = pontos // trim(adjustl(buf))
      if (i < 60) pontos = pontos // ' '
    end do
    svg = svg // '<polyline points="' // pontos // '" fill="none" ' // &
          'stroke="#1a5276" stroke-width="2"/>' // nl
    ! Triedro em t = pi/2: ponto (0, 1, pi/2).
    call frenet('helice', pi_dp / 2.0_dp, tv, nv, bv)
    pt = ponto_curva('helice', pi_dp / 2.0_dp)
    p0 = proj_xy(pt(1), pt(2), pt(3))
    cx = p0(1)
    cy = p0(2)
    svg = svg // '<circle cx="' // fmt(cx) // '" cy="' // fmt(cy) // &
          '" r="5" fill="#1a5276"/>' // nl
    call desenha_vetor(svg, nl, cx, cy, tv, '#e74c3c', 'T')
    call desenha_vetor(svg, nl, cx, cy, nv, '#2ecc71', 'N')
    call desenha_vetor(svg, nl, cx, cy, bv, '#e67e22', 'B')
    svg = svg // '<text x="470" y="90" font-family="sans-serif" ' // &
          'font-size="13" fill="#e74c3c">T tangente</text>' // nl
    svg = svg // '<text x="470" y="112" font-family="sans-serif" ' // &
          'font-size="13" fill="#2ecc71">N normal</text>' // nl
    svg = svg // '<text x="470" y="134" font-family="sans-serif" ' // &
          'font-size="13" fill="#e67e22">B binormal</text>' // nl
    svg = svg // '<text x="470" y="164" font-family="sans-serif" ' // &
          'font-size="13" fill="#555555">kappa = 0.5, tau = 0.5</text>' // nl
    svg = svg // '</svg>' // nl
  contains
    ! Desenha uma seta do triedro (vetor projetado, comprimento 45).
    subroutine desenha_vetor(svg, nl, cx, cy, v, cor, rotulo)
      character(len=:), allocatable, intent(inout) :: svg
      character(len=*), intent(in) :: nl, cor, rotulo
      real(dp), intent(in) :: cx, cy, v(3)
      real(dp) :: d(2), tip(2), n
      d(1) = 36.0_dp * 0.8660254_dp * (v(1) - v(2))
      d(2) = -36.0_dp * (0.5_dp * (v(1) + v(2)) - 0.35_dp * v(3))
      n = sqrt(d(1) * d(1) + d(2) * d(2))
      d = d / n * 45.0_dp
      tip = [cx + d(1), cy + d(2)]
      svg = svg // '<line x1="' // fmt(cx) // '" y1="' // fmt(cy) // &
            '" x2="' // fmt(tip(1)) // '" y2="' // fmt(tip(2)) // &
            '" stroke="' // cor // '" stroke-width="2.5"/>' // nl
      svg = svg // '<text x="' // fmt(tip(1) + 8.0_dp) // '" y="' // &
            fmt(tip(2) + 4.0_dp) // '" font-family="sans-serif" ' // &
            'font-size="14" font-weight="bold" fill="' // cor // '">' // &
            rotulo // '</text>' // nl
    end subroutine desenha_vetor
  end function curva_svg

  ! Despachante: devolve (status, content-type, corpo). Testável sem
  ! socket. Contrato: 400 sem parâmetro ou com parâmetro inválido,
  ! 404 rota desconhecida, 405 não-GET.
  subroutine responder(metodo, caminho, query, status, tipo, corpo)
    character(len=*), intent(in) :: metodo, caminho, query
    integer, intent(out) :: status
    character(len=:), allocatable, intent(out) :: tipo, corpo
    character(len=:), allocatable :: v, tstr
    real(dp) :: t, u, vv, e1, f1, g1, e2, f2, g2, k, h, k1, k2
    real(dp) :: tv(3), nv(3), bv(3), pt(3), vel(3)
    real(dp) :: uf, vf, pf, qf, desv, ee, ec
    logical :: ok
    tipo = 'application/json; charset=utf-8'
    if (trim(metodo) /= 'GET') then
      status = 405
      corpo = '{"erro": "metodo nao permitido; use GET"}'
      return
    end if
    select case (trim(caminho))
    case ('/')
      status = 200
      tipo = 'text/html; charset=utf-8'
      corpo = pagina_inicial()
    case ('/api/curva')
      v = param(query, 'tipo')
      if (len_trim(v) == 0) then
        status = 400
        corpo = '{"erro": "parametro tipo e obrigatorio"}'
        return
      end if
      if (.not. curva_valida(v)) then
        status = 400
        corpo = '{"erro": "tipo de curva desconhecido"}'
        return
      end if
      tstr = param(query, 't')
      if (len_trim(tstr) == 0) then
        t = 1.0_dp
      else
        call le_real(tstr, t, ok)
        if (.not. ok) then
          status = 400
          corpo = '{"erro": "parametro t deve ser um numero"}'
          return
        end if
      end if
      pt = ponto_curva(v, t)
      vel = velocidade_curva(v, t)
      call frenet(v, t, tv, nv, bv)
      status = 200
      corpo = '{"tipo": "' // trim(v) // '","t": ' // fmt(t) // &
              ',"ponto": ' // json_vetor(pt) // &
              ',"velocidade": ' // json_vetor(vel) // &
              ',"curvatura": ' // fmt(curvatura(v, t)) // &
              ',"torsao": ' // fmt(torsao(v, t)) // &
              ',"T": ' // json_vetor(tv) // &
              ',"N": ' // json_vetor(nv) // &
              ',"B": ' // json_vetor(bv) // &
              ',"comprimento_arco_0_t": ' // &
              fmt(comprimento_arco(v, 0.0_dp, t, 200)) // '}'
    case ('/api/superficie')
      v = param(query, 'tipo')
      if (len_trim(v) == 0) then
        status = 400
        corpo = '{"erro": "parametro tipo e obrigatorio"}'
        return
      end if
      if (.not. superficie_valida(v)) then
        status = 400
        corpo = '{"erro": "tipo de superficie desconhecido"}'
        return
      end if
      tstr = param(query, 'u')
      if (len_trim(tstr) == 0) then
        u = 1.0_dp
      else
        call le_real(tstr, u, ok)
        if (.not. ok) then
          status = 400
          corpo = '{"erro": "parametro u deve ser um numero"}'
          return
        end if
      end if
      tstr = param(query, 'v')
      if (len_trim(tstr) == 0) then
        vv = 0.5_dp
      else
        call le_real(tstr, vv, ok)
        if (.not. ok) then
          status = 400
          corpo = '{"erro": "parametro v deve ser um numero"}'
          return
        end if
      end if
      call formas(v, u, vv, e1, f1, g1, e2, f2, g2)
      call curvaturas(v, u, vv, k, h, k1, k2)
      status = 200
      corpo = '{"tipo": "' // trim(v) // '","u": ' // fmt(u) // &
              ',"v": ' // fmt(vv) // &
              ',"E": ' // fmt(e1) // ',"F": ' // fmt(f1) // &
              ',"G": ' // fmt(g1) // &
              ',"e": ' // fmt(e2) // ',"f": ' // fmt(f2) // &
              ',"g": ' // fmt(g2) // &
              ',"K": ' // fmt(k) // ',"H": ' // fmt(h) // &
              ',"k1": ' // fmt(k1) // ',"k2": ' // fmt(k2) // &
              ',"umbilico": ' // trim(json_bool(umbilico(v, u, vv))) // '}'
    case ('/api/geodesica')
      v = param(query, 'superficie')
      if (len_trim(v) == 0) then
        status = 400
        corpo = '{"erro": "parametro superficie e obrigatorio"}'
        return
      end if
      if (trim(v) == 'esfera') then
        call integra_esfera(pi_dp / 2.0_dp, 0.0_dp, 0.0_dp, 0.5_dp, &
                            4.0_dp * pi_dp, 2000, uf, vf, pf, qf, desv, ee)
        status = 200
        corpo = '{"superficie": "esfera","u_final": ' // fmt(uf) // &
                ',"v_final": ' // fmt(vf) // &
                ',"desvio_equador": ' // fmt(desv) // &
                ',"erro_energia": ' // fmt(ee) // '}'
      else if (trim(v) == 'toro') then
        call integra_toro(0.0_dp, 0.0_dp, sqrt(0.91_dp), 0.1_dp, &
                          5.0_dp, 1000, uf, vf, pf, qf, ee, ec)
        status = 200
        corpo = '{"superficie": "toro","u_final": ' // fmt(uf) // &
                ',"v_final": ' // fmt(vf) // &
                ',"erro_energia": ' // fmt(ee) // &
                ',"erro_clairaut": ' // fmt(ec) // '}'
      else
        status = 400
        corpo = '{"erro": "superficie desconhecida (use esfera ou toro)"}'
      end if
    case ('/api/curva.svg')
      status = 200
      tipo = 'image/svg+xml; charset=utf-8'
      corpo = curva_svg()
    case default
      status = 404
      corpo = '{"erro": "rota desconhecida"}'
    end select
  end subroutine responder

  ! Cabeçalho HTTP/1.1 da resposta.
  function cabecalho_http(status, tipo, corpo) result(h)
    integer, intent(in) :: status
    character(len=*), intent(in) :: tipo, corpo
    character(len=:), allocatable :: h, texto
    character(len=2) :: crlf
    crlf = char(13) // char(10)
    select case (status)
    case (200)
      texto = 'OK'
    case (400)
      texto = 'Bad Request'
    case (404)
      texto = 'Not Found'
    case (405)
      texto = 'Method Not Allowed'
    case default
      texto = 'OK'
    end select
    h = 'HTTP/1.1 ' // itoa(status) // ' ' // texto // crlf // &
        'Content-Type: ' // tipo // crlf // &
        'Content-Length: ' // itoa(len(corpo)) // crlf // &
        'Connection: close' // crlf // crlf
  end function cabecalho_http

  ! Converte os n primeiros bytes do buffer C para string Fortran.
  function buf_para_string(buf, n) result(s)
    character(kind=c_char), intent(in) :: buf(*)
    integer, intent(in) :: n
    character(len=:), allocatable :: s
    s = transfer(buf(1:n), repeat(' ', n))
  end function buf_para_string

  ! Envia toda a string pelo socket (repete send se parcial).
  subroutine envia_tudo(fd, texto)
    integer(c_int), intent(in) :: fd
    character(len=*), intent(in) :: texto
    character(kind=c_char, len=:), allocatable, target :: buf_c
    integer(c_long) :: n
    integer :: inicio
    inicio = 1
    do while (inicio <= len(texto))
      allocate (character(kind=c_char, &
                len=len(texto) - inicio + 1) :: buf_c)
      buf_c = transfer(texto(inicio:), buf_c)
      n = c_send(fd, c_loc(buf_c), int(len(buf_c), c_size_t), 0_c_int)
      if (n <= 0) exit
      inicio = inicio + int(n)
      deallocate (buf_c)
    end do
  end subroutine envia_tudo

  ! Extrai método e alvo da linha de requisição.
  subroutine parse_request(req, metodo, alvo)
    character(len=*), intent(in) :: req
    character(len=:), allocatable, intent(out) :: metodo, alvo
    integer :: i1, i2
    i1 = index(req, ' ')
    if (i1 == 0) then
      metodo = ''
      alvo = '/'
      return
    end if
    metodo = req(1:i1 - 1)
    i2 = index(req(i1 + 1:), ' ')
    if (i2 == 0) then
      alvo = req(i1 + 1:)
    else
      alvo = req(i1 + 1:i1 + i2 - 1)
    end if
  end subroutine parse_request

  ! Separa o alvo em caminho e query string.
  subroutine separa_alvo(alvo, caminho, query)
    character(len=*), intent(in) :: alvo
    character(len=:), allocatable, intent(out) :: caminho, query
    integer :: q
    q = index(alvo, '?')
    if (q == 0) then
      caminho = alvo
      query = ''
    else
      caminho = alvo(1:q - 1)
      query = alvo(q + 1:)
    end if
  end subroutine separa_alvo

  ! Sobe o servidor HTTP em 127.0.0.1:porta. Roda até receber SIGTERM.
  subroutine serve(porta)
    integer, intent(in) :: porta
    integer(c_int) :: srv, cli, rc
    type(sockaddr_in), target :: addr
    character(kind=c_char), target :: buf(8192)
    integer(c_long) :: n
    character(len=:), allocatable :: req, metodo, alvo, caminho, query
    character(len=:), allocatable :: tipo, corpo, resposta
    integer :: status
    srv = c_socket(2_c_int, 1_c_int, 0_c_int)
    if (srv < 0) then
      write (0, '(A)') 'erro: nao consegui criar o socket'
      error stop 1
    end if
    ! SO_REUSEADDR (SOL_SOCKET=1, SO_REUSEADDR=2): permite reabrir a mesma
    ! porta logo após o servidor anterior fechar, sem o bind falhar com a
    ! porta em TIME_WAIT.
    block
      integer(c_int), target :: um = 1
      rc = c_setsockopt(srv, 1_c_int, 2_c_int, c_loc(um), 4_c_int)
    end block
    addr%sin_family = 2_c_int16_t
    addr%sin_port = htons_port(porta)
    addr%sin_addr = int(z'0100007F', c_int32_t)
    addr%sin_zero = c_null_char
    rc = c_bind(srv, c_loc(addr), 16_c_int)
    if (rc /= 0) then
      write (0, '(A,I0)') 'erro: nao consegui abrir a porta ', porta
      error stop 1
    end if
    rc = c_listen(srv, 5_c_int)
    if (rc /= 0) then
      write (0, '(A)') 'erro: listen falhou'
      error stop 1
    end if
    print '(A,I0)', 'ARA 333 servindo em http://127.0.0.1:', porta
    do
      cli = c_accept(srv, c_null_ptr, c_null_ptr)
      if (cli < 0) cycle
      n = c_recv(cli, c_loc(buf), 8192_c_size_t, 0_c_int)
      if (n > 0) then
        req = buf_para_string(buf, int(n))
        call parse_request(req, metodo, alvo)
        call separa_alvo(alvo, caminho, query)
        call responder(metodo, caminho, query, status, tipo, corpo)
        resposta = cabecalho_http(status, tipo, corpo) // corpo
        call envia_tudo(cli, resposta)
      end if
      rc = c_close(cli)
    end do
  end subroutine serve

end module web
