PROGRAM cell_automata
implicit none

! Definimos las variables del programa
 integer, parameter :: filas =30 , cols = 30   !agregar: Pedir dimensiones por pantalla
 real :: aleatorio
 integer :: i, j, m, n, iteraciones, k, vecinos
 integer, dimension(filas, cols) :: tablero, siguiente
 !logical, dimension(filas, cols) :: tablero, siguiente
 iteraciones = 200

write(*,*) "Generamos una matriz nula de dimensiones: (", filas, ",", cols, ")"
! Matriz de nulos
do i = 1, filas
    do j = 1, cols
        tablero(i, j) = 0     
        siguiente(i, j) = 0
    enddo
enddo
! Debemos mantener las filas y columas externas siempre muertas
 ! LLenamos la mariz interior usando una funcion 
 ! randomica que nos genere valores entre 0 y 1
 ! y samos nint para redondear el numero a cero o a 1
 ! el umero debe ser un entero
 
 call random_seed()
    do i = 2, filas - 1
        do j = 2, cols - 1
            call random_number(aleatorio)
            tablero(i, j) = nint(aleatorio)
        end do
    end do
 
!Creamos el archivo de datos
open(unit=10, file="arreglos.dat", status="replace", action="write")  

 write(*, *) "Tablero inicial:"
 call imprimir_tablero(tablero,10)

do k = 1, iteraciones   ! Bucle de iteraciones

 !=========================================== !mandar esto a una función
   do i = 1, filas
       do j = 1, cols
           siguiente(i, j) = 0 ! Matriz muerta
       enddo
   enddo
 !===========================================

   do i = 2, filas - 1
      do j = 2, cols - 1  ! Recorremos el interior evitando el borde exterior

         ! Proceso de comparación con la grilla 3x3
         vecinos = 0   ! Funciona como variable de control y contador
         do m = i - 1, i + 1
            do n = j - 1, j + 1
               ! Contamos las celdas vivas de la grilla
               if (.not. (m == i .and. n == j)) then ! Quitamos la celda central de la grilla
                  vecinos = vecinos + tablero(m, n)
               end if
            enddo
         enddo

         ! Aplicamos las reglas de Conway  =========================mandar a una funcion o mejorar
         if (tablero(i, j) == 1) then   ! cuando tenemos una celda viva
            ! Celda viva: sobrevive con 2 o 3 vecinos; si no, muere
            if (vecinos == 2 .or. vecinos == 3) then
               siguiente(i, j) = 1
            else
               siguiente(i, j) = 0
            end if
         else    ! cuando tenemos un celda muerta
            ! Celda muerta: REVIVE con exactamente 3 vecinos
            if (vecinos == 3) then
               siguiente(i, j) = 1
            else
               siguiente(i, j) = 0
            end if
         end if

      enddo     ! Contador columnas
   enddo     ! Contador filas

   ! Reescribimos el TABLERO DE LA ITERACION NATERIOR  === poner en una funcion
   do i = 2, filas - 1
      do j = 2, cols - 1
         tablero(i, j) = siguiente(i, j)
      enddo
   enddo

   !write(*, '(a, i0)') "Iteracion ", k
   !write(10, '(a, i0)') "Iteracion ", k
   write(10, '(a, i0)') "   " 
   write(10, '(a, i0)') "   " 
   !write(*,*) '       '
   call imprimir_tablero(tablero,10)

enddo   ! Iteraciones

contains

! quitar la impresipon en pantalla 
subroutine imprimir_tablero(matriz, unidad)
    integer, intent(in) :: matriz(:, :)
    integer, intent(in) :: unidad
    integer :: r, c

    do r = 2, size(matriz, 1) - 1
        do c = 2, size(matriz, 2) - 1
            !write(*, '(i2, 1x)', advance='no') matriz(r, c)
            write(unidad, '(i2, 2x)', advance='no') matriz(r, c)
        end do
        !write(*, *)
        write(unidad, *)
    end do
end subroutine imprimir_tablero

END PROGRAM cell_automata

