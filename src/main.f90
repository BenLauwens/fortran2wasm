module asts
    implicit none
    type, public :: tree
        type(tree), pointer :: sibling => null()
        type(tree), pointer :: parent => null()
        type(tree), pointer :: child => null()
        integer :: type
        character(:), allocatable :: name
        character(:), allocatable :: value
    end type

contains

    subroutine add_child(ast, node)
        type(tree), target, intent(inout) :: ast
        type(tree), target, intent(inout) :: node
        type(tree), pointer :: child

        node%parent => ast
        if (associated(ast%child)) then
            print *, node%type
            child => ast%child
            do
                if (associated(child%sibling)) then
                    child => child%sibling
                else
                    child%sibling => node
                    exit
                end if
            end do
        else
            ast%child => node
        end if
    end subroutine
end module

program main
    use asts
    implicit none
    character(255) :: argument
    type(tree), pointer :: ast => null()
    if (command_argument_count() == 1) then
        call get_command_argument(1, argument)
    end if
    call process_file(trim(argument), ast)
contains

    subroutine process_file(file, ast)
        character(*), intent(in) :: file
        type(tree), pointer, intent(inout) :: ast
        integer :: unit, ios
        open(file=file, action="read", newunit=unit, iostat=ios)
        if (ios /= 0) then
            return
        end if
        call process_program_unit(unit, ast)
        close(unit)
    end subroutine

    subroutine process_program_unit(unit, ast)
        integer, intent(in) :: unit
        type(tree), pointer, intent(inout) :: ast
        integer :: ios
        character(1024) :: line
        character(:), allocatable :: statement
        do
            do
                read(unit, '(a)', iostat=ios) line
                if (is_iostat_end(ios)) then
                    return
                end if
                statement = trim(adjustl(line))
                if (statement /= '') then
                    exit
                end if
            end do
            if (line(1:7) == 'program' .or.  line(1:7) == 'PROGRAM') then
                call process_main_program(unit, ast, statement)
                print *, ast%name
            else if (line(1:6) == 'module' .or.  line(1:6) == 'MODULE') then
                stop 'Modules are not yet implemented'
            else if (line(1:9) == 'submodule' .or.  line(1:9) == 'SUBMODULE') then
                stop 'Submodules are not yet implemented'
            else if (line(1:10) == 'subroutine' .or.  line(1:10) == 'SUBROUTINE') then
                stop 'Subroutines are not yet implemented'
            else if (line(1:7) == 'function' .or.  line(1:7) == 'FUNCTION') then
                stop 'Functions are not yet implemented'
            else
                stop 'Program unit is not valid'
            end if
        end do
    end subroutine

    subroutine read_intra_program_unit(unit, statement)
        integer, intent(in) :: unit
        character(:), allocatable, intent(out) :: statement
        integer :: ios
        character(1024) :: line
        do
            read(unit, '(a)', iostat=ios) line
            if (is_iostat_end(ios)) then
                stop 'Premature end of file'
            end if
            statement = trim(adjustl(line))
            if (statement /= '') then
                exit
            end if
        end do
    end subroutine

    subroutine process_main_program(unit, ast, program_stmt)
        integer, intent(in) :: unit
        type(tree), pointer, intent(inout) :: ast
        character(*), intent(in) :: program_stmt
        type(tree), allocatable, target :: node
        character(:), allocatable :: name, line
        integer :: ios, pos
        allocate(node)
        node%type = 1401
        if (len(program_stmt) < 8) then
            stop 'program-name has to be specified'
        end if
        node%name = program_stmt(9:)
        print *, 'program ', node%name
        do
            call process_specification_part(unit, node, line)
            call process_execution_part(unit, node, line)
            print *, line
            if (line(1:8) == 'contains' .or. line(1:8) == 'CONTAINS') then
                call process_subprogram_part(unit, node, line)
            else if (line(1:3) == 'end' .or. line(1:3) == 'END') then
                pos = index(line, ' ', back=.true.)
                if (pos == 12) then
                    if (node%name /= name(13:)) then
                        stop 'If program-name is specified, it shall be identical to the program-name specified in the program-stmt'
                    end if
                end if
                exit
            end if
        end do
        if (associated(ast)) then
            ast%sibling => node
        else
            ast => node
        end if
    end subroutine

    subroutine process_specification_part(unit, ast, line)
        integer, intent(in) :: unit
        type(tree), target, intent(inout) :: ast
        character(:), allocatable, intent(out) :: line
        integer :: ios
        
        call read_intra_program_unit(unit, line)
        do  
            if (line(1:3) /= 'use' .or. line(1:3) /= 'USE') then
                exit
            end if
            ! use_stmt
            call read_intra_program_unit(unit, line)
        end do
        do
            if (line(1:6) /= 'import' .or. line(1:6) /= 'IMPORT') then
                exit
            end if
            ! import_stmt
            call read_intra_program_unit(unit, line)
        end do
        do
            if (line(1:8) /= 'implicit' .or. line(1:8) /= 'IMPLICIT') then
                exit
            end if
            ! implicit_stmt
            call read_intra_program_unit(unit, line)
        end do
        do
            if (line(1:4) == 'type' .or. line(1:4) == 'TYPE' ) then
                if (index(line, '(') /= 0) then
                    ! type_declaration_stmt
                else
                    ! derived_type_def
                end if
            else if (line(1:16) == 'enumeration type' .or. line(1:16) == 'ENUMERATION TYPE' ) then
                ! enumeration_type_stmt
            else if (line(1:9) == 'interface' .or. line(1:9) == 'INTERFACE' ) then
                ! interface_block
            else if (line(1:9) == 'procedure' .or. line(1:9) == 'PROCEDURE' ) then
                ! procedure_declaration_stmt
            else if (line(1:7) == 'integer' .or. line(1:7) == 'INTEGER' ) then
                call type_declaration_stmt(ast, line)
                print *, allocated(ast%child%name)
            else if (line(1:4) == 'real' .or. line(1:4) == 'REAL' ) then
                ! type_declaration_stmt
            else if (line(1:7) == 'complex' .or. line(1:7) == 'COMPLEX' ) then
                ! type_declaration_stmt
                stop 'complex type_declaration_stmt are not yet implemented'
            else if (line(1:9) == 'character' .or. line(1:9) == 'CHARACTER' ) then
                ! type_declaration_stmt
            else if (line(1:7) == 'logical' .or. line(1:7) == 'LOGICAL' ) then
                ! type_declaration_stmt
            else if (line(1:5) == 'class' .or. line(1:5) == 'CLASS' ) then
                ! type_declaration_stmt
            else if (line(1:6) == 'typeof' .or. line(1:6) == 'TYPEOF' ) then
                ! type_declaration_stmt
            else if (line(1:7) == 'classof' .or. line(1:7) == 'CLASSOF' ) then
                ! type_declaration_stmt
            else
                exit
            end if
            call read_intra_program_unit(unit, line)
        end do
        !print *, ast%child%name
    end subroutine

    subroutine type_declaration_stmt(ast, statement)
        type(tree), target, intent(inout) :: ast
        character(*), intent(in) :: statement
        type(tree), pointer :: node
        type(tree), pointer :: child
        character(:), allocatable :: names, name
        integer :: pos, type_int
        
        select case (statement(1:4))
        case ('inte', 'INTE')
            type_int = 705
        end select
        pos = index(statement, '::')
        if (pos == 0) then
            stop 'type_declaration_stmt shall contain ::'
        end if
        names = trim(adjustl(statement(pos+2:)))
        do
            allocate(node)
            node%type = type_int
            call add_child(ast, node)
            pos = index(names, ',')
            if (pos /= 0) then
                name = trim(adjustl(names(1:pos-1)))
                pos = index(name, '=')
                node%name = trim(name(1:pos-1))
                names = trim(adjustl(names(pos+1:)))
            else
                pos = index(names, '=')
                node%name = trim(names(1:pos-1))
                exit
            end if
        end do
        print *, ast%child%name
    end

    subroutine process_execution_part(unit, ast, line)
        integer, intent(in) :: unit
        type(tree), allocatable, intent(inout) :: ast
        character(:), allocatable, intent(inout) :: line

    end subroutine

    subroutine process_subprogram_part(unit, ast, line)
        integer, intent(in) :: unit
        type(tree), allocatable, intent(inout) :: ast
        character(:), allocatable, intent(out) :: line
        type(tree), allocatable :: node

    end subroutine
end