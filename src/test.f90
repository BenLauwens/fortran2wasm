module trees
    implicit none
    type, public :: tree
        type(tree), pointer :: parent
        type(tree), allocatable :: child
        type(tree), allocatable :: sibling
        integer :: value
    contains
        procedure :: add => add_child
    end type
contains
    function add_child(node, value) result (working_node)
        class(tree), target, intent(inout) :: node
        integer, intent(in) :: value
        type(tree), pointer :: working_node

        if (.not. allocated(node % child)) then
            allocate(node % child)
            working_node => node % child
        else
            working_node => node % child
            do    
                if (.not. allocated(working_node % sibling)) exit
                working_node => working_node % sibling
            end do
            allocate(working_node % sibling)
            working_node => working_node % sibling
        end if
        working_node % value = value
        working_node % parent => node
    end function
end module

program test
    use trees
    implicit none
    type(tree), allocatable :: head
    type(tree), pointer :: node

    allocate(head)
    head % value = 0
    node => head % add(1)
    node => node % add(2)
    node => head % add(3)
    node => head % add(4)
    print *, head % value, head % child % value, head % child % child % value, head % child % sibling % value, &
             head % child % sibling % sibling % value
end program