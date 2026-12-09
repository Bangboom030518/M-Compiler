type Void @void end
type UInt8 @u8 end
type USize @usize end
type[T, @length L] Array @array(L, T) end
type[P, R] Function @function(P, R) end

type[T] List struct
  USize pointer,
  USize length,
end

fn[T, @length L] List[T] list(Array[T, L] array)
    List[T]
        pointer = @addr(array),
        length = L,
    end
end

fn[T, U] List[U] map(List[T] self, Function[T, U] mapping)
  // TODO
end

fn Void main()
  list({ 1, 2, 3 })
    |> filter(is_odd)
    |> map((item) -> item + 1)
    |> join(", ")
    |> print()
end
