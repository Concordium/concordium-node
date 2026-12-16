use libc::size_t;

/// Allocated array together with the array length.
/// Must be freed with `free_array_len` from `concordium_base`.
pub struct ArrayWithLength {
    /// Unique pointer to first byte in array.
    pub array: *mut u8,
    ///  Length of the array
    pub length: size_t,
}

/// Allocate an array by converting the given `Vec` into a boxed slice.
/// Must be freed with `free_array_len` from `concordium_base`.
pub fn alloc_array_from_vec(bytes: Vec<u8>) -> ArrayWithLength {
    let pointer = Box::into_raw(bytes.into_boxed_slice());

    let length = pointer.len();
    let array = pointer.cast::<u8>();

    ArrayWithLength { array, length }
}
