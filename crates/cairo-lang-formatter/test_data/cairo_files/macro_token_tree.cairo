m!{ fn  f() { } };

fn foo() {
      // Token trees that are not argument lists are kept as written.
    expose!(let x = foo::<u8>(1); let y: Array<u8> = array![];   );
    expose!(let s = S { a: 1 }; let z = *w; let b = c!(@y););
    m!{
        let a = 1;
        let b = !a;
    }   ;
    expose!
    // A comment before the delimiter.
    (let d = 1;);
    // Multi-line token trees in expression position only take the line up to their first newline.
    let v = m!{
        let first_long_variable_name = 1;
        let second_long_variable_name = 2;
        let third_long_variable_name = 3;
    };
    foo(a, m!{
        let first_long_variable_name = 1;
        let second_long_variable_name = 2;
        let third_long_variable_name = 3;
    }, b);
    m!{
        let first_long_variable_name = 1;
        let second_long_variable_name = 2;
        let third_long_variable_name = 3;
    }.bar();
    // Argument lists are still formatted.
    let c = some_macro!(1,    foo::<u8>(2), array![3]);
}
