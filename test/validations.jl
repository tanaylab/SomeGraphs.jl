nested_test("validations") do
    nested_test("location") do
        nested_test("member") do
            @test location(ValidationContext(["foo"])) == "foo"
        end

        nested_test("vector") do
            @test location(ValidationContext(["foo", 1])) == "foo[1]"
        end

        nested_test("matrix") do
            @test location(ValidationContext(["foo", 1, 2])) == "foo[1, 2]"
        end

        nested_test("path") do
            @test location(ValidationContext(["foo", "bar", 1, 2, "baz", "[vaz]"])) == "foo.bar[1, 2].baz[vaz]"
        end
    end

    nested_test("above") do
        context = ValidationContext(["foo"])
        validate_is_above(context, 1, 0)
        @test_throws chomp("""
                           ArgumentError: too low foo: 0
                           is not above: 0
                           """) validate_is_above(context, 0, 0)
    end
end
