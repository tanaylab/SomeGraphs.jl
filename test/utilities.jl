nested_test("utilities") do
    nested_test("masked_values") do
        values = ["a", "b", "c", "d"]
        mask = [true, false, true, true]
        order = [4, 1, 3, 2]

        # Without values there are none to mask or reorder.
        nested_test("nothing") do
            @test masked_values(nothing, mask, order) === nothing
            @test masked_values(nothing, nothing, order) === nothing
            @test masked_values(nothing, nothing, nothing) === nothing
            return nothing
        end

        nested_test("()") do
            @test masked_values(values, nothing, nothing) === values
            return nothing
        end

        nested_test("order") do
            @test masked_values(values, nothing, order) == ["d", "a", "c", "b"]
            return nothing
        end

        nested_test("mask") do
            @test masked_values(values, mask, nothing) == ["a", "c", "d"]
            @test masked_values(values, BitVector(mask), nothing) == ["a", "c", "d"]
            return nothing
        end

        # The values are reordered, then the hidden ones are left out.
        nested_test("mask+order") do
            @test masked_values(values, mask, order) == ["d", "a", "c"]
            return nothing
        end
    end

    nested_test("numeric_values") do
        vector = [1, 2]
        @test numeric_values(SomeGraphs.Common.VectorTitledData(; vector)) === vector
        @test numeric_values(SomeGraphs.Common.VectorOnlyData(; vector)) === vector
        @test numeric_values(SomeGraphs.Common.VectorOnlyData()) === nothing
        return nothing
    end

    nested_test("prefer_data") do
        @test prefer_data(1, 2) == 1
        @test prefer_data(nothing, 2) == 2
        return nothing
    end
end
