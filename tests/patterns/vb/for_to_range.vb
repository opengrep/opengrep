Module M
    Sub F(n As Integer, xs As Integer())
        ' ERROR:
        For i = 1 To n
            Console.WriteLine(i)
        Next
        For j = 1 To n Step 2
            Console.WriteLine(j)
        Next
        For Each x In xs
            Console.WriteLine(x)
        Next
    End Sub
End Module
