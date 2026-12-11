Module M
    Sub F(n As Integer)
        ' ERROR:
        Select Case n
            Case 1 To 5
                Console.WriteLine("a")
        End Select
        Select Case n
            Case 6
                Console.WriteLine("b")
        End Select
    End Sub
End Module
