' A test of one type and a test of another type are different conditions;
' two tests of the same type are one condition.

Module M
    Sub Tainted(x As Object, y As String)
        If TypeOf x Is String Then
            a()
        ElseIf TypeOf x Is Integer Then
            ' ruleid: test-guard-type-test-vb
            sink(y)
        End If
    End Sub

    Sub SameType(x As Object, y As String)
        If TypeOf x Is String Then
            a()
        ElseIf TypeOf x Is String Then
            ' ok: test-guard-type-test-vb
            sink(y)
        End If
    End Sub

    Sub Calls()
        Tainted(1, source())
        SameType(1, source())
    End Sub
End Module
