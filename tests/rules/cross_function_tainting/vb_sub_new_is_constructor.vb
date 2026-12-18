Class Used
    Sub New(x As String)
        ' ruleid: vb-sub-new-is-constructor
        sink(x)
    End Sub
End Class

Class Unused
    Sub New(x As String)
        ' ok: vb-sub-new-is-constructor
        sink("a")
    End Sub
End Class

Module M
    Sub Main()
        Dim r As New Used(source())
        Dim q As New Unused(source())
    End Sub
End Module
