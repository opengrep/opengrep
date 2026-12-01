func rawStrings(name: String) -> String {
    let literal = #"raw \(not interpolated) \n literal"#
    let interpolated = #"value: \#(name.count)"#
    let twoHashes = ##"value: \##(name.count), single hash #"##
    let unicode = #"héllo wörld 🎉"#
    let following = #"independent string"#
    return literal + interpolated + twoHashes + unicode + following
}
