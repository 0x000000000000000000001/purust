pub fn sanitizeIdentFastImpl(fallback: impl Fn(&str) -> String, value: &str) -> String {
    fallback(value)
}
