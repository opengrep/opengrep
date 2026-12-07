// MATCH:
const actual = importOriginal<import("./binding").Module>();
const compared = importOriginal < import("./binding").Module > x;
const conjunction = importOriginal < import("./binding").Module && x > (y);
const disjunction = importOriginal < import("./binding").Module || x > (y);
