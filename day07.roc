import "data/day07.txt" as data : Str

Pos : { x : I64, y : I64 }

LinearEquation : { coeffs : Dict(Str, I64), rhs : Pos }

parse_equation : Str -> Try(LinearEquation, [BadNumStr, InvalidLocationInstruction])
parse_equation = |line| match line {
	"${id1} is at ${x},${y}" => Ok({ coeffs: Dict.single(id1, 1), rhs: { x: I64.from_str(x)?, y: I64.from_str(y)? } })
	"${id1} is ${dx},${dy} from ${id2}" => Ok({ coeffs: Dict.from_list([(id1, 1), (id2, -1)]), rhs: { x: I64.from_str(dx)?, y: I64.from_str(dy)? } })
	"${id1} is between ${id2} and ${id3}" => Ok({ coeffs: Dict.from_list([(id1, 2), (id2, -1), (id3, -1)]), rhs: { x: 0, y: 0 } })
	_ => Err(InvalidLocationInstruction)
}

gcd : I64, I64 -> I64
gcd = |a, b| if (b == 0) a else gcd(b, a % b)

reduce_equation : LinearEquation -> LinearEquation
reduce_equation = |equation| {
	init = gcd(equation.rhs.x.abs(), equation.rhs.y.abs())
	g = equation.coeffs.fold(init, |acc, _, coeff| gcd(acc, coeff.abs()))
	if (g == 1) equation else { coeffs: equation.coeffs.map(|_, coeff| coeff // g), rhs: { x: equation.rhs.x // g, y: equation.rhs.y // g } }
}

eliminate_var : LinearEquation, LinearEquation, Str, I64 -> LinearEquation
eliminate_var = |equation, pivot_eq, variable, pivot_coeff|
	match equation.coeffs.get(variable) {
		Err(_) => equation
		Ok(coeff) => {
			g = gcd(pivot_coeff.abs(), coeff.abs())
			(pm, cm) = (pivot_coeff // g, coeff // g)

			scaled = equation.coeffs.remove(variable).map(|_, a| a * pm)
			coeffs = pivot_eq.coeffs.remove(variable).fold(
				scaled,
				|d, k, b| {
					v = (d.get(k) ?? 0) - b * cm
					if v == 0 {
						d.remove(k)
					} else {
						d.insert(k, v)
					}
				},
			)
			rhs = {
				x: equation.rhs.x * pm - pivot_eq.rhs.x * cm,
				y: equation.rhs.y * pm - pivot_eq.rhs.y * cm,
			}
			reduce_equation({ coeffs, rhs })
		}
	}

pick_pivot : List(LinearEquation), Str -> Try({ idx : U64, equation : LinearEquation, variable : Str, coeff : I64 }, [NoUniqueSolution])
pick_pivot = |equations, target|
	equations.fold_with_index(
		Err(NoUniqueSolution),
		|acc, equation, idx|
			match equation.coeffs.to_list().find_first(|(k, _)| k != target) {
				Ok((variable, coeff)) =>
					match acc {
						Ok(best) if best.equation.coeffs.len() <= equation.coeffs.len() => acc
						_ => Ok({ idx, equation, variable, coeff })
					}
				Err(_) => acc
			},
	)

solve : List(LinearEquation), Str -> Try(Pos, [NoUniqueSolution])
solve = |equations, target|
	match equations.find_first(|r| r.coeffs.len() == 1 and r.coeffs.contains(target)) {
		Ok(equation) => {
			c = equation.coeffs.get(target) ?? 0
			if c == 0 or equation.rhs.x % c != 0 or equation.rhs.y % c != 0 {
				Err(NoUniqueSolution)
			} else {
				Ok({ x: equation.rhs.x // c, y: equation.rhs.y // c })
			}
		}

		Err(_) => {
			{ idx, equation: pivot_eq, variable, coeff } = pick_pivot(equations, target)?
			next_equations = equations.drop_at(idx).map(|eq| eliminate_var(eq, pivot_eq, variable, coeff))

			if next_equations.any(|eq| eq.coeffs.is_empty() and eq.rhs != { x: 0, y: 0 }) {
				Err(NoUniqueSolution)
			} else {
				solve(next_equations.drop_if(|eq| eq.coeffs.is_empty()), target)
			}
		}
	}

Ok(all_equations) = data
	.trim()
	.split_on("\n")
	.map_try(parse_equation)

Ok(shovel_location) = solve(all_equations, "SHOVEL")

Ok(x_location) = solve(all_equations, "X")

answer1 = "${shovel_location.x.to_str()},${shovel_location.y.to_str()}"

answer2 = "${x_location.x.to_str()},${x_location.y.to_str()}"

main! = |_args| {
	echo!("${answer1}\n")
	echo!("${answer2}\n")
	Ok({})
}
