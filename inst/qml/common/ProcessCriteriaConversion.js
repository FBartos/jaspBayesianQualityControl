.pragma library

function ppmFromIndex(index)
{
	const z = 3 * index
	const normalizer = Math.sqrt(2 * Math.PI)

	if (z < 2)
	{
		// Integrate the power series for the normal density from 0 to z.
		let term = z
		let integral = term
		for (let k = 1; k <= 24; ++k)
		{
			term *= -z * z * (2 * k - 1) / (2 * k * (2 * k + 1))
			integral += term
		}
		return 2e6 * (0.5 - integral / normalizer)
	}

	// Use the continued fraction for the normal tail to avoid subtraction near zero.
	let fraction = 0
	for (let k = 100; k >= 1; --k)
		fraction = k / (z + fraction)
	return 2e6 * Math.exp(-z * z / 2) / (normalizer * (z + fraction))
}

function indexFromPpm(ppm)
{
	if (!(ppm > 0) || ppm > 1e6)
		return NaN

	let lower = 0
	let upper = 1
	while (ppmFromIndex(upper) > ppm)
		upper *= 2
	for (let i = 0; i < 53; ++i)
	{
		const middle = (lower + upper) / 2
		if (ppmFromIndex(middle) > ppm)
			lower = middle
		else
			upper = middle
	}
	return (lower + upper) / 2
}
