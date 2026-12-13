program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 100;
var
	n, m, m2, i, j, k, total, eliminated: int32;
	s, mn, mx: int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, k);
	m2 := m;
	if m > 2 then dec(m2, 2);

	eliminated := 0;
	for i := 1 to n do begin
		mn := NN;
		mx := 0;
		total := 0;

		for j := 1 to m do begin
			read(s);
			mn := min(mn, s);
			mx := max(mx, s);
			inc(total, s);
		end;
		readln;

		if m > 2 then dec(total, mn + mx);
		if total div m2 < k then inc(eliminated);
	end;

	writeln(eliminated)
end.
