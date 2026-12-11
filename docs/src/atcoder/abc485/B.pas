program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, m, i, j: int32;
	s: string;
	faucets, drains: array [1 .. NN] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for i := 1 to n do faucets[i] := 0;
	for j := 1 to m do drains[j] := 0;

	for i := 1 to n do begin
		readln(s);
		for j := 1 to m do
			if s[j] = 'x' then begin
				inc(faucets[i]);
				inc(drains[j]);
			end;
	end;

	i := 1;
	while (i <= n) and (faucets[i] < m) do inc(i);

	j := 1;
	while (j <= m) and (drains[j] < n) do inc(j);

	if i <= n then writeln('Faucet ', i);
	if j <= m then writeln('Drain ', j);
end.
