program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
var
	n, m, i, j: int32;
	k: int64;
	driving: boolean;
	d, p, s: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, k);

	for i := 1 to n do read(d[i]);
	readln;

	for j := 1 to m do readln(p[j], s[j]);

	j := 1;
	driving := true;
	for i := 1 to n do
		if driving then begin
			dec(k, d[i]);
			if (j <= m) and (i = p[j]) then begin
				k := max(k, s[j]);
				inc(j);
			end;
			driving := (i = n) or (k > 0);
		end;

	if driving then
		writeln('Yes')
	else
		writeln('No');
end.
