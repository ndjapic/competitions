program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, m, i, i0, j, k, c: int8;
	s: array [1 .. NN] of string;
	t: string;
	votes: array [1 .. NN] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function dist(i: int8): int8;
begin
	if length(s[i]) <> length(t) then
		result := 2
	else begin
		result := 0;
		for k := 1 to length(t) do
			if s[i][k] <> t[k] then inc(result);
	end;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for i := 1 to n do begin
		readln(s[i]);
		votes[i] := 0;
	end;

	for j := 1 to m do begin
		readln(t);

		i := 1;
		while (i <= n) and (t <> s[i]) do inc(i);

		if i <= n then
			inc(votes[i])
		else begin

			c := 0;
			for i := 1 to n do
				if dist(i) = 1 then begin
					inc(c);
					i0 := i;
				end;

			if c = 1 then inc(votes[i0]);

		end;
	end;

	for i := 1 to n do writeln(votes[i]);
end.
