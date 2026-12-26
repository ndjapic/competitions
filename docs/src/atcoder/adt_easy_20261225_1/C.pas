program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 50;
var
	n, i, l, r, ans: int32;
	a: array [1 .. NN] of int32;
	s: array [0 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	s[0] := 0;
	for i := 1 to n do begin
		read(a[i]);
		s[i] := s[i-1] + a[i];
	end;
	readln;

	ans := 0;
	for r := 1 to n do
		for l := 0 to r-1 do begin
			i := r;
			while (i > l) and ((s[r] - s[l]) mod a[i] > 0) do dec(i);
			if i = l then inc(ans);
		end;

	writeln(ans);
end.
