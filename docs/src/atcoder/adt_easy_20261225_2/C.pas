program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	n, i, j, c, ans: int32;
	ind: array [1 .. NN] of int32;
	h: array [0 .. 2*NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for c := 1 to n do ind[c] := 0;

	h[0] := 0;
	ans := 0;
	for i := 1 to 2*n do begin
		read(c);
		j := ind[c];
		h[i] := h[j] + 1;
		ind[c] := i;
		if (h[i] = 2) and (i-j = 2) then inc(ans);
	end;
	readln;

	writeln(ans);
end.
