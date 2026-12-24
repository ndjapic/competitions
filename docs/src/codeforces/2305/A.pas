program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	notc, tci, a, d, l, r, k: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(a, d, l, r, k);

		while k > 1 do begin
			if (l <= a) and (a <= r) then a := r+1;
			inc(a, d);
			dec(k);
		end;

		if (l <= a) and (a <= r) then a := r+1;
		writeln(a);

	end;
end.
