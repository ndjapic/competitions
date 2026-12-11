program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	notc, tci, n, i, j, k: int32;
	s: string;
	printed: array [1 .. NN] of boolean;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);
		readln(s);

		for i := 1 to n do printed[i] := false;

		j := 0;
		for i := 1 to n do
			case s[i] of

				'1': begin
					inc(j);
					a[j] := i;
				end;

				'2': if j > 0 then begin
					printed[a[j]] := true;
					dec(j);
				end else
					printed[i] := true;

				'3': printed[i] := true;

			end;

		k := 0;
		for i := 1 to n do
			if not printed[i] then begin
				inc(k);
				a[k] := i;
			end;

		writeln(k);
		if k > 0 then begin
			for j := 1 to k-1 do write(a[j], ' ');
			write(a[k]);
		end;
		writeln;

	end;
end.
