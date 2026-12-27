program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	notc, tci, n, i, x: int32;
	s: string;
	ans: boolean;
	a: array [1 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n, x);

		setlength(s, n);
		read(a[1]);
		s[1] := '-';
		ans := true;

		for i := 2 to n do begin
			read(a[i]);
			s[i] := '-';
			if (a[i-1] > a[i]) and ans then begin
				if a[i] + x < a[i] * x then begin

					if a[i-1] <= a[i] + x then begin
						a[i] := a[i] + x;
						s[i] := '+';
					end else if a[i-1] <= a[i] * x then begin
						a[i] := a[i] * x;
						s[i] := '*';
					end else
						ans := false;

				end else begin

					if a[i-1] <= a[i] * x then begin
						a[i] := a[i] * x;
						s[i] := '*';
					end else if a[i-1] <= a[i] + x then begin
						a[i] := a[i] + x;
						s[i] := '+';
					end else
						ans := false;

				end;
			end;
		end;
		readln;

		if ans then
			writeln(s)
		else
			writeln(-1);

	end;
end.
