program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, n, l, r: int32;
	ans: int64;
	s: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);
		readln(s);

		l := 1;
		ans := 0;
		for r := 2 to n do
			case s[r] of

				'L': case s[r-1] of
					'L': ;
					'R': inc(ans, r-l);
					'U': l := r;
					'D': l := r;
				end;

				'R': case s[r-1] of
					'L': inc(ans, r-l);
					'R': ;
					'U': l := r;
					'D': l := r;
				end;

				'U': case s[r-1] of
					'L': l := r;
					'R': l := r;
					'U': ;
					'D': inc(ans, r-l);
				end;

				'D': case s[r-1] of
					'L': l := r;
					'R': l := r;
					'U': inc(ans, r-l);
					'D': ;
				end;

			end;

		writeln(ans);

	end;
end.
